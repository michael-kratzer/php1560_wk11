# tests/test_bikes.R
# Checks with known answers for every function in bike_functions.R.
# Run from the main project folder

library(tidyverse)
library(testthat)
source("../bike_functions.R")

utc <- function(x) ymd_hms(x, tz = "UTC")
t0  <- utc("2022-03-01 00:00:00")

# Helper: rate table for one pair from 24 hourly rates
make_rates <- function(origin, destination, hourly_rate) {
  tibble(origin = origin, destination = destination,
         hour = 0:23, rate = hourly_rate)
}

get_row <- function(rates, o, d, h) {
  rates |> filter(origin == o, destination == d, hour == h)
}


# 1. read_bike_data()

test_that("read_bike_data keeps labels as character and times as UTC", {
  tmp <- tempfile(fileext = ".csv")
  write.csv(data.frame(start_station = c("R", "4"),
                       end_station   = c("4", "05"),
                       start_time = c("2022-02-15 00:00:01",
                                      "2022-02-15 08:00:00"),
                       end_time   = c("2022-02-15 00:00:01",
                                      "2022-02-15 08:10:00"),
                       customer_type = c("None", "Subscriber")),
            tmp)
  bikes <- read_bike_data(tmp)
  expect_type(bikes$start_station, "character")
  expect_equal(bikes$end_station, c("4", "05"))   # "05" is not turned into 5
  expect_equal(tz(bikes$start_time), "UTC")
  expect_equal(hour(bikes$start_time[2]), 8)       # clock time unchanged
  expect_equal(bikes$row_id, 1:2)
})

test_that("read_bike_data rejects a missing file and bad times", {
  expect_error(read_bike_data("no_such_file.csv"))
  tmp <- tempfile(fileext = ".csv")
  write.csv(data.frame(start_station = "4", end_station = "5",
                       start_time = "not a time", end_time = "also not"),
            tmp)
  expect_error(read_bike_data(tmp))
})


# 2. estimate_arrival_rates()

# Two-day window. A bike is at A from 08:00 to 08:30 on both days:
#   Day 1: bike added at 08:00, customer rides A -> B at 08:30
#   Day 2: bike added at 08:00, rebalancing removes it at 08:30
# Departures A -> B in hour 8: 1 / 2 days = 0.5 per day
# Availability of A in hour 8: (30 + 30) min / (2 x 60) min = 0.5
# Adjusted rate: 0.5 / 0.5 = 1 request per hour
tiny <- tibble(
  start_station = c("R", "A", "R", "A"),
  end_station   = c("A", "B", "A", "R"),
  start_time = utc(c("2022-03-01 08:00:00", "2022-03-01 08:30:00",
                     "2022-03-02 08:00:00", "2022-03-02 08:30:00")),
  end_time   = utc(c("2022-03-01 08:00:00", "2022-03-01 08:40:00",
                     "2022-03-02 08:00:00", "2022-03-02 08:30:00"))
)
tiny_rates <- estimate_arrival_rates(tiny, t0, t0 + days(2))

test_that("one departure, half availability gives rate 1", {
  ab8 <- get_row(tiny_rates, "A", "B", 8)
  expect_equal(ab8$observed_rate, 0.5)
  expect_equal(ab8$availability, 0.5)
  expect_equal(ab8$rate, 1)
})

test_that("zero availability gives NA rate even with zero count", {
  ab9 <- get_row(tiny_rates, "A", "B", 9)
  expect_equal(ab9$availability, 0)
  expect_true(is.na(ab9$rate))
})

test_that("availability at B is measured from the arrival on", {
  # B gets a bike at 08:40 on day 1 and keeps it:
  # hour 8: (20 + 60) / 120 = 2/3; hour 9: 1
  expect_equal(get_row(tiny_rates, "B", "A", 8)$availability, 2 / 3)
  expect_equal(get_row(tiny_rates, "B", "A", 9)$availability, 1)
})

test_that("days with no trips still count in the denominator", {
  # Bike always at A. Three-day window, but trips only on day 1:
  # two A -> A trips in hour 10 on day 1, none on days 2 and 3.
  # observed_rate = 2 / 3 days; availability = 1; rate = 2/3
  quiet <- tibble(
    start_station = c("R", "A", "A"),
    end_station   = c("A", "A", "A"),
    start_time = utc(c("2022-02-28 12:00:00", "2022-03-01 10:10:00",
                       "2022-03-01 10:40:00"))
  ) |> mutate(end_time = start_time)
  r <- estimate_arrival_rates(quiet, t0, t0 + days(3))
  expect_equal(get_row(r, "A", "A", 10)$observed_rate, 2 / 3)
  expect_equal(get_row(r, "A", "A", 10)$rate, 2 / 3)
  expect_equal(get_row(r, "A", "A", 11)$rate, 0)   # available, no trips
})

test_that("estimate_arrival_rates rejects invalid inputs", {
  expect_error(estimate_arrival_rates("not a data frame", t0, t0 + days(2)))
  expect_error(estimate_arrival_rates(tiny, t0 + days(2), t0))
  expect_error(estimate_arrival_rates(tiny, t0, t0 + hours(36)))
  expect_error(estimate_arrival_rates(
    mutate(tiny, start_station = 1:4), t0, t0 + days(2)))
})


# 3. fill_missing_rates()

# One pair: hours 0-2 well observed (rates 1, 2, 3), hour 3 never
# available (NA), hour 4 barely available (rate 50 from 1% availability),
# other hours available with rate 0.
fill_input <- tibble(origin = "A", destination = "B", hour = 0:23,
                     availability = c(1, 1, 1, 0, 0.01, rep(1, 19)),
                     rate         = c(1, 2, 3, NA, 50, rep(0, 19)))

test_that("pair_mean fills NA and low-availability rates", {
  f <- fill_missing_rates(fill_input, min_availability = 0.1)
  # Mean of the 22 estimable hours: (1 + 2 + 3) / 22
  expect_equal(f$rate[4], 6 / 22)
  expect_equal(f$rate[5], 6 / 22)
  expect_equal(f$imputed, c(FALSE, FALSE, FALSE, TRUE, TRUE, rep(FALSE, 19)))
  expect_false(anyNA(f$rate))
  expect_equal(f$rate[1:3], c(1, 2, 3))   # good rates unchanged
})

test_that("zero method and min_availability = 0 behave as described", {
  f0 <- fill_missing_rates(fill_input, min_availability = 0.1,
                           method = "zero")
  expect_equal(f0$rate[4:5], c(0, 0))
  f_keep <- fill_missing_rates(fill_input, min_availability = 0)
  expect_equal(f_keep$rate[5], 50)        # kept when no threshold
})

test_that("a pair with no estimable hours gets rate 0", {
  all_na <- mutate(fill_input, rate = NA_real_, availability = 0)
  expect_true(all(fill_missing_rates(all_na)$rate == 0))
})

test_that("fill_missing_rates rejects invalid inputs", {
  expect_error(fill_missing_rates(fill_input, min_availability = 2))
  expect_error(fill_missing_rates(fill_input, method = "median"))
  expect_error(fill_missing_rates(select(fill_input, -availability)))
})


# 4. simulate_arrivals() and acceptance_prob()

test_that("zero rates produce an empty, correctly structured table", {
  sim <- simulate_arrivals(make_rates("A", "B", rep(0, 24)),
                           t0, t0 + days(2))
  expect_equal(nrow(sim), 0)
  expect_named(sim, c("origin", "destination", "arrival_time"))
  expect_type(sim$origin, "character")
  expect_true(is.POSIXct(sim$arrival_time))
})

test_that("an empty window gives no requests", {
  expect_equal(nrow(simulate_arrivals(make_rates("A", "B", rep(5, 24)),
                                      t0, t0)), 0)
})

test_that("simulated times and stations are valid", {
  set.seed(1)
  two_pairs <- bind_rows(make_rates("A", "B", rep(3, 24)),
                         make_rates("B", "A", rep(1, 24)))
  sim <- simulate_arrivals(two_pairs, t0, t0 + days(2))
  expect_true(all(sim$arrival_time >= t0 & sim$arrival_time < t0 + days(2)))
  expect_false(is.unsorted(sim$arrival_time))
  pairs_seen <- paste(sim$origin, sim$destination)
  expect_true(all(pairs_seen %in% c("A B", "B A")))
})

test_that("acceptance probabilities are rate / max and lie in [0, 1]", {
  r <- rep(0, 24)
  r[8 + 1]  <- 8
  r[17 + 1] <- 2
  times <- utc(c("2022-03-01 08:15:00", "2022-03-01 17:59:59",
                 "2022-03-01 03:00:00"))
  p <- acceptance_prob(times, r)
  expect_equal(p, c(1, 0.25, 0))
  expect_true(all(p >= 0 & p <= 1))
})

test_that("average counts over repeated simulations match expected", {
  set.seed(2)
  # Rate 2 in hour 8, 0.5 in hour 17, 0 otherwise: expect 2.5 per day.
  r <- rep(0, 24)
  r[8 + 1]  <- 2
  r[17 + 1] <- 0.5
  reps <- 300
  counts <- numeric(reps)
  for (k in 1:reps) {
    counts[k] <- nrow(simulate_arrivals(make_rates("A", "B", r),
                                        t0, t0 + days(1)))
  }
  # Standard error of the mean is sqrt(2.5 / 300), about 0.09
  expect_true(abs(mean(counts) - 2.5) < 4 * sqrt(2.5 / reps))
  # A Poisson count has variance equal to its mean
  expect_true(abs(var(counts) - 2.5) < 0.8)
})

test_that("simulate_arrivals rejects invalid inputs", {
  good <- make_rates("A", "B", rep(1, 24))
  expect_error(simulate_arrivals(mutate(good, rate = -1), t0, t0 + days(1)))
  expect_error(simulate_arrivals(good[1:23, ], t0, t0 + days(1)))
  expect_error(simulate_arrivals(good, t0 + days(1), t0))
})


# 5. make_placement() and expected_departures()

test_that("make_placement uses the whole fleet", {
  p <- make_placement(c(A = 1, B = 1, C = 1), fleet_size = 10)
  expect_equal(sum(p), 10)
  expect_equal(unname(sort(p)), c(3, 3, 4))   # even split differs by <= 1
  expect_equal(names(p), c("A", "B", "C"))
})

test_that("make_placement is proportional to the weights", {
  expect_equal(make_placement(c(A = 2, B = 1, C = 1), 8),
               c(A = 4L, B = 2L, C = 2L))
  # 7 x (0.5, 0.3, 0.2) = 3.5, 2.1, 1.4 -> floors 3, 2, 1, leftover 1
  # goes to A (remainder 0.5): 4, 2, 1
  expect_equal(make_placement(c(A = 5, B = 3, C = 2), 7),
               c(A = 4L, B = 2L, C = 1L))
  # Zero weight gets zero bikes
  expect_equal(make_placement(c(A = 1, B = 0), 5)[["B"]], 0L)
})

test_that("make_placement rejects invalid inputs", {
  expect_error(make_placement(c(1, 1), 10))                # no names
  expect_error(make_placement(c(A = 0, B = 0), 10))        # all zero
  expect_error(make_placement(c(A = 1, B = -1), 10))
  expect_error(make_placement(c(A = 1, B = 1), 2.5))
})

test_that("expected_departures sums hourly rates by origin", {
  r <- bind_rows(make_rates("A", "B", rep(1, 24)),
                 make_rates("A", "A", rep(0.5, 24)),
                 make_rates("B", "A", rep(0, 24)),
                 make_rates("B", "B", rep(0, 24)))
  expect_equal(expected_departures(r), c(A = 36, B = 0))
})


# 6. evaluate_placement()

# Hand trace. Start: A = 1, B = 0, C = 1 (2 bikes).
#   08:00  A -> B  served       A 0, B 1, C 1
#   08:10  A -> C  unserved     (A is empty)
#   08:20  B -> B  served       same-station trip: B stays 1
#   08:30  C -> A  served       A 1, B 1, C 0
#   08:40  C -> B  unserved     (C is empty)
# Served 3, unserved 2, final A 1, B 1, C 0.
trace_requests <- tibble(
  origin      = c("A", "A", "B", "C", "C"),
  destination = c("B", "C", "B", "A", "B"),
  arrival_time = utc(c("2022-03-01 08:00:00", "2022-03-01 08:10:00",
                       "2022-03-01 08:20:00", "2022-03-01 08:30:00",
                       "2022-03-01 08:40:00"))
)
trace <- evaluate_placement(c(A = 1, B = 0, C = 1), trace_requests)

test_that("hand-traced requests are served correctly", {
  expect_equal(trace$requests$served, c(TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_equal(trace$n_served, 3)
  expect_equal(trace$n_unserved, 2)
  expect_equal(trace$final_inventory, c(A = 1, B = 1, C = 0))
})

test_that("requests are processed in time order", {
  # Same requests shuffled: results must not change
  shuffled <- evaluate_placement(c(A = 1, B = 0, C = 1),
                                 trace_requests[c(5, 3, 1, 4, 2), ])
  expect_equal(shuffled$n_served, 3)
  expect_equal(shuffled$final_inventory, trace$final_inventory)
})

test_that("no requests leaves the placement unchanged", {
  none <- evaluate_placement(c(A = 2, B = 1), trace_requests[0, ])
  expect_equal(none$n_requests, 0)
  expect_equal(none$final_inventory, c(A = 2, B = 1))
})

test_that("random days: nonnegative, conserved, served + unserved = total", {
  set.seed(3)
  stations <- c("A", "B", "C")
  r <- expand_grid(origin = stations, destination = stations,
                   hour = 0:23) |>
    mutate(rate = runif(n(), 0, 2))
  p <- c(A = 3, B = 1, C = 0)
  for (k in 1:20) {
    req <- simulate_arrivals(r, t0, t0 + days(1))
    out <- evaluate_placement(p, req)
    expect_true(out$min_inventory >= 0)
    expect_true(all(out$final_inventory >= 0))
    expect_equal(sum(out$final_inventory), sum(p))           # conserved
    expect_equal(out$n_served + out$n_unserved, nrow(req))
  }
})

test_that("mismatched station labels are caught", {
  # Station "4" in requests but placement uses numeric-looking "04"
  req <- tibble(origin = "4", destination = "5",
                arrival_time = utc("2022-03-01 08:00:00"))
  expect_error(evaluate_placement(c("04" = 1, "5" = 0), req))
  expect_error(evaluate_placement(c(A = -1, B = 1), trace_requests))
})


# 7. compare_placements()

test_that("placements are compared on the same requests each day", {
  set.seed(4)
  stations <- c("A", "B")
  r <- expand_grid(origin = stations, destination = stations,
                   hour = 0:23) |>
    mutate(rate = 0.5)
  res <- compare_placements(list(even = c(A = 2, B = 2),
                                 lopsided = c(A = 4, B = 0)),
                            r, n_days = 5, first_day = t0)
  expect_equal(nrow(res), 10)
  same_requests <- res |>
    group_by(day) |>
    summarise(k = n_distinct(n_requests))
  expect_true(all(same_requests$k == 1))
  expect_equal(res$n_served + res$n_unserved, res$n_requests)
})

test_that("compare_placements rejects mismatched placements", {
  r <- expand_grid(origin = c("A", "B"), destination = c("A", "B"),
                   hour = 0:23) |> mutate(rate = 0.5)
  expect_error(compare_placements(list(x = c(A = 2, B = 2),
                                       y = c(A = 3, B = 2)),
                                  r, 2, t0))            # different fleets
  expect_error(compare_placements(list(x = c(A = 4)), r, 2, t0))  # no B
  expect_error(compare_placements(list(x = c(A = 2, B = 2)),
                                  mutate(r, rate = NA), 2, t0))
})
