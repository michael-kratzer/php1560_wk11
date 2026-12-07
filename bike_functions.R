# bike_functions.R
# Functions for estimating and simulating bike-share arrivals, and for
# comparing placements of a fixed fleet of bikes.
# Each origin-destination pair is modeled as an independent
# non-homogeneous Poisson process (NHPP) whose rate is constant
# within each hour of the day and repeats every day.

library(tidyverse)
library(testthat)

#' Build the inventory event table from trip data
#'
#' @param trips A data frame of trips with columns `row_id`, `start_station`,
#'   `end_station`, `start_time`, and `end_time`.
#'   
#' @return A data frame with one row per inventory change and columns
#'   `station`, `time`, `inventory_change`, `event_type`, `priority`, and
#'   `row_id`, sorted by time, tie priority, then original row.
#'   
make_events <- function(trips) {
  r_add <- trips |> filter(start_station == "R") |>
    transmute(station = end_station, time = end_time,
              inventory_change = 1, event_type = "R", priority = 1, row_id)
  r_rem <- trips |> filter(end_station == "R") |>
    transmute(station = start_station, time = start_time,
              inventory_change = -1, event_type = "R", priority = 4, row_id)
  cust  <- trips |> filter(start_station != "R", end_station != "R")
  c_dep <- cust |>
    transmute(station = start_station, time = start_time,
              inventory_change = -1, event_type = "C", priority = 2, row_id)
  c_arr <- cust |>
    transmute(station = end_station, time = end_time,
              inventory_change = 1, event_type = "C", priority = 3, row_id)
  
  bind_rows(r_add, c_dep, c_arr, r_rem) |>
    arrange(time, priority, row_id)
}

#' Estimate hourly NHPP arrival rates for each origin-destination pair
#'
#' @description Reconstructs station inventories from all trips and rebalancing events,
#' measures the fraction of each hour of the day with at least one bike at
#' each origin, and adjusts observed customer departures for that
#' availability: rate = observed_rate / availability.
#'
#' Input checks: `data` must be a data frame with columns `start_station`,
#' `end_station` (character), `start_time`, and `end_time` (date-times)
#' and no missing values, with no trip ending before it starts. The window
#' must be two single date-times with `window_end` after `window_start`,
#' covering a whole number of days. Any failed check stops with an error.
#' Rows are assumed to be in their original order (used to break ties).
#' Window times are read in the same time zone as the trip times.
#'
#' @param data Trip data, one row per trip or rebalancing move. A start
#'   station of "R" adds a bike; an end station of "R" removes one.
#' @param window_start Start of the observation window (included), a
#'   date-time at midnight.
#' @param window_end End of the observation window (excluded), a date-time
#'   a whole number of days after `window_start`.
#'   
#' @return A tibble with one row per origin, destination, and hour (0-23):
#'   `origin` and `destination` (character), `hour` (integer),
#'   `observed_rate` (customer departures per day in that hour),
#'   `availability` (fraction of that hour's observation time with at least
#'   one bike at the origin, between 0 and 1), and `rate` (estimated
#'   requests per hour; NA when availability is 0).
#'   
estimate_arrival_rates <- function(data, window_start, window_end) {
  # ---- Input checks ----
  needed <- c("start_station", "end_station", "start_time", "end_time")
  if (!is.data.frame(data) || !all(needed %in% names(data))) {
    stop("data must be a data frame with columns ",
         paste(needed, collapse = ", "))
  }
  if (!is.character(data$start_station) || !is.character(data$end_station)) {
    stop("start_station and end_station must be character")
  }
  if (!is.POSIXct(data$start_time) || !is.POSIXct(data$end_time)) {
    stop("start_time and end_time must be date-times (POSIXct)")
  }
  if (anyNA(data[needed])) {
    stop("data must not contain missing values in ",
         paste(needed, collapse = ", "))
  }
  if (any(data$end_time < data$start_time)) {
    stop("every end_time must be at or after its start_time")
  }
  if (!is.POSIXct(window_start) || length(window_start) != 1 ||
      !is.POSIXct(window_end) || length(window_end) != 1 ||
      is.na(window_start) || is.na(window_end)) {
    stop("window_start and window_end must be single date-times")
  }
  if (window_end <= window_start) {
    stop("window_end must be after window_start")
  }
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  if (n_days != round(n_days)) {
    stop("the window must cover a whole number of days")
  }
  
  # Use the trip data's time zone so hours line up
  data_tz      <- tz(data$start_time)
  window_start <- with_tz(window_start, data_tz)
  window_end   <- with_tz(window_end, data_tz)
  
  trips <- data |> mutate(row_id = row_number())
  
  # Step 1: inventory after each event
  # Events are sorted, so a running sum within each station gives the same
  # counts as the Week 10 loop.
  events <- make_events(trips) |>
    group_by(station) |>
    mutate(inventory = cumsum(inventory_change),
           next_time = lead(time, default = window_end)) |>
    ungroup()
  
  # Step 2: availability by station and hour
  # Each event starts an interval [time, next_time) at its new inventory.
  available <- events |>
    filter(inventory > 0, next_time > time)
  
  # One row per hour of the window
  hour_bins <- tibble(bin_start = seq(window_start, by = "hour",
                                      length.out = 24 * n_days)) |>
    mutate(bin_end = bin_start + hours(1))
  
  # Seconds of each hour with at least one bike at each station
  avail_secs <- available |>
    inner_join(hour_bins,
               by = join_by(time < bin_end, next_time > bin_start)) |>
    mutate(secs = as.numeric(difftime(pmin(next_time, bin_end),
                                      pmax(time, bin_start),
                                      units = "secs")),
           hour = hour(bin_start)) |>
    group_by(station, hour) |>
    summarise(avail_secs = sum(secs), .groups = "drop")
  
  # Step 3: observed customer departures in the window
  customer <- trips |>
    filter(start_station != "R", end_station != "R",
           start_time >= window_start, start_time < window_end)
  
  departures <- customer |>
    mutate(hour = hour(start_time)) |>
    count(origin = start_station, destination = end_station, hour)
  
  # Step 4: combine on a full origin x destination x hour grid
  stations <- sort(unique(c(trips$start_station, trips$end_station)))
  stations <- stations[stations != "R"]
  
  expand_grid(origin = stations, destination = stations, hour = 0:23) |>
    left_join(departures, by = c("origin", "destination", "hour")) |>
    left_join(avail_secs, by = c("origin" = "station", "hour")) |>
    mutate(n          = replace_na(n, 0),
           avail_secs = replace_na(avail_secs, 0),
           observed_rate = n / n_days,
           availability  = avail_secs / (n_days * 3600),
           rate = if_else(availability > 0, observed_rate / availability,
                          NA_real_)) |>
    select(origin, destination, hour, observed_rate, availability, rate)
}

#' Simulate customer requests from hourly NHPP rates using thinning
#'
#' @description Each origin-destination pair is simulated independently. For a pair with
#' maximum hourly rate M, candidate times are generated from a homogeneous
#' Poisson process with rate M (exponential waiting times with mean 1/M
#' hours). A candidate at time u is kept with probability rate(h(u)) / M,
#' where h(u) is the hour of the day of u.
#'
#' Input checks: `rates` must be a data frame with columns `origin`,
#' `destination`, `hour`, and `rate`, with hours 0-23 appearing exactly once
#' for each pair and rates that are nonnegative or NA. `start_time` and
#' `end_time` must be single date-times with `end_time` not before
#' `start_time`. Any failed check stops with an error. An NA rate (no bike
#' availability, so demand could not be estimated) is treated as 0, so no
#' requests are simulated in that hour.
#'
#' @param rates Rate table from `estimate_arrival_rates()`. `rate` is in
#'   requests per hour.
#' @param start_time Start of the simulation window (included), a date-time.
#' @param end_time End of the simulation window (excluded), a date-time.
#' 
#' @return A tibble with columns `origin` (character), `destination`
#'   (character), and `arrival_time` (date-time, in the time zone of
#'   `start_time`), one row per simulated request, sorted by arrival time.
#'   If there are no arrivals, a tibble with these columns and zero rows.
#'   
simulate_arrivals <- function(rates, start_time, end_time) {
  # ---- Input checks ----
  needed <- c("origin", "destination", "hour", "rate")
  if (!is.data.frame(rates) || !all(needed %in% names(rates))) {
    stop("rates must be a data frame with columns ",
         paste(needed, collapse = ", "))
  }
  if (!is.numeric(rates$rate) || any(rates$rate < 0, na.rm = TRUE)) {
    stop("rate must be numeric and nonnegative (or NA)")
  }
  hours_ok <- rates |>
    group_by(origin, destination) |>
    summarise(ok = length(hour) == 24 && setequal(hour, 0:23),
              .groups = "drop")
  if (!all(hours_ok$ok)) {
    stop("each origin-destination pair must have hours 0-23 exactly once")
  }
  if (!is.POSIXct(start_time) || length(start_time) != 1 ||
      !is.POSIXct(end_time) || length(end_time) != 1 ||
      is.na(start_time) || is.na(end_time)) {
    stop("start_time and end_time must be single date-times")
  }
  if (end_time < start_time) {
    stop("end_time must not be before start_time")
  }
  
  # Correctly structured empty table
  arrivals <- tibble(origin       = character(),
                     destination  = character(),
                     arrival_time = with_tz(as.POSIXct(character()),
                                            tz(start_time)))
  
  # NA rates (no availability) are treated as zero
  rates <- rates |>
    mutate(rate = replace_na(rate, 0)) |>
    arrange(origin, destination, hour)
  
  pairs   <- distinct(rates, origin, destination)
  results <- vector("list", nrow(pairs))
  
  for (k in seq_len(nrow(pairs))) {
    o <- pairs$origin[k]
    d <- pairs$destination[k]
    hourly_rate <- rates$rate[rates$origin == o & rates$destination == d]
    M <- max(hourly_rate)
    if (M == 0) next    # no arrivals for this pair
    
    # Candidates from a homogeneous Poisson process with rate M
    candidates     <- c()
    candidate_time <- start_time
    repeat {
      wait_hours     <- rexp(1, rate = M)
      candidate_time <- candidate_time + wait_hours * 3600
      if (candidate_time >= end_time) break
      candidates <- c(candidates, candidate_time)
    }
    if (length(candidates) == 0) next
    candidates <- as.POSIXct(candidates, origin = "1970-01-01",
                             tz = tz(start_time))
    
    # Thinning: keep each candidate with probability rate(hour) / M
    accept_prob <- hourly_rate[hour(candidates) + 1] / M
    keep <- runif(length(candidates)) < accept_prob
    
    results[[k]] <- tibble(origin       = o,
                           destination  = d,
                           arrival_time = candidates[keep])
  }
  
  bind_rows(arrivals, results) |>
    arrange(arrival_time)
}

#' Thinning acceptance probabilities for candidate times
#'
#' @description For each candidate time, look up the rate for its hour of
#' the day and divide by the largest hourly rate.
#'
#' @param candidate_times Candidate arrival times (date-times).
#' @param hourly_rate Numeric vector of 24 rates for hours 0-23, in order,
#'   with at least one positive value.
#'   
#' @return A numeric vector with one probability per candidate, each
#'   between 0 and 1.
#'   
acceptance_prob <- function(candidate_times, hourly_rate) {
  M <- max(hourly_rate)
  hourly_rate[hour(candidate_times) + 1] / M
}

#' Read and clean the bike-share trip file
#'
#' @description Reads station labels as character, parses times as UTC
#' clock times, and keeps the saved row index as `row_id` (as in Week 10).
#'
#' Input checks: stops if the file does not exist, if any time cannot be
#' parsed, or if a trip ends before it starts.
#'
#' @param path Path to the CSV file.
#'   
#' @return A tibble with one row per trip or rebalancing move, in file
#'   order, with columns `row_id`, `start_station`, `end_station`,
#'   `start_time`, `end_time`, and `customer_type`.
#'   
read_bike_data <- function(path) {
  if (!file.exists(path)) {
    stop("file not found: ", path)
  }
  
  bikes <- read.csv(path,
                    colClasses = c(start_station = "character",
                                   end_station   = "character")) |>
    as_tibble() |>
    rename(row_id = X) |>
    mutate(start_time = ymd_hms(start_time, tz = "UTC", quiet = TRUE),
           end_time   = ymd_hms(end_time,   tz = "UTC", quiet = TRUE))
  # tz = "UTC" keeps the clock times exactly as written
  
  if (anyNA(bikes$start_time) || anyNA(bikes$end_time)) {
    stop("some start_time or end_time values could not be parsed")
  }
  if (any(bikes$end_time < bikes$start_time)) {
    stop("every end_time must be at or after its start_time")
  }
  bikes
}

#' Fill in rates that cannot be estimated reliably
#'
#' @description A rate is treated as missing when its origin had bikes for
#' less than `min_availability` of that hour's observation time. This
#' includes the NA rates (availability 0) and rates divided by a tiny
#' availability, which can be far too large. Missing rates are then
#' replaced using `method`:
#'   "pair_mean": the mean rate of the same origin-destination pair over
#'   the hours where it could be estimated (0 if there are none).
#'   "zero": 0, which ignores any unobserved demand.
#'
#' Input checks: `rates` must have columns `origin`, `destination`,
#' `hour`, `availability`, and `rate`; `min_availability` must be a single
#' number between 0 and 1; `method` must be "pair_mean" or "zero".
#'
#' @param rates Rate table from `estimate_arrival_rates()`.
#' @param min_availability Rates with availability below this are treated
#'   as missing. Use 0 to keep every rate that is not NA.
#' @param method How to fill missing rates: "pair_mean" or "zero".
#'   
#' @return The rate table with no NA rates and a logical column `imputed`
#'   that is TRUE for rates that were filled in.
#'   
fill_missing_rates <- function(rates, min_availability = 0.1,
                               method = "pair_mean") {
  needed <- c("origin", "destination", "hour", "availability", "rate")
  if (!is.data.frame(rates) || !all(needed %in% names(rates))) {
    stop("rates must be a data frame with columns ",
         paste(needed, collapse = ", "))
  }
  if (!is.numeric(min_availability) || length(min_availability) != 1 ||
      is.na(min_availability) || min_availability < 0 ||
      min_availability > 1) {
    stop("min_availability must be a single number between 0 and 1")
  }
  if (!(method %in% c("pair_mean", "zero"))) {
    stop('method must be "pair_mean" or "zero"')
  }
  
  # Mark unreliable rates as missing
  rates <- rates |>
    mutate(imputed = is.na(rate) | availability < min_availability,
           rate    = if_else(imputed, NA_real_, rate))
  
  if (method == "zero") {
    rates <- rates |>
      mutate(rate = replace_na(rate, 0))
  } else {
    rates <- rates |>
      group_by(origin, destination) |>
      mutate(pair_mean = mean(rate, na.rm = TRUE),
             rate      = if_else(is.na(rate), pair_mean, rate)) |>
      ungroup() |>
      select(-pair_mean) |>
      mutate(rate = replace_na(rate, 0))   # pairs with no estimable hours
  }
  rates
}

#' Expected requests per day starting at each station
#'
#' @description Adds up each origin's hourly rates over all destinations
#' and hours.
#'
#' @param rates Rate table with no NA rates (from `fill_missing_rates()`).
#'   
#' @return A named numeric vector with one value per station: the expected
#'   number of requests per day that start there.
#'   
expected_departures <- function(rates) {
  if (anyNA(rates$rate)) {
    stop("rates contains NA; use fill_missing_rates() first")
  }
  stations <- sort(unique(c(rates$origin, rates$destination)))
  
  per_day <- numeric(length(stations))
  names(per_day) <- stations
  for (s in stations) {
    per_day[s] <- sum(rates$rate[rates$origin == s])
  }
  per_day
}

#' Split a fleet of bikes across stations in proportion to weights
#'
#' @description Each station gets the whole-number part of its share of the
#' fleet. The bikes left over go one each to the stations with the largest
#' leftover fractions, so the total always equals `fleet_size`.
#' Equal weights give an even placement.
#'
#' Input checks: `weights` must be a named numeric vector with no negative
#' or missing values and at least one positive value; `fleet_size` must be
#' a single nonnegative whole number.
#'
#' @param weights Named numeric vector, one weight per station. Names are
#'   station labels.
#' @param fleet_size Total number of bikes to place.
#'   
#' @return A named integer vector of bikes per station (same names and
#'   order as `weights`) that sums to `fleet_size`.
#'   
make_placement <- function(weights, fleet_size) {
  if (!is.numeric(weights) || is.null(names(weights)) || anyNA(weights) ||
      any(weights < 0) || sum(weights) == 0) {
    stop("weights must be a named, nonnegative numeric vector with a ",
         "positive sum")
  }
  if (!is.numeric(fleet_size) || length(fleet_size) != 1 ||
      is.na(fleet_size) || fleet_size < 0 ||
      fleet_size != round(fleet_size)) {
    stop("fleet_size must be a single nonnegative whole number")
  }
  
  share    <- fleet_size * weights / sum(weights)
  bikes    <- floor(share)
  leftover <- fleet_size - sum(bikes)
  
  if (leftover > 0) {
    # Stations with the largest leftover fractions get one more bike
    largest <- order(share - bikes, decreasing = TRUE)
    for (j in 1:leftover) {
      bikes[largest[j]] <- bikes[largest[j]] + 1
    }
  }
  
  bikes <- as.integer(bikes)
  names(bikes) <- names(weights)
  bikes
}

#' Serve one day's requests from a starting placement
#'
#' @description Requests are processed in time order. If the origin has at
#' least one bike, the request is served: one bike leaves the origin and
#' arrives at the destination right away (no travel time). Otherwise the
#' request is unserved and no inventory changes.
#'
#' Input checks: `placement` must be a named vector of nonnegative whole
#' numbers; `requests` must have columns `origin`, `destination`, and
#' `arrival_time`; every station in `requests` must appear in
#' `names(placement)`, which catches mismatched station labels.
#'
#' @param placement Named numeric vector of starting bikes per station.
#' @param requests Requests from `simulate_arrivals()`.
#'   
#' @return A list with `requests` (the requests with a logical `served`
#'   column added), `n_requests`, `n_served`, `n_unserved`,
#'   `final_inventory` (bikes per station at the end of the day), and
#'   `min_inventory` (smallest inventory at any station at any time).
#'   
evaluate_placement <- function(placement, requests) {
  if (!is.numeric(placement) || is.null(names(placement)) ||
      anyNA(placement) || any(placement < 0) ||
      any(placement != round(placement))) {
    stop("placement must be a named vector of nonnegative whole numbers")
  }
  needed <- c("origin", "destination", "arrival_time")
  if (!is.data.frame(requests) || !all(needed %in% names(requests))) {
    stop("requests must be a data frame with columns ",
         paste(needed, collapse = ", "))
  }
  request_stations <- unique(c(requests$origin, requests$destination))
  if (!all(request_stations %in% names(placement))) {
    stop("some request stations are missing from the placement")
  }
  
  requests  <- requests |> arrange(arrival_time)
  inventory <- placement
  min_inv   <- min(inventory)
  served    <- logical(nrow(requests))   # all FALSE to start
  
  for (i in seq_len(nrow(requests))) {
    o <- requests$origin[i]
    d <- requests$destination[i]
    if (inventory[o] > 0) {
      served[i]    <- TRUE
      inventory[o] <- inventory[o] - 1
      inventory[d] <- inventory[d] + 1
      min_inv      <- min(min_inv, inventory[o])
    }
  }
  
  requests$served <- served
  list(requests        = requests,
       n_requests      = nrow(requests),
       n_served        = sum(served),
       n_unserved      = sum(!served),
       final_inventory = inventory,
       min_inventory   = min_inv)
}

#' Compare placements on the same simulated requests
#'
#' @description For each day, one set of requests is simulated and every
#' placement is evaluated on those same requests, so the comparison is
#' paired. Each day starts again from the placement.
#'
#' Input checks: `placements` must be a named list of placements that all
#' cover every station in `rates` and use the same number of bikes; `rates`
#' must have no NA rates; `n_days` must be a positive whole number;
#' `first_day` must be a single date-time.
#'
#' @param placements Named list of placements, e.g.
#'   list(even = p_even, demand = p_demand).
#' @param rates Rate table with no NA rates (from `fill_missing_rates()`).
#' @param n_days Number of simulated days.
#' @param first_day Start of the first simulated day (midnight).
#'   
#' @return A data frame with one row per day and placement and columns
#'   `day`, `placement`, `n_requests`, `n_served`, `n_unserved`, and
#'   `prop_served`.
#'   
compare_placements <- function(placements, rates, n_days, first_day) {
  if (!is.list(placements) || is.null(names(placements))) {
    stop("placements must be a named list")
  }
  if (anyNA(rates$rate)) {
    stop("rates contains NA; use fill_missing_rates() first")
  }
  stations    <- unique(c(rates$origin, rates$destination))
  fleet_sizes <- numeric(length(placements))
  for (j in seq_along(placements)) {
    if (!all(stations %in% names(placements[[j]]))) {
      stop("placement '", names(placements)[j],
           "' does not cover every station")
    }
    fleet_sizes[j] <- sum(placements[[j]])
  }
  if (length(unique(fleet_sizes)) != 1) {
    stop("all placements must use the same number of bikes")
  }
  if (!is.numeric(n_days) || length(n_days) != 1 || is.na(n_days) ||
      n_days < 1 || n_days != round(n_days)) {
    stop("n_days must be a single positive whole number")
  }
  if (!is.POSIXct(first_day) || length(first_day) != 1 || is.na(first_day)) {
    stop("first_day must be a single date-time")
  }
  
  # Preallocated results: one row per day and placement
  n_place <- length(placements)
  results <- data.frame(day        = rep(1:n_days, each = n_place),
                        placement  = rep(names(placements), times = n_days),
                        n_requests = NA,
                        n_served   = NA,
                        n_unserved = NA)
  
  row <- 0
  for (d in 1:n_days) {
    day_start <- first_day + days(d - 1)
    requests  <- simulate_arrivals(rates, day_start, day_start + days(1))
    
    for (j in 1:n_place) {
      out <- evaluate_placement(placements[[j]], requests)   # same requests
      row <- row + 1
      results$n_requests[row] <- out$n_requests
      results$n_served[row]   <- out$n_served
      results$n_unserved[row] <- out$n_unserved
    }
  }
  
  results$prop_served <- results$n_served / results$n_requests
  results
}