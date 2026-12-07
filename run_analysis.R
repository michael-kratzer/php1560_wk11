# run_analysis.R
# Compare two placements of the same fleet using simulated requests.
# Run from the main project folder:  source("run_analysis.R")
# Outputs are written to results/.

library(tidyverse)
source("bike_functions.R")

# Settings (change these here only)
data_path        <- "data/sample_bike.csv"
window_start     <- ymd_hms("2022-02-16 00:00:00", tz = "UTC")
window_end       <- ymd_hms("2022-02-22 00:00:00", tz = "UTC")  # excluded
fleet_size       <- 224    # bikes placed by rebalancing in the data
min_availability <- 0.1    # rates from less availability are not trusted
fill_method      <- "pair_mean"
n_days           <- 200    # simulated days per placement
first_sim_day    <- ymd_hms("2022-02-23 00:00:00", tz = "UTC")
seed             <- 1560
results_dir      <- "results"

set.seed(seed)
dir.create(results_dir, showWarnings = FALSE)


# 1. Import, estimate, and fill rates

bikes <- read_bike_data(data_path)

# Fleet size check: every bike enters through a rebalancing addition
n_added   <- sum(bikes$start_station == "R")
n_removed <- sum(bikes$end_station == "R")
cat("Bikes added:", n_added, " removed:", n_removed,
    " fleet size used:", fleet_size, "\n")

rates_raw <- estimate_arrival_rates(bikes, window_start, window_end)
rates     <- fill_missing_rates(rates_raw, min_availability = min_availability,
                                method = fill_method)

# What was filled in, by origin station
rates |>
  filter(imputed) |>
  group_by(origin) |>
  summarise(hours_filled = n_distinct(hour),
            hours = paste(sort(unique(hour)), collapse = ","))

cat("Expected requests per day before filling (NA dropped):",
    round(sum(rates_raw$rate, na.rm = TRUE), 1), "\n")
cat("Expected requests per day after filling:",
    round(sum(rates$rate), 1), "\n")


# 2. Placements

stations <- sort(unique(c(rates$origin, rates$destination)))

demand_per_day <- expected_departures(rates)

placements <- list(
  even   = make_placement(setNames(rep(1, length(stations)), stations),
                          fleet_size),
  demand = make_placement(demand_per_day[stations], fleet_size)
)

placement_table <- tibble(station        = stations,
                          expected_daily_requests = demand_per_day[stations],
                          even   = placements$even[stations],
                          demand = placements$demand[stations]) |>
  arrange(desc(expected_daily_requests))
placement_table
write_csv(placement_table, file.path(results_dir, "placements.csv"))


# 3. Small example: one simulated day through every function

one_day <- simulate_arrivals(rates, first_sim_day, first_sim_day + days(1))
cat("One simulated day:", nrow(one_day), "requests\n")
head(one_day)

for (nm in names(placements)) {
  out <- evaluate_placement(placements[[nm]], one_day)
  cat(sprintf("%-7s served %4d  unserved %4d  (%.1f%%)  bikes at end %d\n",
              nm, out$n_served, out$n_unserved,
              100 * out$n_served / out$n_requests,
              sum(out$final_inventory)))
}


# 4. Compare placements over many days (same requests for both each day)

daily <- compare_placements(placements, rates, n_days, first_sim_day)
write_csv(daily, file.path(results_dir, "daily_results.csv"))

# Summary with 95% t confidence intervals for the mean per day
summary_table <- daily |>
  group_by(placement) |>
  summarise(days            = n(),
            mean_requests   = mean(n_requests),
            mean_served     = mean(n_served),
            sd_served       = sd(n_served),
            ci_low_served   = mean_served - qt(0.975, days - 1) *
                                sd_served / sqrt(days),
            ci_high_served  = mean_served + qt(0.975, days - 1) *
                                sd_served / sqrt(days),
            mean_unserved   = mean(n_unserved),
            mean_prop_served = mean(prop_served))
summary_table
write_csv(summary_table, file.path(results_dir, "summary_table.csv"))

# Paired comparison: demand minus even, day by day
paired <- daily |>
  select(day, placement, n_served) |>
  pivot_wider(names_from = placement, values_from = n_served) |>
  mutate(difference = demand - even)

paired_test <- t.test(paired$difference)
paired_result <- tibble(
  mean_difference = unname(paired_test$estimate),
  ci_low          = paired_test$conf.int[1],
  ci_high         = paired_test$conf.int[2],
  t_statistic     = unname(paired_test$statistic),
  p_value         = paired_test$p.value,
  days_demand_better = sum(paired$difference > 0),
  days_tied          = sum(paired$difference == 0),
  days_even_better   = sum(paired$difference < 0)
)
paired_result
write_csv(paired_result, file.path(results_dir, "paired_test.csv"))


# 5. Figures

served_plot <- ggplot(daily, aes(x = placement, y = n_served)) +
  geom_boxplot() +
  labs(title = "Requests served per simulated day",
       subtitle = paste(n_days, "days, fleet of", fleet_size, "bikes"),
       x = "Placement", y = "Requests served per day")
ggsave(file.path(results_dir, "served_per_day.png"), served_plot,
       width = 6, height = 4)

diff_plot <- ggplot(paired, aes(x = difference)) +
  geom_histogram(bins = 30) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Extra requests served by the demand placement",
       subtitle = "Demand minus even, on the same requests each day",
       x = "Difference in requests served per day", y = "Number of days")
ggsave(file.path(results_dir, "paired_difference.png"), diff_plot,
       width = 6, height = 4)


# 6. Sensitivity check: fill missing rates with 0 instead

set.seed(seed + 1)
rates_zero <- fill_missing_rates(rates_raw, min_availability = min_availability,
                                 method = "zero")
placements_zero <- list(
  even   = placements$even,
  demand = make_placement(expected_departures(rates_zero)[stations],
                          fleet_size)
)
daily_zero <- compare_placements(placements_zero, rates_zero, n_days,
                                 first_sim_day)

sensitivity <- daily_zero |>
  select(day, placement, n_served) |>
  pivot_wider(names_from = placement, values_from = n_served) |>
  summarise(fill_method     = "zero",
            mean_even       = mean(even),
            mean_demand     = mean(demand),
            mean_difference = mean(demand - even),
            ci_low  = t.test(demand - even)$conf.int[1],
            ci_high = t.test(demand - even)$conf.int[2])
sensitivity
write_csv(sensitivity, file.path(results_dir, "sensitivity_zero_fill.csv"))
