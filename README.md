# Bike-share Placement Simulation

This project estimates bike-share demand from past trips and uses
simulation to compare two ways of placing the same fleet of bikes at the
start of the day. Requests for each origin-destination pair follow an
independent non-homogeneous Poisson process (NHPP) whose rate is constant
within each hour of the day and repeats each day.

## Data

The analysis uses `sample_bike.csv`, the class sample of bike-share trips
for February 15-22, 2022. It is not included in this repository. Copy it
into a folder named `data/` in the main project folder:

```
data/sample_bike.csv
```

## Requirements

R (4.1 or later, for the `|>` pipe) with the packages:

- tidyverse (dplyr 1.1.0 or later, for `join_by()`)
- testthat

```r
install.packages(c("tidyverse", "testthat"))
```

## How to run

Open R with the main project folder as the working directory (for example,
open the folder as an RStudio project), then:

```r
# Run the tests
source("tests/test_bikes.R")

# Run the analysis
source("run_analysis.R")
```

All settings (data path, observation window, fleet size, availability
threshold, how missing rates are filled, number of simulated days, and the
random seed) are at the top of `run_analysis.R`.

## Example

```r
library(tidyverse)
source("bike_functions.R")

bikes <- read_bike_data("data/sample_bike.csv")
rates <- estimate_arrival_rates(bikes,
                                ymd_hms("2022-02-16 00:00:00", tz = "UTC"),
                                ymd_hms("2022-02-22 00:00:00", tz = "UTC")) |>
  fill_missing_rates(min_availability = 0.1)

even   <- make_placement(setNames(rep(1, 22), names(expected_departures(rates))),
                         fleet_size = 224)
demand <- make_placement(expected_departures(rates), fleet_size = 224)

day <- ymd_hms("2022-02-23 00:00:00", tz = "UTC")
requests <- simulate_arrivals(rates, day, day + days(1))
evaluate_placement(demand, requests)$n_served
```

## Results

With a fleet of 224 bikes and 200 simulated days (seed 1560):

| Placement | Mean served per day | 95% CI | Mean unserved | Share served |
| Even | 910.3 | (905.4, 915.3) | 61.8 | 93.6% |
| Demand | 937.2 | (932.7, 941.6) | 35.0 | 96.4% |

On the same requests, the demand placement served 26.8 more requests per
day on average (95% CI 24.5 to 29.1; paired t = 22.8, p < 0.001) and did
better on 191 of 200 days. Filling missing rates with 0 instead gives a
similar difference (28.6, 95% CI 26.3 to 30.8).

## Recommendation

Place bikes in proportion to each station's expected
daily demand. These intervals describe simulation uncertainty under the
fitted model. They do not account for error in the estimated rates or for
features the model leaves out, such as travel time.