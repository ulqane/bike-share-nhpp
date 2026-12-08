# Bike-share NHPP Simulation and Recommendation

Repo for Stat1560: Week 12/13 Lab.
Contains R script code, unit tests, simulation results, and README for comparing bike placement strategies using non-homogeneous Poisson process (NHPP) hourly arrival rates.

## Recommendation

After conducting a 150 day simulation for the bike fleet placements of an even distribution and weighted version based on estimated demand, we recommend the weighted placement for the tested fleet of 200 bikes. In the simulations, the `weighted` placement averaged 813 served requests per day with a 0.958 service rate such that only 35.9 requests went unserved. Compared to the 801 served requests per day that the `even` placement achieved, where service rate and unserved were 0.944 and 47.6 respectively, we find that `weighted` outperforms with an average of 11.71 more requests per day. 
Running a paired t-test by using the daily difference between the placements as our test variable, we achieve a p value of 1.06e-16 for 149 degrees of freedom. With 95% confidence, we find that the `weighted` placement's average requests served will exceed in the confidence interval of [9.24, 14.17].

## Files / Functions

- `bike_functions.R`: Week 11 NHPP rate estimation (`estimate_arrival_rates()`) and arrival simulation from thinning (`simulate_arrivals()`)
- `bike_placement_functions.R`: 
  - `fill_na_rates(rates)`: replaces `NA` hourly rates for when an origin station had zero bike availability in an hour with the origin-destination pair's average rate across hours where bikes were available, falls back to `0` if a pair never had available bikes
  - `create_placements(stations, fleet_size, strategy, rates = NULL)`: allocates a bike fleet across stations using either "even" or "estimated_demand" weights with rounding so station counts sum to `fleet_size`
  - `evaluate_placement(initial_count, requests)`: simulates requests in order, serving a trip when `origin` has at least one bike and counting `unserved` when `origin` is empty
  - `simulate_placement_comparison(rates, placements, sim_start, sim_end, n_days = 150)`: runs simulations for given placements across `n_days` days where each day's simulated requests are fed into both placements so day-to-day demand is shared
- `tests/test_bikes.R`: Utilizes `testthat` to conduct unit tests on the core functions found in `bike_functions.R` and `bike_placement_functions.R`. Works through rate estimation, arrival simulation counts/thinning, `NA` filling, placement rounding/errors, request evaluation cases, and paired multi-day simulation.
- `run_analysis.R`: Main file with pipeline to run the 150-day simulation for a fleet of 200 bikes with placements even vs. weighted. Prints summary stats and a paired t-test, and saves `results/summary_table.csv` and `results/comparison_plot.png`
- `results/`: contains `summary_table.csv` and `comparison_plot.png` after `run_analysis.R` is executed

## Setup and Usage

Required Packages: `tidyverse` and `testthat`
Data Location: `sample_bike.csv` in `data/sample_bike.csv`
Test Instruction: `testthat::test_file("tests/test_bikes.R")` to run unit tests
Git: `.gitignore` files lists files and folders Git ignores