# test_bike_functions.R
# Checks for estimate_arrival_rates() and simulate_arrivals() on small
# examples with answers that can be calculated by hand.

library(tidyverse)
library(testthat)
source("../bike_functions.R")
source("../bike_placement_functions.R")

# ---- estimate_arrival_rates() ----

# Example 1: two-day window; A has bikes 08:00-09:00 on day 1 only and one
# departure A -> B at 08:30. Hour 8: observed 1/2 = 0.5, availability
# 3600/7200 = 0.5, rate 1. All other hours: availability 0, rate NA.
tiny1 <- tibble(
  start_station = c("R", "R", "A", "A"),
  end_station   = c("A", "A", "B", "R"),
  start_time = ymd_hms(c("2022-03-01 08:00:00", "2022-03-01 08:00:00",
                         "2022-03-01 08:30:00", "2022-03-01 09:00:00"),
                       tz = "UTC"),
  end_time   = ymd_hms(c("2022-03-01 08:00:00", "2022-03-01 08:00:00",
                         "2022-03-01 08:40:00", "2022-03-01 09:00:00"),
                       tz = "UTC")
)
tiny1_rates <- estimate_arrival_rates(
  tiny1,
  ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
  ymd_hms("2022-03-03 00:00:00", tz = "UTC")
)
expect_equal(nrow(tiny1_rates), 24)
expect_equal(tiny1_rates$observed_rate[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$availability[tiny1_rates$hour == 8], 0.5)
expect_equal(tiny1_rates$rate[tiny1_rates$hour == 8], 1)
expect_equal(sum(is.na(tiny1_rates$rate)), 23)

# Example 2: five bikes placed before a one-day window; three departures
# in hour 10 and one after the window. Availability 1 everywhere,
# rate 3 in hour 10, 0 elsewhere.
tiny2 <- tibble(
  start_station = c(rep("R", 5), rep("A", 4)),
  end_station   = c(rep("A", 5), rep("B", 4)),
  start_time = ymd_hms(c(rep("2022-02-28 12:00:00", 5),
                         "2022-03-01 10:05:00", "2022-03-01 10:20:00",
                         "2022-03-01 10:40:00", "2022-03-02 10:15:00"),
                       tz = "UTC")
)
tiny2$end_time <- tiny2$start_time
tiny2_rates <- estimate_arrival_rates(
  tiny2,
  ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
  ymd_hms("2022-03-02 00:00:00", tz = "UTC")
)
expect_true(all(tiny2_rates$availability == 1))
expect_equal(tiny2_rates$rate[tiny2_rates$hour == 10], 3)
expect_equal(sum(tiny2_rates$rate), 3)

# invalid inputs
expect_error(
  estimate_arrival_rates(tiny1,
                         ymd_hms("2022-03-03 00:00:00", tz = "UTC"),
                         ymd_hms("2022-03-01 00:00:00", tz = "UTC")),
  "window_end must be after window_start")
expect_error(
  estimate_arrival_rates(tiny1,
                         ymd_hms("2022-03-01 00:00:00", tz = "UTC"),
                         ymd_hms("2022-03-02 12:00:00", tz = "UTC")),
  "whole number of days")

# ---- simulate_arrivals() ----

set.seed(1560)
t0 <- ymd_hms("2022-03-01 00:00:00", tz = "UTC")
constant_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                         rate = 3)

# empty interval and zero / NA rates give a correctly structured empty table
empty_sim <- simulate_arrivals(constant_rates, t0, t0)
expect_equal(nrow(empty_sim), 0)
expect_equal(names(empty_sim), c("origin", "destination", "arrival_time"))
expect_true(inherits(empty_sim$arrival_time, "POSIXct"))
expect_equal(nrow(simulate_arrivals(mutate(constant_rates, rate = 0),
                                    t0, t0 + days(10))), 0)
expect_equal(nrow(simulate_arrivals(mutate(constant_rates, rate = NA_real_),
                                    t0, t0 + days(10))), 0)

# constant rate 3 per hour for 100 days: about 7,200 arrivals, sorted, in range
const_sim <- simulate_arrivals(constant_rates, t0, t0 + days(100))
expect_true(abs(nrow(const_sim) - 7200) < 4 * sqrt(7200))
expect_true(all(const_sim$arrival_time >= t0 &
                const_sim$arrival_time < t0 + days(100)))
expect_false(is.unsorted(const_sim$arrival_time))

# thinning: rates 2 and 8 in hours 0 and 1 only
two_hour_rates <- tibble(origin = "A", destination = "B", hour = 0:23,
                         rate = c(2, 8, rep(0, 22)))
two_hour_sim <- simulate_arrivals(two_hour_rates, t0, t0 + days(100))
expect_true(all(hour(two_hour_sim$arrival_time) %in% c(0, 1)))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 0) - 200) < 4 * sqrt(200))
expect_true(abs(sum(hour(two_hour_sim$arrival_time) == 1) - 800) < 4 * sqrt(800))

# invalid inputs
expect_error(simulate_arrivals(constant_rates, t0 + days(1), t0),
             "end_time must not be before start_time")
expect_error(simulate_arrivals(mutate(constant_rates, rate = -1),
                               t0, t0 + days(1)),
             "rates must be nonnegative")


# ---- fill_na_rates() ----

# Pair A->B has rates 2, 4 -> NA averaged as mean of 3
# Pair B->A has only NAs -> averaged to 0
raw_na_rates <- tibble(
  origin = c("A", "A", "A", "B", "B"),
  destination = c("B", "B", "B", "A", "A"),
  hour = c(0, 1, 2, 0, 1),
  rate = c(2, 4, NA_real_, NA_real_, NA_real_)
)
filled_rates <- fill_na_rates(raw_na_rates)
expect_false(any(is.na(filled_rates$rate)))
expect_equal(filled_rates$rate, c(2, 4, 3, 0, 0))

# invalid inputs
expect_error(fill_na_rates(tibble(origin = "A")),
             "must be a data frame with columns")


# ---- create_placements() ----

# 10 bikes across 3 stations -> 4, 3, 3 even split
even_5 <- create_placements(c("C", "A", "B", "R", "B"), fleet_size = 5, strategy = "even")
expect_equal(names(even_5), c("A", "B", "C"))
expect_equal(sum(even_5), 5)
expect_equal(as.integer(even_5), c(2, 2, 1))

# Estimated split: A has 60% of demand, B has 40%, C has 0%
est_rates <- tibble(
  origin = c("A", "B"),
  destination = c("B", "A"),
  hour = c(8, 8),
  rate = c(6, 4)
)
est_10 <- create_placements(c("A", "B", "C"), fleet_size = 10,
                            strategy = "estimated_demand", rates = est_rates)
expect_equal(sum(est_10), 10)
expect_equal(est_10[["A"]], 6)
expect_equal(est_10[["B"]], 4)
expect_equal(est_10[["C"]], 0)

# invalid inputs
expect_equal(create_placements(c("A", "B"), fleet_size = 0, strategy = "even"),
             c(A = 0, B = 0))
expect_error(create_placements(c("A", "B"), fleet_size = -5, strategy = "even"),
             "non-negative integer")
expect_error(create_placements(c("A", "B"), fleet_size = 10, strategy = "bad"),
             "either be even or estimated_demand")

# ---- evaluate_placement() ----

# A = 1, B = 0
# 1) 08:00 A -> B: served           (A=0, B=1)
# 2) 08:05 A -> B: unserved         (A=0, B=1)
# 3) 08:10 B -> B: served           (A=0, B=1)
initial_count <- c(A = 1, B = 0)
requests <- tibble(
  origin = c("A", "A", "B"),
  destination = c("B", "B", "B"),
  arrival_time = ymd_hms(c("2025-01-01 08:00:00",
                           "2025-01-01 08:05:00",
                           "2025-01-01 08:10:00"), tz = "UTC")
)
evaluation <- evaluate_placement(initial_count, requests)

expect_equal(evaluation$served, 2)
expect_equal(evaluation$unserved, 1)
expect_equal(evaluation$served + evaluation$unserved, nrow(requests))
expect_equal(evaluation$service_rate, 2 / 3)
expect_true(all(evaluation$final_inventory >= 0))
expect_equal(evaluation$final_inventory, c(A = 0, B = 1))
expect_equal(sum(evaluation$final_inventory), sum(initial_count))

# Empty table returns 0 served/unserved and everything unchanged
empty_eval <- evaluate_placement(initial_count, requests[0, ])
expect_equal(empty_eval$served, 0)
expect_equal(empty_eval$unserved, 0)
expect_true(is.na(empty_eval$service_rate))
expect_equal(empty_eval$final_inventory, initial_count)

# invalid inputs
expect_error(evaluate_placement(c(A = -1, B = 2), requests),
             "named vector of non-negative integers")
expect_error(evaluate_placement(c(A = 1, B = 0), tibble(origin = "A")),
             "must be a data frame with columns")
expect_error(evaluate_placement(c(A = 1), requests),
             "must exist in initial_count")

# ---- simulate_placement_comparison() ----

set.seed(1560)
tiny_rates <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)
placements_list <- list(
  even = c(A = 1, B = 1),
  estimated_demand = c(A = 2, B = 0)
)
comparison <- simulate_placement_comparison(
  tiny_rates,
  placements_list,
  t0,
  t0 + days(1),
  n_days = 5
)
expect_equal(nrow(comparison), 10)
expect_equal(
  comparison$total_requests[comparison$strategy == "even"],
  comparison$total_requests[comparison$strategy == "estimated_demand"]
)

# invalid inputs
expect_error(simulate_placement_comparison(
  tiny_rates, list(c(A = 1)), t0, t0 + days(1)),"named list")
expect_error(simulate_placement_comparison(
  tiny_rates, placements_list, t0, t0 + days(1), n_days = 0),"positive integer")

cat("All checks passed. Certainly.\n")
