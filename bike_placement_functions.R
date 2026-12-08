# bike_placement_functions.R
# Functions to handle bike placement such as generating initial bike placements,
# working with NA values, evaluate placements on simulated requests across
# multiple days.

library(tidyverse)


#' Fill/handle NA rates before simulating
#'
#' @description Replace NA arrival rates that happened when origin station
#' had zero bike availability during an hour. Replace with origin-destination
#' pair's average estimated rate across hours where bikes were available.
#'
#' @param rates data frame output from estimate_arrival_rates()
#' @return tibble same as `rates` but with no NA values
fill_na_rates <- function(rates) {
  # Stop condition
  required_cols <- c("origin", "destination", "hour", "rate")
  if (!is.data.frame(rates) || !all(required_cols %in% names(rates))) {
    stop("rates must be a data frame with columns origin, destination, hour, and rate")
  }
  
  # Main
  rates %>%
    group_by(origin, destination) %>%
    mutate(
      avg_rate = mean(rate, na.rm = TRUE),
      avg_rate = if_else(is.nan(avg_rate), 0, avg_rate),
      rate = if_else(is.na(rate), avg_rate, rate)
    ) %>%
    ungroup() %>%
    select(-avg_rate)
}


#' Create bike placements given fixed fleet size
#'
#' @description Method to allocate fleet of bikes across all stations 
#' using either an even allocation or one based on estimated demand.
#'
#' @param stations character vector of all stations
#' @param fleet_size single non-negative integer of total bikes
#' @param strategy character either "even" or "estimated_demand"
#' @param rates data frame output from estimate_arrival_rates()
#' @return named integer vector of bike counts at each station ID
create_placements <- function(stations,
                              fleet_size,
                              strategy = c("even", "estimated_demand"),
                              rates = NULL) {

  # Stop conditions
  if (!is.character(stations) || length(stations) == 0 || any(is.na(stations))) {
    stop("stations must be a non-empty character vector without missing values")
  }
  stations <- sort(unique(stations[stations != "R"]))
  if (length(stations) == 0) {
    stop("stations must contain at least one non-rebalancing station")
  }
  if (length(strategy) > 1) strategy <- strategy[1]
  if (!(strategy %in% c("even", "estimated_demand"))) {
    stop("strategy chosen must either be even or estimated_demand") 
  }
  if (!is.numeric(fleet_size) || length(fleet_size) != 1 ||
      !is.finite(fleet_size) || fleet_size < 0 || fleet_size %% 1 != 0) {
    stop("fleet_size must be a single non-negative integer")
  }
  fleet_size <- as.integer(fleet_size)
  n_stations <- length(stations)
  
  if (fleet_size == 0) {
    return(setNames(rep(0, n_stations), stations))
  }
  
  if (strategy == "even") {
    weights <- rep(1 / n_stations, n_stations)
  } else {
    if (is.null(rates) || !is.data.frame(rates) ||
        !all(c("origin", "rate") %in% names(rates))) {
      stop("rates with columns origin and rate is required for estimated_demand strategy")
    }
    
    station_demand <- rates %>%
      filter(origin %in% stations) %>%
      group_by(origin) %>%
      summarize(total_rate = sum(rate, na.rm = TRUE), .groups = "drop")
    
    demand_vec <- setNames(rep(0, n_stations), stations)
    demand_vec[station_demand$origin] <- station_demand$total_rate
    
    if (sum(demand_vec) <= 0) {
      weights <- rep(1 / n_stations, n_stations)
    } else {
      weights <- as.numeric(demand_vec) / sum(demand_vec)
    }
  }
  
  # Largest-remainder (Hamilton) method so integer counts sum to fleet_size
  exact_alloc <- weights * fleet_size
  base_alloc <- as.integer(floor(exact_alloc))
  remainder <- fleet_size - sum(base_alloc)
  
  if (remainder > 0) {
    frac_parts <- exact_alloc - base_alloc
    top_idx <- order(frac_parts, decreasing = TRUE)[seq_len(remainder)]
    base_alloc[top_idx] <- base_alloc[top_idx] + 1
  }
  
  setNames(base_alloc, stations)
}


#' Evaluate a bike placement choice against day of estimated bike rate
#'
#' @description Simulates requests and tracks bike count across stations. 
#' If station has at least one bike, request is served s.t. origin inventory 
#' decreases by 1 and destination inventory increases by 1. If the
#' origin is empty, the request is unserved + inventories not changed.
#'
#' @param initial_count integer vector of starting bikes at each station
#' @param requests data frame of simulated requests
#' @return list:
#'  - served: integer count of fulfilled requests
#'  - unserved: integer count of unfulfilled requests
#'  - total_requests: integer total requests
#'  - service_rate: numeric proportion of served requests (NA if none requests)
#'  - final_inventory: integer vector of final bikes per station
evaluate_placement <- function(initial_count, requests) {
  # Stop conditions
  if (is.null(names(initial_count)) || any(names(initial_count) == "") ||
      !is.numeric(initial_count) || any(!is.finite(initial_count)) ||
      any(initial_count < 0) || any(initial_count %% 1 != 0)) {
    stop("initial_count must be a named vector of non-negative integers")
  }
  
  required_cols <- c("origin", "destination", "arrival_time")
  if (!is.data.frame(requests) || !all(required_cols %in% names(requests))) {
    stop("requests must be a data frame with columns origin, destination, and arrival_time")
  }
  
  inv <- setNames(as.integer(initial_count), names(initial_count))
  n_req <- nrow(requests)
  
  if (n_req == 0) {
    return(list(
      served = 0,
      unserved = 0,
      total_requests = 0,
      service_rate = NA_real_,
      final_inventory = inv
    ))
  }
  
  # Ensure requests are processed in chronological order
  requests <- requests %>% arrange(arrival_time)
  origins <- as.character(requests$origin)
  destinations <- as.character(requests$destination)
  
  if (!all(origins %in% names(inv)) || !all(destinations %in% names(inv))) {
    stop("all request origins and destinations must exist in initial_count")
  }
  
  served <- 0
  unserved <- 0
  
  for (i in seq_len(n_req)) {
    orig <- origins[i]
    dest <- destinations[i]
    
    if (inv[orig] >= 1) {
      inv[orig] <- inv[orig] - 1
      inv[dest] <- inv[dest] + 1
      served <- served + 1
    } else {
      unserved <- unserved + 1
    }
  }
  
  list(
    served = served,
    unserved = unserved,
    total_requests = n_req,
    service_rate = served / n_req,
    final_inventory = inv
  )
}


#' Compare multiple placements with multiple day simulations
#'
#' @description Simulates multiple independent days of requests using
#' simulate_arrivals() and evaluates each strategy on the same simulated 
#' group of requests to compare them in pairs (groups)
#'
#' @param rates data frame of hourly rates
#' @param placements list of initial_count vectors to compare
#' @param sim_start POSIXct start of simulation day
#' @param sim_end POSIXct end of simulation day
#' @param n_days positive integer number of simulated days
#' @return tibble with day, strategy, served, unserved, 
#'          total_requests, service_rate
simulate_placement_comparison <- function(rates,
                                          placements,
                                          sim_start,
                                          sim_end,
                                          n_days = 150) {
  # Stop conditions
  if (!is.list(placements) || is.null(names(placements)) ||
      any(names(placements) == "")) {
    stop("placements must be a named list of initial_count vectors")
  }
  if (!is.numeric(n_days) || length(n_days) != 1 ||
      n_days < 1 || n_days %% 1 != 0) {
    stop("n_days must be a single positive integer")
  }
  
  results_list <- vector("list", n_days * length(placements))
  idx <- 1
  
  for (d in seq_len(n_days)) {
    daily_requests <- simulate_arrivals(rates, sim_start, sim_end)
    
    for (strat_name in names(placements)) {
      eval_res <- evaluate_placement(placements[[strat_name]], daily_requests)
      results_list[[idx]] <- tibble(
        day = d,
        strategy = strat_name,
        served = eval_res$served,
        unserved = eval_res$unserved,
        total_requests = eval_res$total_requests,
        service_rate = eval_res$service_rate
      )
      idx <- idx + 1
    }
  }
  
  bind_rows(results_list)
}