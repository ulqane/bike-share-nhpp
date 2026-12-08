# run_analysis.R
# Runs the entire bike placement pipeline simulation comparison
# Prints summary metrics + paired statistical tests, saving outputs to results/

library(tidyverse)

# --- File Stuff --- 
source("bike_functions.R")
source("bike_placement_functions.R")

data_path <- file.path("data", "sample_bike.csv")
results_dir <- "results"

if (!dir.exists(results_dir)) {
  dir.create(results_dir, recursive = TRUE)
}
if (!file.exists(data_path)) {
  stop("Missing data/sample_bike.csv")
}

# --- Settings ---
fleet_size <- 200
n_days <- 150
set.seed(1560)

# --- Load Data & Estimate Rates ---
bikes <- read_csv(data_path)

# Find day bounds in sample_bike
min_day <- floor_date(min(bikes$start_time), unit = "day")
max_day <- ceiling_date(max(bikes$end_time), unit = "day")
if (max_day <= min_day) {
  max_day <- min_day + days(1)
}

raw_rates <- estimate_arrival_rates(bikes, min_day, max_day)
clean_rates <- fill_na_rates(raw_rates)

all_stations <- sort(unique(c(bikes$start_station, bikes$end_station)))
physical_stations <- all_stations[all_stations != "R"]

# --- Build Placements & Run Simulation ---
even_placement <- create_placements(
  stations = physical_stations,
  fleet_size = fleet_size,
  strategy = "even"
)

weighted_placement <- create_placements(
  stations = physical_stations,
  fleet_size = fleet_size,
  strategy = "estimated_demand",
  rates = clean_rates
)

placements_list <- list(
  even = even_placement,
  weighted = weighted_placement
)

sim_start <- ymd_hms("2020-06-25 00:00:00", tz = tz(min_day))
sim_end <- sim_start + days(1)

sim_results <- simulate_placement_comparison(
  rates = clean_rates,
  placements = placements_list,
  sim_start = sim_start,
  sim_end = sim_end,
  n_days = n_days
)

# ---- Summary Statistics & Paired Comparison ----
summary_table <- sim_results %>%
  group_by(strategy) %>%
  summarize(
    mean_served = mean(served),
    mean_unserved = mean(unserved),
    mean_service_rate = mean(service_rate, na.rm = TRUE),
    .groups = "drop"
  )

# Paired daily difference (weighted minus even)
wide_served <- sim_results %>%
  select(day, strategy, served) %>%
  pivot_wider(names_from = strategy, values_from = served) %>%
  mutate(diff_served = weighted - even)

paired_t <- t.test(wide_served$diff_served)

summary_table <- summary_table %>%
  mutate(
    mean_diff_vs_even = if_else(strategy == "weighted",
                                mean(wide_served$diff_served), 0),
    p_value_vs_even = if_else(strategy == "weighted",
                              paired_t$p.value, NA_real_)
  )

write_csv(summary_table, "results/summary_table.csv")

# Plot for comparison
p <- ggplot(sim_results, aes(x = strategy, y = served)) +
  geom_boxplot() +
  labs(
    title = "Served Requests per Day by Strategy",
    x = "Strategy",
    y = "Served Requests"
  ) +
  theme_minimal()
ggsave("results/comparison_plot.png", plot = p, width = 7, height = 5)

print(summary_table)
print(paired_t)

cat("Output at results/summary_table.csv and results/comparison_plot.png\n")