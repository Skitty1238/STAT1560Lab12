library(tidyverse)
library(lubridate)


# import week 11/12 functions
source("./bike_functions.R")
source("./placement_functions.R")

# simulation settings
total_bikes <- 100
n_sims <- 150

# observation window for estimating demand
window_start <- "2022-02-16"
window_end <- "2022-02-22"

# window for simulating one day of demand
day_simulation_start <- "2022-02-22"
day_simulation_end <- "2022-02-23"

# seed
set.seed(1560)

# ESTIMATE CUSTOMER DEMAND

# import trip data
bikes <- read_csv("../../Data/sample_bike.csv",
                  col_types = cols(
                    start_time = col_character(),
                    end_time = col_character()
                  )) %>%
  select(-1)

# estimate hourly arrival rates for each origin/destination pair
rates <- estimate_arrival_rates(bikes, window_start, window_end)

# handle missing arrival rates
overall_mean <- mean(rates$rate, na.rm = TRUE)

rates <- rates %>%
  group_by(origin, destination) %>%
  mutate(rate = if_else(is.na(rate),
                        mean(rate, na.rm = TRUE),
                        rate)) %>%
  ungroup()

# use overall mean if all hourly rates for a pair were missing
rates$rate[is.na(rates$rate)] <- overall_mean

# get all stations 
stations <- unique(rates$origin)

# GENERATE BIKE PLACEMENTS

# Approach 1: distribute bikes evenly across all stations
placements_even <- even_placement(stations, total_bikes)

# Approach 2: demand-based placement
placements_demand <- demand_placement(rates, total_bikes)

# verify both approaches allocate the same number of bikes
sum(placements_even$placement) == total_bikes
sum(placements_demand$placement) == total_bikes

# SIMULATE CUSTOMER DEMAND

# list to store customer requests for each simulated day
simulated_days <- list()

# simulate n_sims days of customer demand
for (i in 1:n_sims) {
  
  simulated_days[[i]] <- simulate_arrivals(
    rates, day_simulation_start, day_simulation_end
  )
}

# EVALUATE BIKE PLACEMENTS

# pre allocate dataframes for results
even_results <- data.frame(
  day = 1:n_sims,
  total_trips = rep(0, n_sims),
  total_incomplete = rep(0, n_sims),
  mean_incomplete = rep(0, n_sims),
  prop_incomplete = rep(0, n_sims)
)

demand_results <- even_results # same

# evaluate both placements for each simulated day
for (i in 1:n_sims) {
  
  # get customer demand for the current day
  day_arrivals <- simulated_days[[i]]
  
  # evaluate both placements using the same demand
  result_even <- incomplete_trips_info(day_arrivals, placements_even)
  result_demand <- incomplete_trips_info(day_arrivals, placements_demand)
  
  # record metrics for even placement
  even_results$total_trips[i] <- result_even$total_trips
  even_results$total_incomplete[i] <- result_even$total_incomplete
  even_results$mean_incomplete[i] <- result_even$mean_incomplete
  even_results$prop_incomplete[i] <- result_even$prop_incomplete
  
  # record metrics for demand-based placement
  demand_results$total_trips[i] <- result_demand$total_trips
  demand_results$total_incomplete[i] <- result_demand$total_incomplete
  demand_results$mean_incomplete[i] <- result_demand$mean_incomplete
  demand_results$prop_incomplete[i] <- result_demand$prop_incomplete
}

# COMPARE PLACEMENT APPROACHES

# label each placement approach
even_results$approach <- "Even"
demand_results$approach <- "Demand-based"

# combine results from both approaches
all_results <- rbind(even_results, demand_results) %>%
  mutate(total_served = total_trips - total_incomplete)

# calculate average metrics across all simulated days
summary_results <- all_results %>%
  group_by(approach) %>%
  summarise(
    avg_total_trips = mean(total_trips),
    avg_total_incomplete = mean(total_incomplete),
    avg_total_served = mean(total_served),
    avg_mean_incomplete = mean(mean_incomplete),
    avg_prop_incomplete = mean(prop_incomplete, na.rm = TRUE)
  ) %>%
  ungroup()

summary_results

# RESULTS

# compare proportion of incomplete trips across approaches
comparison_plot <- ggplot(
  all_results,
  aes(x = approach,
      y = prop_incomplete,
      fill = approach)) +
  geom_boxplot() +
  labs(
    title = "Comparison of Bike Placement Approaches",
    x = "Placement Approach",
    y = "Proportion of Incomplete Trips") +
  theme_minimal()

comparison_plot


# Saving results

# save summary table
write_csv(summary_results, "results/summary_results.csv")

# save simulation results for all days
write_csv(all_results, "results/all_results.csv")

# save comparison plot
ggsave(
  "results/comparison_plot.png",
  plot = comparison_plot,
  width = 8,
  height = 6,
  dpi = 300
)
