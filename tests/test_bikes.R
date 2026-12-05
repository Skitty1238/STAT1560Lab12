
# import week 11/12 functions
source("./bike_functions.R")
source("./placement_functions.R")

# simulation settings
total_bikes <- 100
n_sims <- 10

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

# get all stations 
stations <- unique(rates$origin)

# GENERATE BIKE PLACEMENTS

# Approach 1: distribute bikes evenly across all stations
placements_even <- even_placement(stations, total_bikes)

# Approach 2: demand-based placement
placements_demand <- demand_placement(rates, total_bikes)
