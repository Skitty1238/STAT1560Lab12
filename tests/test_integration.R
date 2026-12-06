# import week 11/12 functions
source("./bike_functions.R")
source("./placement_functions.R")

set.seed(1560)

# simulation settings
total_bikes <- 3
window_start <- "2022-02-16"
window_end <- "2022-02-18"
day_simulation_start <- "2022-02-18"
day_simulation_end <- "2022-02-19"

# create small sample dataset (copied test 1 from other testing script)
test_data <- data.frame(
  start_station = c("R", "A", "R"),
  end_station = c("A", "B", "A"),
  start_time = c(
    "2022-02-16 07:55:00",
    "2022-02-16 08:30:00",
    "2022-02-17 07:55:00"
  ),
  end_time = c(
    "2022-02-16 08:00:00",
    "2022-02-16 08:45:00",
    "2022-02-17 08:00:00"
  )
)

# estimate customer demand
rates <- estimate_arrival_rates(
  test_data, window_start, window_end
)

# handle missing arrival rates
overall_mean <- mean(rates$rate, na.rm = TRUE)

rates <- rates %>%
  group_by(origin, destination) %>%
  mutate(rate = if_else(is.na(rate),
                        mean(rate, na.rm = TRUE),
                        rate)) %>%
  ungroup()

rates$rate[is.na(rates$rate)] <- overall_mean

# generate both placements
stations <- unique(rates$origin)

placements_even <- even_placement(stations, total_bikes)
placements_demand <- demand_placement(rates, total_bikes)

# simulate one day of customer demand
day_arrivals <- simulate_arrivals(
  rates, day_simulation_start, day_simulation_end
)

# evaluate both placements using the same requests
result_even <- incomplete_trips_info(
  day_arrivals, placements_even
)

result_demand <- incomplete_trips_info(
  day_arrivals, placements_demand
)

# check that no missing arrival rates remain
testthat::expect_false(anyNA(rates$rate))

# check that both approaches allocate the entire fleet
testthat::expect_equal(sum(placements_even$placement), total_bikes)
testthat::expect_equal(sum(placements_demand$placement), total_bikes)

# check that station labels are consistent
testthat::expect_setequal(placements_even$station, stations)
testthat::expect_setequal(placements_demand$station, stations)

# check that both approaches evaluate all simulated requests
testthat::expect_equal(result_even$total_trips, nrow(day_arrivals))
testthat::expect_equal(result_demand$total_trips, nrow(day_arrivals))

# check that final inventories are nonnegative
testthat::expect_true(all(result_even$station_data$inventory >= 0))
testthat::expect_true(all(result_demand$station_data$inventory >= 0))

# check that both approaches conserve the total number of bikes
testthat::expect_equal(
  sum(result_even$station_data$inventory), total_bikes
)

testthat::expect_equal(
  sum(result_demand$station_data$inventory), total_bikes
)

# check that incomplete trip counts are valid
testthat::expect_true(
  between(result_even$total_incomplete, 0, nrow(day_arrivals))
)

testthat::expect_true(
  between(result_demand$total_incomplete, 0, nrow(day_arrivals))
)