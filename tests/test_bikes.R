# import week 11/12 functions
source("./bike_functions.R")
source("./placement_functions.R")

set.seed(1560)


# Test 1 -- rate estimation

# Day 1:
# 1 bike arrives at station A at 8:00 AM (rebalancing)
# Customer trip from A to B departs at 8:30 AM
# Bike arrives at B at 8:45 AM

# Day 2:
# 1 bike arrives at station A at 8:00 AM (rebalancing)
# No more trips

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

test_rates <- estimate_arrival_rates(
  test_data,
  "2022-02-16",
  "2022-02-18"
)

# Expected values (for trips from A to B at hour 8)
# x-hat (observed rate) = (1+0)/2 = 0.5
# alpha-hat (bike availability) = (30+60)/(60x2) = 0.75
# lambda-hat (adjusted arrival rate) = 0.5/0.75 = 0.67

# check rate from A to B during hour 8
test_rate <- test_rates %>%
  filter(origin == "A",
         destination == "B",
         hour == 8)

testthat::expect_equal(nrow(test_rate), 1)
testthat::expect_equal(test_rate$observed_rate, 0.5)
testthat::expect_equal(test_rate$availability, 0.75)
testthat::expect_equal(test_rate$rate, 2/3)

# check rate when no trips occur but bikes are available
test_zero <- test_rates %>%
  filter(origin == "A", destination == "A", hour == 8)

testthat::expect_equal(test_zero$rate, 0)

# check rate when bike availability is zero
test_na <- test_rates %>%
  filter(origin == "A", destination == "B", hour == 7)

testthat::expect_equal(test_na$availability, 0)
testthat::expect_true(is.na(test_na$rate))

# check that all station pair/hour combinations exist
testthat::expect_equal(nrow(test_rates), 2 * 2 * 24)


# Test 2 -- arrival simulation

# check that zero arrival rates produce no requests
zero_rates <- data.frame(
  origin = "A",
  destination = "B",
  hour = 0:23,
  rate = 0
)

zero_arrivals <- simulate_arrivals(
  zero_rates, "2022-02-16", "2022-02-17"
)

testthat::expect_equal(nrow(zero_arrivals), 0)

# check validity of simulated arrivals
test_sim_rates <- data.frame(
  origin = "A",
  destination = "B",
  hour = 0:23,
  rate = 0
)

# assign arrival rate of 5 to hour 8 and hour 9
test_sim_rates$rate[test_sim_rates$hour %in% c(8, 9)] <- 5

test_arrivals <- simulate_arrivals(
  test_sim_rates, "2022-02-16", "2022-02-17"
)

# check that arrivals were generated
testthat::expect_true(nrow(test_arrivals) > 0)

# check origin and destination stations
testthat::expect_true(all(test_arrivals$origin == "A"))
testthat::expect_true(all(test_arrivals$destination == "B"))

# check arrivals happen in hours of positive demand
testthat::expect_true(all(hour(test_arrivals$arrival_time) %in% c(8, 9)))

# check arrival times are within simulation window
testthat::expect_true(all(
  test_arrivals$arrival_time >= as.POSIXct("2022-02-16", tz = "UTC") &
    test_arrivals$arrival_time < as.POSIXct("2022-02-17", tz = "UTC")
))

# check average arrival count over repeated simulations
n_test_sims <- 200
arrival_counts <- numeric(n_test_sims)

for (i in 1:n_test_sims) {
  
  arrivals <- simulate_arrivals(
    test_sim_rates, "2022-02-16", "2022-02-17"
  )
  
  arrival_counts[i] <- nrow(arrivals)
}

# expected average number of arrivals is between 9 and 11
# (should be 10 but could be higher/lower b/c of randomness)
testthat::expect_true(between(mean(arrival_counts), 9, 11))


# Test 3 -- even placements

test_stations <- c("A", "B", "C")

test_even <- even_placement(test_stations, 10)

# check expected placement
testthat::expect_equal(test_even$placement, c(4, 3, 3))

# check station labels
testthat::expect_equal(test_even$station, test_stations)

# check all bikes allocated
testthat::expect_equal(sum(test_even$placement), 10)

# check no station has negative inventory
testthat::expect_true(all(test_even$placement >= 0))


# Test 4 -- demand placements

# A to B hour 8 = rate 4
# A to C hour 9 = rate 2
# B to A hour 8 = rate 3
# C to A hour 8 = rate 1

# Station A demand = 4+2 = 6
# Station B = 3
# Station C = 1

# Proportional demand
# A = 0.6
# B = 0.3
# C = 0.1


test_demand_rates <- data.frame(
  origin = c("A", "A", "B", "C"),
  destination = c("B", "C", "A", "A"),
  hour = c(8, 9, 8, 8),
  rate = c(4, 2, 3, 1)
)

test_demand <- demand_placement(test_demand_rates, 12)
# So A gets 0.6 x 12 = 7.2 floored = 7
# B gets 0.3 x 12 = 3.6 floored = 3
# C gets 0.1 x 12 = 1.2 floored = 1
# Remaining bikes = 1 (given 1 each to station w/ most demand, i.e. A)

# check expected placement
testthat::expect_equal(test_demand$placement, c(8, 3, 1))

# check station labels
testthat::expect_equal(test_demand$station, c("A", "B", "C"))

# check all bikes allocated
testthat::expect_equal(sum(test_demand$placement), 12)

# check no station has negative inventory
testthat::expect_true(all(test_demand$placement >= 0))

# check zero demand defaults to even placement
test_demand_rates$rate <- 0
test_zero_demand <- demand_placement(test_demand_rates, 10)
testthat::expect_equal(test_zero_demand, test_even)

# Test 5 -- demand placements

test_placements <- data.frame(
  station = c("A", "B", "C"),
  placement = c(2, 1, 0)
)

test_day_arrivals <- data.frame(
  origin = c("A", "A", "A", "B", "C"),
  destination = c("B", "C", "B", "B", "A"),
  arrival_time = as.POSIXct(c(
    "2022-02-16 08:00:00",
    "2022-02-16 09:00:00",
    "2022-02-16 10:00:00",
    "2022-02-16 11:00:00",
    "2022-02-16 12:00:00"
  ), tz = "UTC")
)

test_eval <- incomplete_trips_info(
  test_day_arrivals, test_placements
)

# Expected values:

# initial inventories: A = 2, B = 1, C = 0

# A -> B (served) = A - 1, B + 1
# A -> C (served) = A - 1, C + 1 [A is now empty]
# A -> B (unserved)
# B -> B (served)
# C -> A (served) = A + 1, C - 1

# final inventories: A = 2, B = 2, C = 0


# total trips = 5
# incomplete trips = 1 (trip 3)
# mean incomplete trips = 1 / 3 stations
# prop of incomplete trips = 1 / 5 = 0.2
# total served trips = 5 - 1 = 4
# incomplete trips per station = A = 1, B = 0, C = 0

# check calculated metrics
testthat::expect_equal(test_eval$total_trips, 5)
testthat::expect_equal(test_eval$total_incomplete, 1)
testthat::expect_equal(test_eval$mean_incomplete, 1/3)
testthat::expect_equal(test_eval$prop_incomplete, 0.2)

# check final station inventories
testthat::expect_equal(
  test_eval$station_data$inventory, c(1, 2, 0)
)

# check incomplete trips at each station
testthat::expect_equal(
  test_eval$station_data$incomplete, c(1, 0, 0)
)

# check that final inventories are nonnegative
testthat::expect_true(
  all(test_eval$station_data$inventory >= 0)
)

# check that bikes are conserved
testthat::expect_equal(
  sum(test_eval$station_data$inventory),
  sum(test_placements$placement)
)

# check number of served trips
testthat::expect_equal(
  test_eval$total_trips - test_eval$total_incomplete, 4
)
