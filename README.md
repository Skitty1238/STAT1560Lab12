# STAT1560Lab12
STAT1560 Lab12

## Files and Functions

- `bike_functions.R`: Contains functions for estimating hourly arrival rates (`estimate_arrival_rates()`) and simulating customer requests (`simulate_arrivals()`).
- `placement_functions.R`: Contains functions for generating even and demand-based placements (`even_placement()` and `demand_placement()`) and evaluating incomplete trips (`incomplete_trips_info()`).
- `run_analysis.R`: Runs the simulation, compares both placements, and generates summary statistics and a boxplot.
- `tests/`: Contains individual function tests and an end-to-end integration test.
- `results/`: Contains the generated tables and figure.

## Required Packages

- tidyverse
- lubridate
- testthat

## Data and Assumptions

My analysis uses the data from `sample_bike.csv`. The dataset should be placed in the `data/` folder and is excluded from GitHub.

The lab assumes that hourly arrival rates repeat each day and that travel between stations is instantaneous. 
Rather than assuming zero demand, I replace missing arrival rates with the mean rate for the corresponding origin–destination pair, or the overall mean if all rates for that pair are missing.
This preserves the demand specific to the station pair where possible, although it may not fully capture hourly variations in demand.

## Running the Tests and Analysis

From the main project directory, run:

```r
source("tests/test_bikes.R")
source("tests/test_integration.R")
source("run_analysis.R")
```

Simulation settings can be changed at the beginning of `run_analysis.R`.

## Recommendation

I would recommend the demand-based placement approach, which served approximately 35 additional requests per day and reduced the average proportion of incomplete trips from 25.00% to 21.78%. 
These results suggest that distributing bikes proportionally to estimated outgoing demand is more effective than distributing bikes evenly across stations in our model.


