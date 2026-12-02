#' Incomplete Trips Info
#' 
#' Given a dataframe of arrival data for a single day, as well as
#' a dataframe of initial bike placements across all stations,
#' calculates metrics summarizing trips that would be incomplete (i.e.
#' demand that would not be met) for the particular placement configuration. 
#' A trip is considered incomplete when there are no bikes at the origin 
#' station. Travel time between origin and destination is considered 
#' instantaneous.
#' 
#' @param day_arrivals A dataframe containing simulated demand for one day. 
#' Should contain columns "origin", "destination", and "arrival_time" for each 
#' simulated customer request, sorted by arrival_time. Should be the dataframe
#' returned by simulate_arrivals().
#'
#' @param placements A dataframe with columns "station" and "placement", 
#' containing starting bike placements (i.e. starting inventory) for each
#' station.
#' 
#' @return A list containing the total number of trips (total_trips),
#' the total number of incomplete trips (total_incomplete),
#' the mean number of incomplete trips across stations (mean_incomplete),
#' the proportion of incomplete trips as compared to total trips (prop_incomplete),
#' and the final placements and inventory data per station (station_data).

incomplete_trips_info <- function(day_arrivals, placements) {
  
  # assumes events are pre-sorted by arrival time
  
  # initialize inventory and incomplete trips at each station
  placements$inventory <- placements$placement
  placements$incomplete <- 0
  
  # loop through each request
  if (nrow(day_arrivals) > 0) {
    for (i in 1:nrow(day_arrivals)) {
      
      # get origin/destination stations
      origin <- day_arrivals$origin[i]
      destination <- day_arrivals$destination[i]
      
      origin_row <- placements$station == origin
      destination_row <- placements$station == destination
      
      # check if bike available at origin
      if (placements$inventory[origin_row] > 0) {
        
        # remove bike from origin
        placements$inventory[origin_row] <- placements$inventory[origin_row] - 1
        
        # add bike to destination
        placements$inventory[destination_row] <- 
          placements$inventory[destination_row] + 1
        
      } else { # record incomplete trip at  origin
        
        placements$incomplete[origin_row] <- placements$incomplete[origin_row] + 1
      }
    }
  }
  
  # calculate metrics for the day
  total_trips <- nrow(day_arrivals)
  total_incomplete <- sum(placements$incomplete)
  mean_incomplete <- mean(placements$incomplete)

  prop_incomplete <- if_else(total_trips > 0,
                             total_incomplete / total_trips,
                             NA)
                             
  return(list(
    total_trips = total_trips,
    total_incomplete = total_incomplete,
    mean_incomplete = mean_incomplete,
    prop_incomplete = prop_incomplete,
    station_data = placements
  ))
}

#' Event Placement
#' 
#' Given a vector of all stations and a total number of available bikes, evenly
#' distributes the bikes across all stations. Leftover bikes are added to the 
#' remainder amount of stations (i.e. 1 each).
#' 
#' @param stations Vector of all stations in the bike network
#' @param total_bikes Integer total number of bikes to distribute across
#' the network
#' 
#' @return A dataframe of bike placements per staton, containing the 
#' columns "station", and "placement".
#' 
even_placement <- function(stations, total_bikes) {
  
  n_stations <- length(stations)
  
  # calculate bikes per station / leftover bikes
  bikes_per_station <- floor(total_bikes / n_stations)
  leftover <- total_bikes %% n_stations # modulo
  
  # initialize equal placements
  placements <- data.frame(
    station = stations,
    placement = rep(bikes_per_station, n_stations)
  )
  
  # distribute leftover bikes 
  if (leftover > 0) {
    placements$placement[1:leftover] <- placements$placement[1:leftover] + 1
  }
  
  return(placements)
}

# distributes bikes in proportion to estimated daily demand
# takes in estimated hourly arrival rates and total fleet size
# returns a dataframe containing station and placement


#' Demand Placement
#' 
#' Given a dataframe of hourly arrival rates for stations on one day, 
#' and a total number of available bikes, proportionally distributes 
#' the bikes across all stations by their aggregated arrival rate for that day,
#' as compared to the total arrival rate for all stations on that day. Leftover
#' bikes are distributed (1 each) to the remainder amount of stations arranged
#' by decreasing summed demand (i.e. the leftover bikes are given to stations 
#' with more demand for that day)
#' 
#' @param rates Dataframe of hourly arrival rates for all origin/destination 
#' station pairs on one day -- i.e. the dataframe returned by 
#' estimate_arrival_rates()
#' @param total_bikes Integer total number of bikes to distribute across
#' the network
#' 
#' @return A dataframe of bike placements per staton, containing the 
#' columns "station", and "placement".
#' 
demand_placement <- function(rates, total_bikes) {
  
  # calculate estimated daily outgoing demand for each station
  placements <- rates %>%
    group_by(station = origin) %>%
    summarise(demand = sum(rate, na.rm = TRUE)) %>% # get total demand rate for each station
    ungroup()
  
  # calculate total daily demand across all stations
  total_demand <- sum(placements$demand)
  
  # use even placement if estimated demand is zero everywhere
  if (total_demand == 0) {
    return(even_placement(placements$station, total_bikes))
  }
  
  # calculate each station proportion of overall demand
  placements$prop_demand <- placements$demand / total_demand
  
  # calculate best distribution of bikes for each station (non-integer)
  placements$ideal <- placements$prop_demand * total_bikes
  
  # round down to obtain whole numbers of bikes
  placements$placement <- floor(placements$ideal)
  
  # calculate num of leftover bikes
  leftover <- total_bikes - sum(placements$placement)
  
  # prioritize stations with highest demand
  placements <- placements %>%
    arrange(desc(demand))
  
  # distribute leftover bikes
  if (leftover > 0) {
    placements$placement[1:leftover] <- placements$placement[1:leftover] + 1
  }
  
  # return required columns
  return(placements %>%
           select(station, placement))
}