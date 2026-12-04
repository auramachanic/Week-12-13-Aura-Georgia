
#Still need to add tests but this seems to be working alright as a start!
#Bc of the tests already in estimate and simulate functions idk how many tests
#we need for those inputs, but ik probably

# Wait ok I made some slight updates so that this takes in a df of arrivals
# and then doesn't simulate arrivals inside of it that way
# And then I think that covers the job of allocation_demand as well but I kept
# it saved also in case? 


evaluate_demand <- function(allocation, arrivals) {
  
  if(!all(c(arrivals$origin, arrivals$destination) %in% names(allocation))) {
    stop("arrivals contain stations missing from allocation")
  }
  
  #Number of bikes remaining
  bikes_left <- allocation
  
  #Number of customers served
  customers_served <- 0
  
  #Determining where bikes are needed
  bikes_needed <- tibble(station = names(allocation),
                          needed_bikes = 0)
  
  #Evaluating based on arrivals
  for (i in seq_len(nrow(arrivals))) {
    #Evaluating current trip
    current_origin <-  arrivals$origin[i]
    
    #Curernt destination
    current_destination <- arrivals$destination[i]
    
    #Determining amount of bikes left
    if (bikes_left[current_origin] > 0) {
      #Less bikes at origin
      bikes_left[current_origin]<- bikes_left[current_origin] - 1
      #More bikes at destination
      bikes_left[current_destination] <- bikes_left[current_destination] + 1
      #Successfully served customer!
      customers_served <- customers_served + 1
      
    } else {
      #Station being evaluated
      station_eval <- bikes_needed$station == current_origin
      #Updating bike counter
      bikes_needed$needed_bikes[station_eval]<- bikes_needed$needed_bikes[station_eval] + 1
      
    } 
    
  }
  
  # calculating each station's demand
  demand_per_station <- arrivals %>%
    group_by(origin) %>%
    summarize(demand = n())
  bikes_needed <- left_join(bikes_needed, demand_per_station, by = c("station" = "origin")) %>%
    mutate(demand = ifelse(is.na(demand), 0, demand))
  
  #Creating table
  evaluation <- tibble(demand = nrow(arrivals), 
                        customers_served = customers_served,
                       customers_unserved = demand - customers_served,
                        customers_unserved_prop = ifelse(demand == 0, 0, customers_unserved / demand))
  
  
  return(list(evaluation = evaluation, bikes_needed = bikes_needed, final_inventory = bikes_left))
  
  
}

# checks
alloc <- c(A = 1, B = 0)
arrival <- data.frame(origin = c("A", "A", "B"), destination = c("B", "B", "B"),
                  arrival_time = as.POSIXct("2022-02-23 08:00:00", tz = "UTC") + c(0, 60, 120))
# the above scenario would give request 1 fufilled, request 2 unable, request 3 fufilled
# (but they both stay at b in that case)
list <- evaluate_demand(alloc, arrival)
testthat::expect_equal(list$evaluation$customers_served, 2)
testthat::expect_equal(list$evaluation$customers_unserved, 1)
testthat::expect_equal(sum(list$final_inventory), sum(alloc))
testthat::expect_true(all(list$final_inventory >= 0))
