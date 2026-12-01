
#Still need to add tests but this seems to be working alright as a start!
#Bc of the tests already in estimate and simulate functions idk how many tests
#we need for those inputs, but ik probably




evaluate_demand <- function(allocation, data, window_start, window_end ) {
  
  #Arrival rates
  rates <- estimate_arrival_rates(data, window_start, window_end)
  
  #Simulating arrivals
  arrivals <- simulate_arrivals(rates, window_start, window_end)
  
  #Number of bikes remaining
  bikes_left <- allocation
  
  
  #Number of customers served
  customers_served <- 0
  #Determining where bikes are needed
  bikes_needed <- tibble( station = unique(arrivals$origin),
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
  
  
  
  #Creating table
  evaluation <- tibble( demand = nrow(arrivals), 
                        customers_served, 
                        customers_unserved_prop = (1- customers_served/demand))
  
  
  return(list(evaluation = evaluation, bikes_needed = bikes_needed))
  
  
}
