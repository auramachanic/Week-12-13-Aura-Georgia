multi_simulation <- function(allocation, rates, window_start, window_end,n_sims) {
  
  simulated_evaluations <- replicate(n_sims, allocation_demand(allocation, rates, window_start, window_end), simplify = FALSE)
  
  #Binding evaluations from simulations
  binded_evaluations <- bind_rows(simulated_evaluations)
  
  summary<- binded_evaluations %>%
    group_by(station) %>%
    summarize( avg_rides_unserved = mean(needed_bikes),
               avg_rides_served = mean(demand-needed_bikes),
               standard_dev = sd(needed_bikes), 
               max_rides_unserved = max(needed_bikes),
               min_rides_unserved = min(needed_bikes))
  
  
  return(summary)
  
}
