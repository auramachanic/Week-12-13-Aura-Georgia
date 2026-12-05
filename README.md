README


This repository serves to assist in bike-share networks to decide on the
placement of bikes at each station within a given time period. From an initial
fleet size, bike trip data is used to estimate user demand through simulations 
of bike arrivals within a given time period. Allocations across stations are
able to be compared to determine how to serve the most amount of customers.



Original bike-share data should include observations for each trip taken, 
with information detailing origin, destination, start time, end time, and the 
customer type.


bike_functions.R contains the necessary functions to estimate arrival rates,
simulate arrivals, make bike placements, evaluate user demands, and furtherly
compare different placements of bikes. The functions, estimate_arrival_rates and
simulate_arrivals, are sourced from Audrey Su under her posted solutions. 

Results offers an example of utilizing these functions from Citibike data. 

Packages dplyr, ggplot2, gtsummary, lubridate, tidyr, and gt are used.

