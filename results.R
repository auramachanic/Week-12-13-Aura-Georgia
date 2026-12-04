
#include something about git ignore here?
bikes_raw <- read.csv("Data/sample_bike.csv")

# clean data
bikes <- bikes_raw |>
  select(-X) |> # drop saved row index
  mutate(start_station = as.character(start_station),
         end_station   = as.character(end_station),
         start_time    = ymd_hms(start_time, tz = "UTC"),
         end_time      = ymd_hms(end_time, tz = "UTC"))





rates <- estimate_arrival_rates(bikes, window_start = "2022-02-15 00:00:00",
                                window_end = "2022-02-16 00:00:00")

#forming stations
stations <-unique(c(rates$origin, rates$destination))

#Number of stations
n <- length(stations)

#Randomly generating weights
weights <- sample(1:100, size = n, replace = TRUE)

fleetsize <- 500

#Making bike allocation
allocation <- make_placement(fleetsize, stations, weights)

#Simulating arrivals for the given time window
arrivals <- simulate_arrivals(rates, "2022-02-15","2022-02-16")

#Evaluation demand
evaluation<- evaluate_demand(allocation, arrivals)

#Evaluation table formated nicely
evaluation$evaluation %>%
  gt()

#Creating inventory as a dataframe
inventory <- data.frame(
  stations = names(evaluation$final_inventory),
  final_inventory = as.integer(evaluation$final_inventory),
  row.names = NULL
)


#Plotting inventory
ggplot(inventory, aes(x = reorder(stations, final_inventory), y = final_inventory)) 
+geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Final Bike Inventory by Station",x = "Station", y = "Bikes") +
  theme_minimal()