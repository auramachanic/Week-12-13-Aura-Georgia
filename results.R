
# setting up example values
config <- list(fleet_size = 500, n_days = 150)

# Although we are sourcing this CSV for the purpose of this analysis, we have
# ensured no memory by ignoring local data downloads in our .gitignore.
bikes_raw <- read.csv("Data/sample_bike.csv")

# clean data
bikes <- bikes_raw |>
  select(-X) |> # drop saved row index
  mutate(start_station = as.character(start_station),
         end_station = as.character(end_station),
         start_time = ymd_hms(start_time, tz = "UTC"),
         end_time = ymd_hms(end_time, tz = "UTC"))

rates <- estimate_arrival_rates(bikes, window_start = "2022-02-15 00:00:00",
                                window_end = "2022-02-16 00:00:00")

#forming stations
stations <-unique(rates$origin)

# calculating weight per station by demand
station_totals <- tapply(rates$rate, rates$origin, sum)
weights <- as.numeric(station_totals[stations])
weights[is.na(weights)] <- 0

# Making two placements: one with even weights and one w/ weighted demand
even_placement <- make_placement(config$fleet_size, stations)
demand_placement <- make_placement(config$fleet_size, stations, weights = weights)

#Simulating arrivals for the given time window
arrivals <- simulate_arrivals(rates, "2022-02-15","2022-02-16")

#Evaluation demands
evaluation_even <- evaluate_demand(even_placement, arrivals)
evaluation_demand <- evaluate_demand(demand_placement, arrivals)

#Evaluation table formated nicely
evaluation_demand$evaluation %>%
  gt()

#Creating inventory as a dataframe
inventory <- data.frame(
  stations = names(evaluation_demand$final_inventory),
  final_inventory = as.integer(evaluation_demand$final_inventory),
  row.names = NULL
)


#Plotting inventory
ggplot(inventory, aes(x = reorder(stations, final_inventory), y = final_inventory)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Final Bike Inventory by Station",x = "Station", y = "Bikes") +
  theme_minimal()

# comparing the even and weighted demand scenarios
res <- data.frame(day = 1:config$n_days, demand = NA, served_even = NA, served_demand = NA)
for (d in 1:config$n_days) {
  requests <- simulate_arrivals(rates, "2022-02-15", "2022-02-16")
  res$demand[d] <- nrow(requests)
  res$served_even[d] <- evaluate_demand(even_placement, requests)$evaluation$customers_served
  res$served_demand[d] <- evaluate_demand(demand_placement, requests)$evaluation$customers_served
}
res$diff <- res$served_demand - res$served_even

# summary/confidence interval of this and a table
tt <- t.test(res$diff)
summary_table <- data.frame(
  mean_demand = mean(res$demand),
  mean_served_even = mean(res$served_even),
  mean_served_demand = mean(res$served_demand),
  mean_diff = unname(tt$estimate),
  ci_low = tt$conf.int[1],
  ci_high = tt$conf.int[2],
  p_value = tt$p.value
)
summary_table %>% gt()
