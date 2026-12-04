#tests file


# checks for make_placement

p <- make_placement(10, c("A", "B", "C"))
#checks fleetsize = total allocation
testthat::expect_equal(sum(p), 10)
#checks station names to equal to equal names for allocations
testthat::expect_equal(names(p), c("A", "B", "C"))

p <- make_placement(5, c("A", "B"), weights = c(1, 0))
#checks allocated bikes to be positive
testthat::expect_true(all(p >= 0))
#checks that all weights are nonnegative
testthat::expect_error(make_placement(5, c("A", "B"), weights = c(-1, 2)))


# checks for evaluate_demand
alloc <- c(A = 1, B = 0)
arrival <- data.frame(origin = c("A", "A", "B"), destination = c("B", "B", "B"),
arrival_time = as.POSIXct("2022-02-23 08:00:00", tz = "UTC") + c(0, 60, 120))
# the above scenario would give request 1 fufilled, request 2 unable, 
#request 3 fufilled
# (but they both stay at b in that case)
list <- evaluate_demand(alloc, arrival)
testthat::expect_equal(list$evaluation$customers_served, 2)
testthat::expect_equal(list$evaluation$customers_unserved, 1)
testthat::expect_equal(sum(list$final_inventory), sum(alloc))
testthat::expect_true(all(list$final_inventory >= 0))


# tests for compare_placements
two_rates <- data.frame(origin = c(rep("A", 24), rep("B", 24)), 
destination = c(rep("B", 24), rep("A", 24)),
hour = rep(0:23, 2), rate = 1)
placement <- c(A = 2, B = 2)
comp <- compare_placements(placement, placement, two_rates, n_days = 5)


testthat::expect_equal(nrow(comp), 5)
testthat::expect_true(all(comp$placement_diff == 0))  
