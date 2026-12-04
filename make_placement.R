#' Forming bike placement per station based on fleetsize and weight
#'
#' @param fleet_size A positive integer quantity that describes the amount of bikes 
#' that are usable
#' @param stations A vector listing each distinct station within bikeshare
#' network.
#' 
#' @param weights A numeric vector containing positive weights per station to 
#' apply to fleet placement
#'
#' @return A named integer vector corresponding to each station.
#' 
#' @examples
#' make_placement(5, c("A", "B"), weights = c(1, 0))


make_placement <- function(fleet_size, stations, weights = NULL) {
  stations <- as.character(stations)
  # determining even vs demand-based situations
  if (is.null(weights)) {
    weights <- rep(1, length(stations))
  }
  if (length(weights) != length(stations)) {
    stop("must have one weight per station exactly")
  }
  if (any(weights < 0) | sum(weights) <= 0) {
    stop("weights cannot be negative")
  }
  
  if (!is.numeric(fleet_size)) {
    stop("fleet size must be numeric")
  }
  
  allocation <- round(fleet_size * weights / sum(weights))
  
  # in case of rounding error, adjust total to original fleet size
  # take a bike from the fullest station
  while(sum(allocation) > fleet_size) {
    i <- which.max(allocation)
    allocation[i] <- allocation[i] - 1
  }
  #give a bike to station w/ highest demand
  while(sum(allocation) < fleet_size) {
    i <- which.max(weights)
    allocation[i] <- allocation[i] + 1
  }
  
  allocation <- as.integer(allocation)
  
  #naming stations
  names(allocation) <- stations
  allocation
}

# checks

p <- make_placement(10, c("A", "B", "C"))
testthat::expect_equal(sum(p), 10)
testthat::expect_equal(names(p), c("A", "B", "C"))

p <- make_placement(5, c("A", "B"), weights = c(1, 0))
testthat::expect_true(all(p >= 0))
testthat::expect_error(make_placement(5, c("A", "B"), weights = c(-1, 2)))