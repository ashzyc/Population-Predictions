# clear workspace
rm(list = ls())

# initial population for 1955
pop55 <- c(12988, 152082)  # California, Rest of U.S.

# migration data (from table provided)
to_california <- c(12174, 1938)  # Immigration to California from California, Rest of U.S.
to_rest_us <- c(814, 150144)     # Immigration to Rest of U.S. from California, Rest of U.S.

# total population in 1955
total_pop <- pop55

# construct the transition matrix
T <- matrix(
  c(
    to_california[1] / total_pop[1],(to_california[2] / total_pop[2]), # To California
    (to_rest_us[1] / total_pop[1]), to_rest_us[2] / total_pop[2]        # To Rest of U.S.
  ),
  nrow = 2,
  byrow = TRUE
)
T

# initial population vector for 1955
pop <- pop55

# time range: 1955 to 2020
years <- seq(1955, 2020, by = 1)
population <- matrix(0, nrow = length(years), ncol = 2)
population[1, ] <- pop  # Starting population

# simulate the model
for (i in 2:length(years)) {
  pop <- T %*% pop
  population[i, ] <- pop
}

# combine results into a data frame
results <- data.frame(
  Year = years,
  California = population[, 1],
  Rest_of_US = population[, 2]
)

# display the results
print(results)

# plot the population growth for T model
plot(years, population[, 1], type = "o", col = "blue", ylim = range(population),
     xlab = "Year", ylab = "Population (in thousands)", main = "Population Growth for T Model (1955-2020)")
lines(years, population[, 2], type = "o", col = "red")
legend("topright", legend = c("California", "Rest of U.S."), col = c("blue", "red"), lty = 1, pch = 1)

