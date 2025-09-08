# clear workspace
rm(list = ls())

# initial population for 2023 (in thousands)
pop23 <- c(15600, 24497)  # Ontario, rest of Canada
births <- c(140, 380 - 140)   # births in Ontario, rest of Canada
deaths <- c(120, 300 - 120)   # deaths in Ontario, rest of Canada
net_migration <- c(227.235 - 112.660 + 70.731, 607.782 - (227.235 - 112.660 + 70.731))

# ^ net migration involves realistic parameters (including immigration & emmigration from outside of canada)

# migration transition matrix for interprovincial movement

# total population in 2023
total_pop <- pop23

# migration data (from statistics canada)
to_ontario <- c(15600, 70.731)  # immigration to Ontario from Ontario, Rest of Canada
to_rest_canada <- c(112.660, 24497)  # immigration to Rest of Canada from Ontario, Rest of Canada

# transition matrix for interprovincial migration
T <- matrix(
  c(
    to_ontario[1] / total_pop[1], to_ontario[2] / total_pop[2],
    to_rest_canada[1] / total_pop[1], to_rest_canada[2] / total_pop[2]
  ),
  nrow = 2,
  byrow = TRUE
)

# calculate birth, death, and net migration rates
brate <- births / pop23    # Birth rates
drate <- deaths / pop23    # Death rates
migrate <- net_migration / pop23  # Net migration rates

# growth model matrices
B <- diag(brate)  # Birth rate matrix
D <- diag(drate)  # Death rate matrix
M <- diag(migrate)  # Migration rate matrix
I <- diag(2)       # Identity matrix

# time range: 2023 to 2083 (yearly, for the next 60 years)
years <- seq(2023, 2083, by = 1)
population <- matrix(0, nrow = length(years), ncol = 2)
population[1, ] <- pop23  # starting population

# simulate the combined G and T model
for (i in 2:length(years)) {
  # Apply the growth equation with transition matrix
  pop <- (I + B - D + M) %*% T %*% population[i - 1, ]
  population[i, ] <- pop
}

# combine results into a data frame
results <- data.frame(
  Year = years,
  Ontario = population[, 1],
  Rest_of_Canada = population[, 2]
)

# display the results
print(results)

# plot the population growth
plot(years, population[, 1], type = "o", col = "blue", ylim = range(population),
     xlab = "Year", ylab = "Population (in thousands)", main = "Population Growth for Ontario & Rest of Canada (2023-2083)")
lines(years, population[, 2], type = "o", col = "red")
legend("topright", legend = c("Ontario", "Rest of Canada"), col = c("blue", "red"), lty = 1, pch = 1)

