# Clear the workspace
rm(list=ls())

# initial population data for 1955
pop55 <- c(12988, 152082)  # California, Rest of USA
births <- c(1708, 19499)   # Births in 1955
deaths <- c(614, 7417)     # Deaths in 1955
netmig <- c(1124, -1124)   # Net migration in 1955
pop60 <- c(15206, 163040)  # Population in 1960

# calculate birth, death, and migration rates
brate <- births / pop55    # Birth rates
drate <- deaths / pop55    # Death rates
migrate <- netmig / pop55  # Migration rates

# display rates
brate
drate
migrate

# constructing a table of rates
tab <- matrix(c(brate, drate, migrate), nrow=2)
tab

# Creating diagonal matrices for the rates
B <- diag(tab[,1])  # Birth rate matrix
D <- diag(tab[,2])  # Death rate matrix
M <- diag(tab[,3])  # Migration rate matrix
I <- diag(2)        # Identity matrix

# growth model G

# define initial population vector for 1960
pop <- pop60

# time range: 1960 to 2020
years <- seq(1960, 2020, by=5)  #CHOOSE EVERY 5 YEAR/RATE 
population <- matrix(NA, nrow=length(years), ncol=2)
population[1, ] <- pop  # Starting population

# projecting population using the growth model
for (i in 2:length(years)) {
  pop <- (I + B - D + M) %*% pop  # Growth equation
  population[i, ] <- pop
}

# combine results into a data frame for better readability
results <- data.frame(
  Year = years,
  California = population[, 1], #1.17 growth rate (california)
  Rest_of_USA = population[, 2] #1.07 growth rate (rest of USA)
)

# display the results
print(results)

# plot the population growth for G model
plot(years, population[,1], type="o", col="blue", ylim=range(population),
     xlab="Year", ylab="Population (in thousands)", main="Population Growth for G Model (1960-2020)")
lines(years, population[,2], type="o", col="red")
legend("topleft", legend=c("California", "Rest of USA"), col=c("blue", "red"), lty=1, pch=1)

