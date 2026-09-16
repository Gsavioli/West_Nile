# Define the functions translated from Rcpp to R

# 1. mosq_birth_adult function
mosq_birth_adult <- function(Temp) {
  result <- 1 / (1 + 100 * exp(-0.073 * Temp))
  return(result)
}

# 2. mosq_birth_egg function
mosq_birth_egg <- function(Temp, precip_prev = 1) {
  result <- (0.45 + 0.1 * precip_prev) / (1 + 30 * exp(-0.26 * Temp))
  return(result)
}

# 3. mosq_birth_larvae function
mosq_birth_larvae <- function(Temp) {
  result <- 1 / (1 + 14 * exp(-0.07 * Temp))
  return(result)
}

# 4. mosq_diapause function
mosq_diapause <- function(Temp, day_length = 12) {
  result <- 1 / (1 + 0.000000088 * exp(0.23 * Temp + 0.87 * day_length))
  return(result)
}

# 5. mosq_mort_adult function
mosq_mort_adult <- function(Temp) {
  result <- pmin(1.0, 0.064 - 0.0051 * Temp + 0.00026 * Temp^2)
  return(result)
}

# 6. mosq_mort_egg function
mosq_mort_egg <- function(Temp) {
  result <- pmin(1.0, 2 - 0.2 * Temp + 0.005 * Temp^2)
  return(result)
}

# 7. mosq_mort_larvae function
mosq_mort_larvae <- function(Temp) {
  result <- numeric(length(Temp))
  cond <- (Temp > 8.7) & (Temp < 36.4)
  mort <- (31 - 3.7 * Temp[cond]) / ((Temp[cond] - 8.7) * (Temp[cond] - 36.4))
  mort <- pmin(mort, 1.0)
  result[cond] <- mort
  result[!cond] <- 1.0
  return(result)
}

# Create a temperature vector from -20 to 40 degrees Celsius
Temp <- seq(0, 30, length.out = 1000)

# Plot the functions against the temperature range

# 1. mosq_birth_adult
plot(Temp, mosq_birth_adult(Temp), type='l', col='blue', xlab='Temperature (°C)', ylab='mosq_birth_adult', main='Mosquito Birth Rate (Adult) vs Temperature')

# 2. mosq_birth_egg
precip_values <- c(2, 1, 0)
colors <- c('red', 'green', 'blue')
plot(Temp, mosq_birth_egg(Temp, precip_prev=precip_values[1]), type='l', col=colors[1], xlab='Temperature (°C)', ylab='mosq_birth_egg', main='Mosquito Birth Rate (Egg) vs Temperature')
for (i in 2:length(precip_values)) {
  lines(Temp, mosq_birth_egg(Temp, precip_prev=precip_values[i]), col=colors[i])
}
legend('topleft', legend=paste('Precipitation Prev =', precip_values), col=colors, lty=1)

# 3. mosq_birth_larvae
plot(Temp, mosq_birth_larvae(Temp), type='l', col='purple', xlab='Temperature (°C)', ylab='mosq_birth_larvae', main='Mosquito Birth Rate (Larvae) vs Temperature')

# 4. mosq_diapause
day_length_values <- c(16,12,8)
colors <- c('blue', 'red', 'green')
plot(Temp, mosq_diapause(Temp, day_length=day_length_values[1]), type='l', col=colors[1], xlab='Temperature (°C)', ylab='mosq_diapause', main='Mosquito Diapause vs Temperature',ylim=c(0,1))
for (i in 2:length(day_length_values)) {
  lines(Temp, mosq_diapause(Temp, day_length=day_length_values[i]), col=colors[i])
}
legend('topright', legend=paste('Day Length =', day_length_values), col=colors, lty=1)

# 5. mosq_mort_adult
plot(Temp, mosq_mort_adult(Temp), type='l', col='cyan', xlab='Temperature (°C)', ylab='mosq_mort_adult', main='Mosquito Mortality (Adult) vs Temperature')

# 6. mosq_mort_egg
plot(Temp, mosq_mort_egg(Temp), type='l', col='darkgreen', xlab='Temperature (°C)', ylab='mosq_mort_egg', main='Mosquito Mortality (Egg) vs Temperature')

# 7. mosq_mort_larvae
plot(Temp, mosq_mort_larvae(Temp), type='l', col='magenta', xlab='Temperature (°C)', ylab='mosq_mort_larvae', main='Mosquito Mortality (Larvae) vs Temperature')


# Assuming the functions are already defined and Temp vector is created
# Temp <- seq(-20, 40, length.out = 1000)

# Set up a 4x2 plotting area
par(mfrow = c(4, 2))

# 1. mosq_birth_adult
plot(Temp, mosq_birth_adult(Temp), type='l', col='blue',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Birth Rate (Adult)')

# 2. mosq_birth_egg
plot(Temp, mosq_birth_egg(Temp, precip_prev=1), type='l', col='red',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Birth Rate (Egg)')

# 3. mosq_birth_larvae
plot(Temp, mosq_birth_larvae(Temp), type='l', col='green',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Birth Rate (Larvae)')

# 4. mosq_diapause
plot(Temp, mosq_diapause(Temp, day_length=12), type='l', col='purple',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Diapause')

# 5. mosq_mort_adult
plot(Temp, mosq_mort_adult(Temp), type='l', col='cyan',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Mortality (Adult)')

# 6. mosq_mort_egg
plot(Temp, mosq_mort_egg(Temp), type='l', col='orange',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Mortality (Egg)')

# 7. mosq_mort_larvae
plot(Temp, mosq_mort_larvae(Temp), type='l', col='magenta',
     xlab='Temperature (°C)', ylab='Value',
     main='Mosquito Mortality (Larvae)')


# If there's an empty plot, you can turn it off
par(mfrow = c(1, 1))

precip=seq(0,100)
carrying_capacity=5.75+36*precip
plot(carrying_capacity)
