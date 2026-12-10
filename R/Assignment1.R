# Use code template
set.seed(1234567890)
library(geosphere)

stations <- read.csv("stations.csv", fileEncoding = "latin1")
temps    <- read.csv("temps50k.csv")
st       <- merge(stations, temps, by = "station_number")

# Smoothing widths (chosen manually w no CV)
h_distance <- 100000   # meters  (100 km)
h_date     <- 15       # days    (day-of-year distance)
h_time     <- 3        # hours

# Point, date and times to predict
a    <- 58.4274        # latitude
b    <- 14.826         # longitude
date <- "2013-11-04"
times <- c("04:00:00", "06:00:00", "08:00:00", "10:00:00", "12:00:00",
           "14:00:00", "16:00:00", "18:00:00", "20:00:00", "22:00:00",
           "24:00:00")

temp      <- vector(length = length(times))   # sum of kernels
temp_prod <- vector(length = length(times))   # product of kernels

#---------------------------

# Helper function
# Gaussian kernel: k(u) = exp(-u^2), with u = distance / width
gaussian_kernel <- function(d, h) exp(-(d / h)^2)

# Hour as a number ("13:30:00" -> 13.5)
to_hour <- function(t) as.numeric(substr(t, 1, 2)) + as.numeric(substr(t, 4, 5)) / 60

# Day of year (1-366)
day_of_year <- function(d) as.numeric(format(d, "%j"))

# Preprocessing 
st$date  <- as.Date(st$date)
st$hour  <- to_hour(st$time)
pred_date <- as.Date(date)

# 1) Physical distance (distHaversine expects c(longitude, latitude)), in meters
dist_station <- distHaversine(cbind(st$longitude, st$latitude), c(b, a))

# 2) Day distance: circular day-of-year difference, so that the same season in
# other years counts as "close" (4 Nov 2005 is close to 4 Nov 2013)
d_day <- abs(day_of_year(st$date) - day_of_year(pred_date))
d_day <- pmin(d_day, 365 - d_day)

k_dist <- gaussian_kernel(dist_station, h_distance)
k_day  <- gaussian_kernel(d_day, h_date)

# Forecast for each hour
for (i in seq_along(times)) {
  pred_hour <- to_hour(times[i]) # 24:00:00 -> 24
  
  # Filter: keep only measurements made BEFORE the date and hour of interest
  valid <- st$date < pred_date | (st$date == pred_date & st$hour < pred_hour)
  
  # 3) Hour distance: circular, so 23:00 and 01:00 are 2 hours apart
  d_hour <- abs(st$hour[valid] - pred_hour)
  d_hour <- pmin(d_hour, 24 - d_hour)
  k_hour <- gaussian_kernel(d_hour, h_time)
  
  y <- st$air_temperature[valid]
  
  k_sum  <- k_dist[valid] + k_day[valid] + k_hour
  k_prod <- k_dist[valid] * k_day[valid] * k_hour
  
  # Nadaraya-Watson: weighted average of the observed temperatures
  temp[i]      <- sum(k_sum  * y) / sum(k_sum)
  temp_prod[i] <- sum(k_prod * y) / sum(k_prod)
}

# Plot: kernel value as a function of distance 
par(mfrow = c(1, 3))
d <- seq(0, 400000, length.out = 500)
plot(d / 1000, gaussian_kernel(d, h_distance), type = "l",
     xlab = "Distance (km)", ylab = "Kernel value",
     main = paste0("Physical distance, h = ", h_distance / 1000, " km"))
abline(v = h_distance / 1000, lty = 2, col = "grey")

d <- seq(0, 60, length.out = 500)
plot(d, gaussian_kernel(d, h_date), type = "l",
     xlab = "Distance (days)", ylab = "Kernel value",
     main = paste0("Day distance, h = ", h_date, " days"))
abline(v = h_date, lty = 2, col = "grey")

d <- seq(0, 12, length.out = 500)
plot(d, gaussian_kernel(d, h_time), type = "l",
     xlab = "Distance (hours)", ylab = "Kernel value",
     main = paste0("Hour distance, h = ", h_time, " h"))
abline(v = h_time, lty = 2, col = "grey")
par(mfrow = c(1, 1))

# Plot: forecasts 
hours <- seq(4, 24, by = 2)

plot(hours, temp, type = "o", xaxt = "n",
     xlab = "Hour", ylab = "Predicted temperature (°C)",
     main = paste("Sum of kernels -", date))
axis(1, at = hours)

plot(hours, temp_prod, type = "o", xaxt = "n",
     xlab = "Hour", ylab = "Predicted temperature (°C)",
     main = paste("Product of kernels -", date))
axis(1, at = hours)

# Both in one plot for comparison
yl <- range(c(temp, temp_prod))
plot(hours, temp, type = "o", col = "blue", ylim = yl, xaxt = "n",
     xlab = "Hour", ylab = "Predicted temperature (°C)",
     main = paste("Sum vs product of kernels -", date))
lines(hours, temp_prod, type = "o", col = "red")
axis(1, at = hours)
legend("topright", legend = c("Sum", "Product"),
       col = c("blue", "red"), lty = 1, pch = 1)

print(data.frame(time = times, sum = round(temp, 2), product = round(temp_prod, 2)))