# Bike Sharing | Exploratory Data Analysis
# Run from BikeProject.Rproj after 1_data_preparation.R.

#=========== Step 1: Load the cleaned data ===========
bike <- read.csv("results/bike_cleaned.csv")
print(dim(bike))
print(sum(is.na(bike)))

bike$season_label <- factor(bike$season_label,
                            levels = c("Winter", "Spring", "Summer", "Fall"))
bike$weather_label <- factor(bike$weather_label,
                             levels = c("Clear", "Mist", "Light Rain/Snow", "Heavy Rain/Snow"))

# Display each chart first, then copy it to a PNG for the report.
dir.create("charts", showWarnings = FALSE)
# Rscript has no Plots pane, so record its plots in memory for dev.copy().
if (!interactive()) {
  pdf(NULL, bg = "white", width = 1200/140, height = 780/140)
  dev.control(displaylist = "enable")
}

#=========== Step 2: Descriptive statistics ===========
print(summary(bike$cnt))
stats_cnt <- data.frame(hours = length(bike$cnt), minimum = min(bike$cnt),
                        Q1 = quantile(bike$cnt, 0.25), median = median(bike$cnt),
                        mean = mean(bike$cnt), Q3 = quantile(bike$cnt, 0.75),
                        maximum = max(bike$cnt), std_dev = sd(bike$cnt))
print(stats_cnt)
write.csv(stats_cnt, "results/2_summary.csv", row.names = FALSE)

#=========== F01: Histogram and density curve ===========
# The mean exceeds the median because some hours have very high demand.
hist(bike$cnt, breaks = 40, probability = TRUE, col = "lightblue", border = "white",
     xlab = "Rentals per hour", main = "Distribution of hourly rentals")
lines(density(bike$cnt, from = 0), col = "navy", lwd = 2)
dev.copy(png, "charts/1_distribution.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F02: Average rentals by hour and day type ===========
hourly <- aggregate(bike$cnt,
                    list(hr = bike$hr, day_type = bike$day_type),
                    mean)
names(hourly)[3] <- "cnt"
work <- subset(hourly, day_type == "Working Day")
free <- subset(hourly, day_type == "Non-Working Day")
print(work[which.max(work$cnt), ])
print(free[which.max(free$cnt), ])
write.csv(hourly, "results/2_avg_by_hour.csv", row.names = FALSE)

plot(work$hr, work$cnt, type = "b", col = "navy", lwd = 2,
     xlab = "Hour of day", ylab = "Average rentals per hour",
     ylim = c(0, max(hourly$cnt)), main = "Demand on working and non-working days")
lines(free$hr, free$cnt, type = "b", col = "darkorange3", lwd = 2, pch = 16)
legend("topleft", c("Working day", "Non-working day"), bty = "n",
       col = c("navy", "darkorange3"), lwd = 2, pch = c(1, 16))
dev.copy(png, "charts/2_hourly.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F03: Compare seasonal medians and spread ===========
boxplot(cnt ~ season_label, data = bike, col = "lightblue",
        xlab = "Season", ylab = "Rentals per hour", main = "Hourly rentals by season")
dev.copy(png, "charts/3_season.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F04: Average demand by weather ===========
# Include the number of hours because heavy rain/snow has very few observations.
weather <- aggregate(bike$cnt,
                     list(weather_label = bike$weather_label),
                     mean)
names(weather)[2] <- "cnt"
weather$hours <- as.vector(table(bike$weather_label))
print(weather)
write.csv(weather, "results/2_avg_by_weather.csv", row.names = FALSE)
barplot(weather$cnt, names.arg = paste0(weather$weather_label, "\nn = ", weather$hours),
        col = "lightblue", cex.names = 0.8, ylab = "Average rentals per hour",
        main = "Demand by weather (n = observed hours)")
dev.copy(png, "charts/4_weather.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F05: Temperature and rentals ===========
# The dataset stores temperature divided by 41.
plot(bike$temp * 41, bike$cnt, pch = 16, col = rgb(0, 0.3, 0.6, 0.12),
     xlab = "Temperature (degrees C)", ylab = "Rentals per hour",
     main = "Temperature and hourly rentals")
dev.copy(png, "charts/5_temperature.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F06: Total rentals by user type and year ===========
users <- aggregate(bike[, c("casual", "registered")],
                   list(year_label = bike$year_label),
                   sum)
print(users)
barplot(rbind(users$casual, users$registered) / 1000, names.arg = users$year_label,
        col = c("lightblue", "steelblue4"), legend.text = c("Casual", "Registered"),
        args.legend = list(x = "topleft", bty = "n"), ylab = "Rentals (thousands)",
        main = "Annual rentals by user type")
dev.copy(png, "charts/6_users.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F07: Check for possible outliers ===========
# Keep unusual hours because they can represent real demand peaks.
boxplot(bike$cnt, horizontal = TRUE, col = "lightblue", xlab = "Rentals per hour",
        main = "Unusually busy hours")
dev.copy(png, "charts/eda_07_outliers.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()
print(length(boxplot.stats(bike$cnt)$out))

#=========== F08: Compare the same months across years ===========
monthly <- aggregate(bike$cnt,
                     list(mnth = bike$mnth, year_label = bike$year_label),
                     mean)
names(monthly)[3] <- "cnt"
print(monthly)
write.csv(monthly, "results/2_avg_by_month.csv", row.names = FALSE)
barplot(rbind(monthly$cnt[monthly$year_label == 2011], monthly$cnt[monthly$year_label == 2012]),
        beside = TRUE, names.arg = month.abb, col = c("lightblue", "steelblue4"),
        legend.text = c("2011", "2012"), args.legend = list(x = "topleft", bty = "n"),
        ylab = "Average rentals per hour", main = "Monthly demand in 2011 and 2012")
dev.copy(png, "charts/eda_08_monthly.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F09: Hourly patterns for each user type ===========
by_user <- aggregate(bike[, c("casual", "registered")],
                     list(hr = bike$hr),
                     mean)
write.csv(by_user, "results/2_users_by_hour.csv", row.names = FALSE)
plot(by_user$hr, by_user$registered, type = "b", col = "navy", lwd = 2,
     ylim = c(0, max(by_user$registered, by_user$casual)), xlab = "Hour of day",
     ylab = "Average rentals per hour", main = "Hourly demand by user type")
lines(by_user$hr, by_user$casual, type = "b", col = "darkorange3", lwd = 2, pch = 16)
legend("topleft", c("Registered", "Casual"), col = c("navy", "darkorange3"),
       lwd = 2, pch = c(1, 16), bty = "n")
dev.copy(png, "charts/eda_09_user_hours.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F10: Humidity and rentals ===========
plot(bike$hum * 100, bike$cnt, pch = 16, col = rgb(0, 0.3, 0.6, 0.12),
     xlab = "Humidity (%)", ylab = "Rentals per hour", main = "Humidity and hourly rentals")
dev.copy(png, "charts/eda_10_humidity.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F11: Wind speed and rentals ===========
plot(bike$windspeed, bike$cnt, pch = 16, col = rgb(0, 0.3, 0.6, 0.12),
     xlab = "Normalized wind speed", ylab = "Rentals per hour",
     main = "Wind speed and hourly rentals")
dev.copy(png, "charts/eda_11_wind.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

#=========== F12: Correlation with hourly rentals ===========
correlation <- round(cor(bike[, c("temp", "atemp", "hum", "windspeed", "cnt")]), 2)
print(correlation)
write.csv(correlation, "results/2_correlation.csv")
barplot(correlation[1:4, "cnt"], names.arg = c("Temperature", "Feels like", "Humidity", "Wind speed"),
        col = "lightblue", ylim = c(-1, 1), ylab = "Pearson correlation",
        main = "Weather variables and hourly rentals")
abline(h = 0)
dev.copy(png, "charts/eda_12_correlation.png", width = 1200, height = 780, res = 140, bg = "white")
dev.off()

if (!interactive()) dev.off()
