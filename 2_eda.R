# ==============================================================
# 2_eda.R  -  Exploratory Data Analysis (charts)
# Input : results/bike_cleaned.csv  (made by 1_data_preparation.R)
# Output: charts in the Plots pane + PNG files in the charts folder
# ==============================================================

library(ggplot2)

data <- read.csv("results/bike_cleaned.csv")

# Put the labels in a sensible order (CSV files forget the order)
data$season_label <- factor(data$season_label, levels = c("Winter", "Spring", "Summer", "Fall"))
data$weather_label <- factor(data$weather_label,
                             levels = c("Clear", "Mist", "Light Rain/Snow", "Heavy Rain/Snow"))

dir.create("charts", showWarnings = FALSE)


# ---- Chart 1: How many bikes per hour? (histogram) ----------
p1 <- ggplot(data, aes(x = cnt)) +
  geom_histogram(bins = 40, fill = "steelblue") +
  labs(title = "Distribution of hourly rentals", x = "Bikes rented per hour", y = "Number of hours")
print(p1)
ggsave("charts/1_distribution.png", p1, width = 7, height = 4.5)


# ---- Chart 2: Demand by hour of day, working vs non-working -
hourly <- aggregate(cnt ~ hr + day_type, data = data, FUN = mean)
p2 <- ggplot(hourly, aes(x = hr, y = cnt, color = day_type)) +
  geom_line(linewidth = 1) +
  labs(title = "Average rentals by hour", x = "Hour of day", y = "Average bikes per hour", color = "")
print(p2)
ggsave("charts/2_hourly.png", p2, width = 7, height = 4.5)


# ---- Chart 3: Demand by season (boxplot) --------------------
p3 <- ggplot(data, aes(x = season_label, y = cnt, fill = season_label)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Rentals by season", x = "Season", y = "Bikes per hour")
print(p3)
ggsave("charts/3_season.png", p3, width = 7, height = 4.5)


# ---- Chart 4: Demand by weather (bar chart) -----------------
weather <- aggregate(cnt ~ weather_label, data = data, FUN = mean)
p4 <- ggplot(weather, aes(x = weather_label, y = cnt)) +
  geom_col(fill = "darkorange") +
  labs(title = "Average rentals by weather", x = "Weather", y = "Average bikes per hour")
print(p4)
ggsave("charts/4_weather.png", p4, width = 7, height = 4.5)


# ---- Chart 5: Temperature vs demand (scatter) ---------------
p5 <- ggplot(data, aes(x = temp * 41, y = cnt)) +      # *41 turns it back into degrees C
  geom_point(alpha = 0.1) +
  geom_smooth(color = "red") +
  labs(title = "Temperature vs rentals", x = "Temperature (C)", y = "Bikes per hour")
print(p5)
ggsave("charts/5_temperature.png", p5, width = 7, height = 4.5)


# ---- Chart 6: Registered vs casual users by year ------------
users <- aggregate(cbind(casual, registered) ~ year_label, data = data, FUN = sum)
users <- data.frame(year = rep(users$year_label, 2),
                    type = rep(c("Casual", "Registered"), each = nrow(users)),
                    total = c(users$casual, users$registered))
p6 <- ggplot(users, aes(x = factor(year), y = total, fill = type)) +
  geom_col() +
  labs(title = "Total rentals by user type", x = "Year", y = "Total rentals", fill = "")
print(p6)
ggsave("charts/6_users.png", p6, width = 7, height = 4.5)


# ---- Correlation between numeric columns --------------------
correlation <- round(cor(data[, c("temp", "atemp", "hum", "windspeed", "cnt")]), 2)
correlation
# temp and atemp are almost the same (r = 0.99), so the model uses only temp.

dir.create("results", showWarnings = FALSE)
write.csv(correlation, "results/2_correlation.csv")
write.csv(hourly,  "results/2_avg_by_hour.csv",    row.names = FALSE)
write.csv(weather, "results/2_avg_by_weather.csv", row.names = FALSE)