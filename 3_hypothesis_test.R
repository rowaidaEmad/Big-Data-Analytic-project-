# ==============================================================
# 3_hypothesis_test.R  -  Hypothesis testing
# Input : results/bike_cleaned.csv
# Output: results/3_hypothesis_tests.txt, results/3_hypothesis_summary.csv,
#         charts/8_ to 15_ hypothesis charts (.png)
# We test whole DAYS (not hours), because hours of the same day
# are not independent of each other.
# ==============================================================

library(ggplot2)

data <- read.csv("results/bike_cleaned.csv")

# ---- Build one row per day ----------------------------------
daily <- aggregate(cnt ~ dteday + season_label, data = data, FUN = mean)
names(daily)[3] <- "avg_per_hour"

# Weather of the day = the most common weather in its hours
most_common <- function(x) as.integer(names(which.max(table(x))))
day_weather <- aggregate(weathersit ~ dteday, data = data, FUN = most_common)
daily <- merge(daily, day_weather, by = "dteday")

# Temperature of the day = average temperature of its hours (in degrees C)
day_temp <- aggregate(temp ~ dteday, data = data, FUN = mean)
day_temp$temp <- day_temp$temp * 41
daily <- merge(daily, day_temp, by = "dteday")

nrow(daily)   # -> 731 days


# ---- H1: Does rain reduce rentals? (t-test) -----------------
# H0: clear days and rainy days have the same average rentals
# H1: they are different
clear <- daily$avg_per_hour[daily$weathersit == 1]
rainy <- daily$avg_per_hour[daily$weathersit == 3]

length(clear)   # -> 547 clear days
length(rainy)   # -> 34 rainy days
mean(clear)
mean(rainy)
t1 <- t.test(clear, rainy)    # Welch t-test (does not assume equal variances)
t1

if (t1$p.value < 0.05) {
  cat("H1: p < 0.05 -> reject H0. Weather changes rentals.\n")
} else {
  cat("H1: p >= 0.05 -> cannot reject H0.\n")
}

# Check: the Wilcoxon test does not assume normal data.
# If it gives the same decision, the result does not depend on that assumption.
w1 <- wilcox.test(clear, rainy)
w1

# Chart: daily rentals by weather (what H1 compares)
daily$weather_label <- factor(c("Clear", "Mist", "Light Rain/Snow")[daily$weathersit],
                              levels = c("Clear", "Mist", "Light Rain/Snow"))
dir.create("charts", showWarnings = FALSE)
p8 <- ggplot(daily, aes(x = weather_label, y = avg_per_hour, fill = weather_label)) +
  geom_boxplot(show.legend = FALSE) +
  labs(title = "Daily rentals by weather of the day",
       x = "Weather of the day", y = "Average bikes per hour (one point = one day)")
print(p8)
ggsave("charts/8_hypothesis_weather.png", p8, width = 7, height = 4.5)

# Chart: density plot of clear vs rainy days (like densityplot() in Lab 8).
# If the two curves are far apart, the groups are different.
h1_data <- daily[daily$weathersit %in% c(1, 3), ]
h1_data$weather_label <- droplevels(h1_data$weather_label)
p9 <- ggplot(h1_data, aes(x = avg_per_hour, fill = weather_label)) +
  geom_density(alpha = 0.5) +
  geom_vline(xintercept = c(mean(clear), mean(rainy)),
             colour = c("#F8766D", "#00BFC4"), linetype = "dashed", linewidth = 1) +
  labs(title = "H1: Clear days vs Light Rain/Snow days",
       subtitle = paste0("Dashed lines = group means. t-test p = ", signif(t1$p.value, 3)),
       x = "Average bikes per hour (one day)", y = "Density", fill = "Weather")
print(p9)
ggsave("charts/9_hypothesis_weather_density.png", p9, width = 7, height = 4.5)

# Chart: mean of each group with its 95% confidence interval.
# If the two intervals do not overlap, the difference is clear.
h1_means <- data.frame(
  weather = c("Clear", "Light Rain/Snow"),
  mean    = c(mean(clear), mean(rainy)),
  lower   = c(t.test(clear)$conf.int[1], t.test(rainy)$conf.int[1]),
  upper   = c(t.test(clear)$conf.int[2], t.test(rainy)$conf.int[2])
)
p10 <- ggplot(h1_means, aes(x = weather, y = mean, colour = weather)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, linewidth = 1) +
  labs(title = "H1: Mean rentals with 95% confidence interval",
       x = "Weather of the day", y = "Average bikes per hour") +
  theme(legend.position = "none")
print(p10)
ggsave("charts/10_hypothesis_weather_means.png", p10, width = 7, height = 4.5)


# ---- H2: Do the seasons differ? (ANOVA) ---------------------
# H0: all 4 seasons have the same average rentals
# H1: at least one season is different
daily$season_label <- factor(daily$season_label, levels = c("Winter", "Spring", "Summer", "Fall"))

aggregate(avg_per_hour ~ season_label, data = daily, FUN = mean)
t2 <- oneway.test(avg_per_hour ~ season_label, data = daily)   # Welch ANOVA
t2

if (t2$p.value < 0.05) {
  cat("H2: p < 0.05 -> reject H0. At least one season is different.\n")
} else {
  cat("H2: p >= 0.05 -> cannot reject H0.\n")
}

# Classic ANOVA with aov() (as in Lab 8): gives the F-value and p-value
model <- aov(avg_per_hour ~ season_label, data = daily)
summary(model)

# Post-hoc: ANOVA says "at least one season is different" but not WHICH.
# Tukey's test (Lab 8) compares every pair of seasons.
posthoc <- TukeyHSD(model)
posthoc
# Spring vs Fall is the only pair with p > 0.05: they are not different.

# Chart: boxplot of daily rentals for each season (like the boxplot in Lab 8)
p11 <- ggplot(daily, aes(x = season_label, y = avg_per_hour, fill = season_label)) +
  geom_boxplot(show.legend = FALSE) +
  stat_summary(fun = mean, geom = "point", shape = 4, size = 4, show.legend = FALSE) +
  labs(title = "H2: Daily rentals by season",
       subtitle = "Line = median, X = mean",
       x = "Season", y = "Average bikes per hour (one point = one day)")
print(p11)
ggsave("charts/11_hypothesis_season_boxplot.png", p11, width = 7, height = 4.5)

# Chart: density of all seasons on one plot (like densityplot(..., group=) in Lab 8)
p12 <- ggplot(daily, aes(x = avg_per_hour, fill = season_label)) +
  geom_density(alpha = 0.4) +
  labs(title = "H2: Density of daily rentals, all seasons together",
       x = "Average bikes per hour (one day)", y = "Density", fill = "Season")
print(p12)
ggsave("charts/12_hypothesis_season_density.png", p12, width = 7, height = 4.5)

# Chart: one small density plot per season (like densityplot(~ x | group) in Lab 8)
p13 <- ggplot(daily, aes(x = avg_per_hour, fill = season_label)) +
  geom_density(alpha = 0.6, show.legend = FALSE) +
  facet_wrap(~ season_label) +
  labs(title = "H2: Density of daily rentals, one panel per season",
       x = "Average bikes per hour (one day)", y = "Density")
print(p13)
ggsave("charts/13_hypothesis_season_density_panels.png", p13, width = 7, height = 4.5)

# Chart: Tukey results. Each line is the 95% interval of the difference
# between two seasons. If a line crosses 0, those two seasons are NOT different.
tukey_df <- as.data.frame(posthoc$season_label)
tukey_df$pair <- rownames(tukey_df)
tukey_df$different <- ifelse(tukey_df$`p adj` < 0.05, "Different (p < 0.05)", "Not different (p >= 0.05)")
p14 <- ggplot(tukey_df, aes(x = diff, y = reorder(pair, diff), colour = different)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = lwr, xmax = upr), width = 0.2, linewidth = 1, orientation = "y") +
  geom_point(size = 3) +
  scale_colour_manual(values = c("Different (p < 0.05)" = "red",
                                 "Not different (p >= 0.05)" = "grey50")) +
  labs(title = "H2: Tukey test, difference between each pair of seasons",
       x = "Difference in average bikes per hour (with 95% interval)", y = NULL, colour = NULL) +
  theme(legend.position = "bottom")
print(p14)
ggsave("charts/14_hypothesis_tukey.png", p14, width = 7, height = 4.5)

# Check without the normality assumption: Kruskal-Wallis
k2 <- kruskal.test(avg_per_hour ~ season_label, data = daily)
k2


# ---- H3: Is temperature related to rentals? (correlation test)
# H0: no linear relationship between temperature and rentals (r = 0)
# H1: there is a relationship (r != 0)
t3 <- cor.test(daily$temp, daily$avg_per_hour, method = "pearson")
t3

if (t3$p.value < 0.05) {
  cat("H3: p < 0.05 -> reject H0. Warmer days have more rentals.\n")
} else {
  cat("H3: p >= 0.05 -> cannot reject H0.\n")
}

# Chart: temperature vs rentals. Each point is one day.
# The line shows the trend: if it goes up, warmer days have more rentals.
p15 <- ggplot(daily, aes(x = temp, y = avg_per_hour)) +
  geom_point(alpha = 0.4, colour = "steelblue") +
  geom_smooth(method = "lm", formula = y ~ x, colour = "red") +
  labs(title = "H3: Temperature vs daily rentals",
       subtitle = paste0("r = ", round(t3$estimate, 2), ", p = ", signif(t3$p.value, 3)),
       x = "Average temperature of the day (degrees C)", y = "Average bikes per hour")
print(p15)
ggsave("charts/15_hypothesis_temp_scatter.png", p15, width = 7, height = 4.5)


# ---- Save the results (for the report) ----------------------
dir.create("results", showWarnings = FALSE)

# Full R output of all tests, as a text file
capture.output(t1, w1, t2, summary(model), posthoc, k2, t3, file = "results/3_hypothesis_tests.txt")

# Short summary table
summary_table <- data.frame(
  test      = c("H1: Clear vs Light Rain/Snow days", "H2: Four seasons",
                "H3: Temperature vs rentals"),
  method    = c("Welch t-test", "Welch ANOVA", "Pearson correlation test"),
  statistic = round(c(t1$statistic, t2$statistic, t3$statistic), 2),
  p_value   = signif(c(t1$p.value, t2$p.value, t3$p.value), 3),
  decision  = ifelse(c(t1$p.value, t2$p.value, t3$p.value) < 0.05,
                     "Reject H0", "Cannot reject H0")
)
summary_table
write.csv(summary_table, "results/3_hypothesis_summary.csv", row.names = FALSE)

