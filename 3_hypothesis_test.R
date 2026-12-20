# ==============================================================
# 3_hypothesis_test.R  -  Hypothesis testing
# Input : results/bike_cleaned.csv
# We test whole DAYS (not hours), because hours of the same day
# are not independent of each other.
# ==============================================================

data <- read.csv("results/bike_cleaned.csv")

# ---- Build one row per day ----------------------------------
daily <- aggregate(cnt ~ dteday + season_label, data = data, FUN = mean)
names(daily)[3] <- "avg_per_hour"

# Weather of the day = the most common weather in its hours
most_common <- function(x) as.integer(names(which.max(table(x))))
day_weather <- aggregate(weathersit ~ dteday, data = data, FUN = most_common)
daily <- merge(daily, day_weather, by = "dteday")

nrow(daily)   # -> 731 days


# ---- H1: Does rain reduce rentals? (t-test) -----------------
# H0: clear days and rainy days have the same average rentals
# H1: they are different
clear <- daily$avg_per_hour[daily$weathersit == 1]
rainy <- daily$avg_per_hour[daily$weathersit == 3]

mean(clear)
mean(rainy)
t1 <- t.test(clear, rainy)    # Welch t-test (does not assume equal variances)
t1

if (t1$p.value < 0.05) {
  cat("H1: p < 0.05 -> reject H0. Weather changes rentals.\n")
} else {
  cat("H1: p >= 0.05 -> cannot reject H0.\n")
}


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


# ---- Save the results (for the report) ----------------------
dir.create("results", showWarnings = FALSE)

# Full R output of both tests, as a text file
capture.output(t1, t2, file = "results/3_hypothesis_tests.txt")

# Short summary table
summary_table <- data.frame(
  test      = c("H1: Clear vs Light Rain/Snow days", "H2: Four seasons"),
  method    = c("Welch t-test", "Welch ANOVA"),
  statistic = round(c(t1$statistic, t2$statistic), 2),
  p_value   = signif(c(t1$p.value, t2$p.value), 3),
  decision  = ifelse(c(t1$p.value, t2$p.value) < 0.05, "Reject H0", "Cannot reject H0")
)
summary_table
write.csv(summary_table, "results/3_hypothesis_summary.csv", row.names = FALSE)