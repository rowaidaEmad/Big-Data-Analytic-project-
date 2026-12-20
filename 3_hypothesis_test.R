# ==============================================================
# 3_hypothesis_test.R - Hypothesis testing
# Input : results/bike_cleaned.csv
# Output: results/3_hypothesis_tests.txt, results/3_hypothesis_summary.csv,
#         charts/8 -> 11 (png) = Plot 1 -> Plot 4
# Only methods from the course: t-test, ANOVA, Tukey, density plots (Lab 8)
# We use the HOURLY data (one row = one hour), same as the rest of the team
# ==============================================================
library(ggplot2)
graphics.off()   # close any stuck plot window before we start
# show a plot without stopping the script if the RStudio plot pane fails
# (the PNG is always saved with ggsave, so you can open it from charts/)
show_plot <- function(p) tryCatch(print(p), error = function(e) message("Plot pane error -> open the PNG in charts/"))
# same style for all charts: bigger text + space around titles
theme_set(theme_minimal(base_size = 13) +
            theme(plot.margin      = margin(15, 20, 15, 15),
                  plot.title       = element_text(face = "bold", size = 16, colour = "#1F2A44", margin = margin(b = 10)),
                  axis.title.x     = element_text(margin = margin(t = 10)),
                  axis.title.y     = element_text(margin = margin(r = 10)),
                  panel.grid.minor = element_blank(),
                  strip.text       = element_text(face = "bold", size = 12),
                  legend.position  = "top",
                  plot.background  = element_rect(fill = "white", colour = NA)))
# one colour for each group, used in every chart
weather_colours <- c("Clear" = "#C62828", "Mist" = "#F5F0E6", "Light Rain/Snow" = "#1A237E")
season_colours  <- c("Winter" = "#1E88E5", "Spring" = "#43A047", "Summer" = "#FFB300", "Fall" = "#EC407A")
dir.create("charts", showWarnings = FALSE)
data <- read.csv("results/bike_cleaned.csv")
nrow(data)   # -> 17379 hours

# ---- H1: Does rain reduce rentals? (t-test) -------------------
# H0: clear and rainy hours have the same average rentals
# H1: they are different
clear <- data$cnt[data$weathersit == 1]
rainy <- data$cnt[data$weathersit == 3]
length(clear); length(rainy)   # 11413 clear hours, 1419 rainy hours
mean(clear); mean(rainy)
t1 <- t.test(clear, rainy)     # Welch t-test (variances can be different)
t1
if (t1$p.value < 0.05) cat("H1: p < 0.05 -> reject H0. Weather changes rentals.\n") else cat("H1: cannot reject H0.\n")

# ======== PLOT 1 (H1) - Boxplot ========
# shows: rainy hours have fewer rentals than clear hours
# (Heavy Rain/Snow is left out: it has only 3 hours)
h1_data <- data[data$weathersit %in% 1:3, ]
h1_data$weather_label <- factor(h1_data$weather_label, levels = c("Clear", "Mist", "Light Rain/Snow"))
p8 <- ggplot(h1_data, aes(x = weather_label, y = cnt, fill = weather_label)) +
  geom_boxplot(show.legend = FALSE, alpha = 0.85, outlier.alpha = 0.2) +
  scale_fill_manual(values = weather_colours) +
  labs(title = "Hourly rentals by weather", x = "Weather", y = "Bikes rented per hour")
show_plot(p8)
ggsave("charts/8_hypothesis_weather.png", p8, width = 7, height = 4.5)

# ======== PLOT 2 (H1) - Density plot, clear vs rain, normal vs log ========
# shows: rainy hours are shifted to the left (fewer bikes) than clear hours
h1_dens <- h1_data[h1_data$weathersit != 2, ]
dens1 <- rbind(data.frame(weather = h1_dens$weather_label, value = h1_dens$cnt,        scale = "1. Normal scale"),
               data.frame(weather = h1_dens$weather_label, value = log10(h1_dens$cnt), scale = "2. Log scale (log10)"))
dens1$weather <- droplevels(dens1$weather)
h1_colours <- c("Clear" = "#8BC34A", "Light Rain/Snow" = "#1E88E5")   # own colours for this plot
p9 <- ggplot(dens1, aes(x = value, colour = weather, fill = weather)) +
  geom_density(alpha = 0.3, linewidth = 1.2) +
  facet_wrap(~ scale, scales = "free") +
  scale_colour_manual(values = h1_colours) + scale_fill_manual(values = h1_colours) +
  labs(title = "Hourly rentals: clear vs light rain/snow",
       x = "Bikes rented per hour (left)  /  log10 of bikes per hour (right)",
       y = "How common (share of hours)", colour = "Weather", fill = "Weather")
show_plot(p9)
ggsave("charts/9_hypothesis_weather_density.png", p9, width = 10, height = 4.5)

# ---- H2: Are the seasons different? (ANOVA) -------------------
# H0: all 4 seasons have the same average
# H1: at least one season is different
data$season_label <- factor(data$season_label, levels = c("Winter", "Spring", "Summer", "Fall"))
aggregate(cnt ~ season_label, data = data, FUN = mean)
# ANOVA with aov() (Lab 8): gives F and p
model <- aov(cnt ~ season_label, data = data)
summary(model)
f_value <- summary(model)[[1]]$`F value`[1]
p_value <- summary(model)[[1]]$`Pr(>F)`[1]
if (p_value < 0.05) cat("H2: p < 0.05 -> reject H0. A season is different.\n") else cat("H2: cannot reject H0.\n")
# Tukey (Lab 8): ANOVA says "different" but not where. Tukey checks every pair
posthoc <- TukeyHSD(model)
posthoc

# ======== PLOT 3 (H2) - Density plot, normal vs log scale (like Lab 8) ========
# shows: winter has fewer rentals, the other 3 seasons are close
# left = normal scale, right = log scale (log spreads the small values, so the gap is clearer)
dens <- rbind(data.frame(season = data$season_label, value = data$cnt,        scale = "1. Normal scale"),
              data.frame(season = data$season_label, value = log10(data$cnt), scale = "2. Log scale (log10)"))
p10 <- ggplot(dens, aes(x = value, colour = season, fill = season)) +
  geom_density(alpha = 0.08, linewidth = 1.4) +
  facet_wrap(~ scale, scales = "free") +
  scale_colour_manual(values = season_colours) + scale_fill_manual(values = season_colours) +
  labs(title = "Hourly rentals in each season: normal vs log scale",
       x = "Bikes rented per hour (left)  /  log10 of bikes per hour (right)",
       y = "How common (share of hours)", colour = "Season", fill = "Season")
show_plot(p10)
ggsave("charts/10_hypothesis_season_density.png", p10, width = 10, height = 4.5)

# ======== PLOT 4 (H2) - Tukey plot ========
# shows: which seasons differ from each other
# each line = 95% range of the difference. Crosses 0 -> not different
tukey <- as.data.frame(posthoc$season_label)
tukey$pair <- rownames(tukey)
tukey$result <- ifelse(tukey$`p adj` < 0.05, "Different (p < 0.05)", "Not different (p >= 0.05)")
p11 <- ggplot(tukey, aes(x = diff, y = reorder(pair, diff), colour = result)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(xmin = lwr, xmax = upr), width = 0.25, linewidth = 1.3, orientation = "y") +
  geom_point(size = 4) +
  scale_colour_manual(values = c("Different (p < 0.05)" = "#1E88E5", "Not different (p >= 0.05)" = "#43A047")) +
  labs(title = "Tukey test: difference between seasons", x = "Difference in bikes per hour",
       y = NULL, colour = NULL)
show_plot(p11)
ggsave("charts/11_hypothesis_tukey.png", p11, width = 7, height = 4.5)

# ---- Save results (for the report) ----------------------------
dir.create("results", showWarnings = FALSE)
# full output of all tests in a text file
capture.output(t1, summary(model), posthoc, file = "results/3_hypothesis_tests.txt")
# short summary table
summary_table <- data.frame(
  test      = c("H1: Clear vs Light Rain/Snow hours", "H2: Four seasons"),
  method    = c("Welch t-test", "ANOVA (aov) + Tukey"),
  statistic = round(unname(c(t1$statistic, f_value)), 2),
  p_value   = signif(c(t1$p.value, p_value), 3),
  decision  = ifelse(c(t1$p.value, p_value) < 0.05, "Reject H0", "Cannot reject H0"))
summary_table
write.csv(summary_table, "results/3_hypothesis_summary.csv", row.names = FALSE)
