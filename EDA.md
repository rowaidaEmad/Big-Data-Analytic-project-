# Exploratory analysis of hourly bike rentals

The cleaned dataset contains 17,379 observed hours in 2011 and 2012. Averages use recorded hours only. Missing hours are excluded, so annual totals also reflect differences in coverage. Each rental is a trip and a rider may make multiple trips.

## F01. How common are busy hours?

![Histogram and density curve](charts/1_distribution.png)

The distribution has a long right tail. The median was 142 rentals per hour and the mean was 189.5. A small number of busy hours raise the average, so the median better describes a typical hour.

## F02. When does demand peak?

![Hourly averages by day type](charts/2_hourly.png)

Working days had peaks around 08:00 and 17:00, consistent with commuting. Demand reached 525 rentals per hour at 17:00. On non-working days the highest average was 373 at 13:00, suggesting that staffing needs shift toward midday.

## F03. How does the distribution vary by season?

![Seasonal boxplots](charts/3_season.png)

Using the season labels from the cleaned file, the median rose from 76 rentals in winter to 199 in summer. The wider summer box indicates more variation among the middle half of observations.

## F04. How do weather groups compare?

![Average rentals by weather and group size](charts/4_weather.png)

Clear hours averaged 205 rentals, misty hours 175 and light rain or snow 112. Heavy rain or snow averaged 74, but only three hours were recorded. That estimate is too uncertain to use as a typical severe-weather forecast.

## F05. How does demand vary with temperature?

![Temperature scatter plot](charts/5_temperature.png)

Warmer hours generally had higher rentals (Pearson r = 0.40). The wide range at similar temperatures shows why temperature alone cannot explain hourly demand.

## F06. Which user group accounts for growth?

![Annual rentals by user type](charts/6_users.png)

Recorded trips increased from 1,243,103 in 2011 to 2,049,576 in 2012. Registered riders accounted for 680,960 of the 806,473 additional trips, about 84% of the increase.

## F07. Are there unusually busy hours?

![Overall hourly boxplot](charts/eda_07_outliers.png)

The boxplot flagged 505 hours above the upper whisker, about 2.9% of all observations. The maximum was 977 rentals. These hours may represent real peaks and were retained.

## F08. Was growth confined to a few months?

![Monthly averages by year](charts/eda_08_monthly.png)

Every month in 2012 had a higher hourly average than the corresponding month in 2011. The highest monthly average shifted from June 2011 (199) to September 2012 (304).

## F09. Do casual and registered riders use bikes at the same times?

![Hourly averages by user type](charts/eda_09_user_hours.png)

Registered trips peaked at 17:00 (387 per hour) with another peak at 08:00 (337). Casual trips had a flatter afternoon pattern, peaking at 14:00 (76). Registered riders account for most of the morning surge.

## F10. How does demand vary with humidity?

![Humidity scatter plot](charts/eda_10_humidity.png)

Higher humidity tended to coincide with lower demand (r = -0.33). The points overlap considerably, so high humidity does not rule out busy hours.

## F11. Is wind speed closely associated with demand?

![Wind speed scatter plot](charts/eda_11_wind.png)

Wind speed had a weak linear association with rentals (r = 0.09). The sparse observations at high speeds limit conclusions about very windy conditions.

## F12. Which weather measures show the strongest linear relationships?

![Weather correlations with demand](charts/eda_12_correlation.png)

Temperature and feels-like temperature tied at r = 0.40 with rentals. The two temperature measures were also highly correlated with each other (r = 0.99), so they provide similar information. These comparisons do not isolate cause and effect or adjust for season and hour.
