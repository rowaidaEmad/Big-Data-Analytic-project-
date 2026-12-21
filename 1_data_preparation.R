# ==============================================================
# 1_data_preparation.R  -  Data Preparation
# Input : dataset/hour.csv  (raw data, never changed)
# Output: results/bike_cleaned.csv  (clean data for the rest of the team)
# Run it: open BikeProject.Rproj, then Ctrl + Shift + S
# ==============================================================


# ---- Step 1: Load the data (as in Lab 3) --------------------
# na.strings = "" -> empty cells become NA, so we can find them
data <- read.csv("dataset/hour.csv", na.strings = "", header = TRUE)


# ---- Step 2: Understand the structure (Labs 3 and 4) --------
dim(data)       # rows and columns -> 17379 rows x 17 columns
names(data)     # column names
str(data)       # type of each column
summary(data)   # min / quartiles / mean / max of each column (and NA count if any)
# From summary(): no NA's line appears, no negative values,
# and temp, atemp, hum, windspeed are all between 0 and 1.


# ---- Step 3: Look for the 4 data problems -----------

# 3a. INCOMPLETE data: missing values
colSums(is.na(data))              # NA count per column -> all 0
sum(is.na(data))                  # total -> 0
# If there were NAs we would either remove those rows:
#     data <- na.omit(data)
# or fill them with a default value, e.g. the median:
#     data$hum[is.na(data$hum)] <- median(data$hum, na.rm = TRUE)
# Here nothing needs to be filled or removed.

# 3b. DUPLICATED data
sum(duplicated(data))             # -> 0, nothing to remove
# If there were any:  data <- data[!duplicated(data), ]

# 3c. INCORRECT values (negative or impossible)
sum(data[, c("casual", "registered", "cnt")] < 0)    # negative counts -> 0
hum_zero <- sum(data$hum == 0)                       # humidity = 0 -> 22 rows
hum_zero
unique(data$dteday[data$hum == 0])                   # all on 2011-03-10
# 0% humidity is impossible outdoors -> probably a sensor problem.
# We keep the rows (the rental counts are real) and fix only the wrong value:

# 1. Mark the impossible zeros as missing
data$hum[data$hum == 0] <- NA
# 2. Fill them with the median humidity of the dataset
data$hum[is.na(data$hum)] <- median(data$hum, na.rm = TRUE)

median(data$hum)                                     # value used -> 0.63 (63%)
sum(data$hum == 0)                                   # check: now 0 rows

# 3d. INCONSISTENT data (two columns that contradict each other)
# Total must equal casual + registered:
sum(data$cnt != data$casual + data$registered)       # -> 0
# workingday must be 1 only on Mon-Fri that are not holidays:
expected_workingday <- ifelse(data$weekday %in% c(0, 6) | data$holiday == 1, 0, 1)
sum(data$workingday != expected_workingday)          # -> 0
# Because cnt = casual + registered, those two columns must NOT be
# used to predict cnt (that would be "cheating" = data leakage).

# 3e. Missing hours (every day should have 24 rows)
hours_per_day <- table(data$dteday)
sum(hours_per_day < 24)                     # days with missing hours -> 76
24 * length(hours_per_day) - nrow(data)     # total missing hours -> 165
# Which hours of the day are missing? Each hour should appear once per day:
length(hours_per_day) - table(data$hr)      # missing per hour -> most at 2-5 a.m.
min(data$cnt)                               # -> 1: an hour with 0 rentals is never recorded
head(sort(hours_per_day), 5)                # days with the fewest hours
# -> 2012-10-29/30 = Hurricane Sandy, Jan 2011 = snowstorms: the system was closed.
# So missing hours are mostly quiet night hours with 0 rentals, or closures.
# We keep the data as it is and do not invent the missing hours.

# 3f. Season codes: the Readme says 1 = spring, let's check
aggregate(temp ~ season, data = data, FUN = mean)
# Season 1 is the coldest and season 3 the warmest,
# so the real meaning is 1 = Winter, 2 = Spring, 3 = Summer, 4 = Fall.


# 3g. Category counts (Labs 3-4: table): is any group too small?
table(data$season)        # 4 seasons, all well filled
table(data$weathersit)    # 1: 11413  2: 4544  3: 1419  4: only 3 hours!
table(data$holiday)       # 500 holiday hours
table(data$workingday)
heavy_rain <- sum(data$weathersit == 4)
heavy_rain                # -> 3: too few to learn from
# We keep these 3 rows. The ML step merges code 4 into code 3 (rain/snow),
# because a model cannot learn a group from only 3 examples.

# 3h. Outliers in cnt (Lab 5: boxplot rule)
# boxplot.stats() marks values above Q3 + 1.5 x IQR as outliers
outliers <- boxplot.stats(data$cnt)
upper_limit <- outliers$stats[5]
upper_limit                                   # -> 642 bikes per hour
n_outliers <- length(outliers$out)
n_outliers                                    # -> 505 hours (2.9%)
busy <- data[data$cnt > upper_limit, ]
round(100 * mean(busy$hr %in% c(8, 17, 18)))  # -> 81% at 8:00, 17:00 or 18:00
round(100 * mean(busy$workingday == 1))       # -> 82% on working days
table(busy$yr)                                # -> almost all in 2012
# These are real commuter peaks, not errors -> we KEEP them.
# (We only fix values that are impossible, like humidity = 0.)


# ---- Step 4: Transform (make the data easier to use) --------

# 4a. Text dates -> real dates
data$dteday <- as.Date(data$dteday)

# 4b. Number codes -> readable labels (for charts and tests)
data$season_label  <- c("Winter", "Spring", "Summer", "Fall")[data$season]
data$year_label    <- ifelse(data$yr == 0, "2011", "2012")
data$month_label   <- month.abb[data$mnth]
data$weekday_label <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[data$weekday + 1]
data$day_type      <- ifelse(data$workingday == 1, "Working Day", "Non-Working Day")
data$weather_label <- c("Clear", "Mist", "Light Rain/Snow", "Heavy Rain/Snow")[data$weathersit]

# 4c. New feature: part of the day
data$time_period <- cut(data$hr,
                        breaks = c(-1, 5, 11, 17, 23),
                        labels = c("Night", "Morning", "Afternoon", "Evening"))

# 4d. Encoding: turn categories into numbers a model can use
# Label encoding: one number per group (OK here because the parts of the
# day have a natural order: Night < Morning < Afternoon < Evening)
data$time_period_code <- as.integer(data$time_period)
table(data$time_period, data$time_period_code)   # check: Night=1 ... Evening=4

# One-hot encoding: one 0/1 column per group (best for linear regression).
# model.matrix() shows the columns R builds; Night is the baseline (left out).
# lm() does this automatically for every factor, so we only display it here.
head(model.matrix(~ time_period, data = data))

head(data)


# ---- Step 5: Save the clean data ----------------------------
dir.create("results", showWarnings = FALSE)     # make the folder if it does not exist
write.csv(data, "results/bike_cleaned.csv", row.names = FALSE)
cat("Saved results/bike_cleaned.csv:", nrow(data), "rows x", ncol(data), "columns\n")


# ---- Step 6: Save a summary of the checks (for the report) --
dir.create("results", showWarnings = FALSE)

quality <- data.frame(
  check  = c("Rows x columns (raw)",
             "Rows x columns (cleaned)",
             "Missing values",
             "Duplicate rows",
             "Negative counts",
             "cnt != casual + registered",
             "workingday vs weekday/holiday mismatches",
             "Days with missing hours",
             "Total missing hours",
             "Rows with humidity = 0",
             "Heavy rain/snow hours (weathersit = 4)",
             "Outlier hours (cnt > 642, boxplot rule)"),
  result = c(paste(nrow(data), "x 17"),
             paste(nrow(data), "x", ncol(data)),
             sum(is.na(data)),
             sum(duplicated(data)),
             sum(data[, c("casual", "registered", "cnt")] < 0),
             sum(data$cnt != data$casual + data$registered),
             sum(data$workingday != expected_workingday),
             sum(hours_per_day < 24),
             24 * length(hours_per_day) - nrow(data),
             hum_zero,
             heavy_rain,
             n_outliers),
  action = c("Raw file kept unchanged",
             "Added 8 label / feature / encoded columns",
             "Nothing to fill",
             "Nothing to remove",
             "Nothing to fix",
             "casual and registered not used as model inputs",
             "Nothing to fix",
             "Kept as is (e.g. Hurricane Sandy 2012-10-29/30)",
             "Not invented / filled in",
             "Replaced with the median humidity (0.63); rows kept (2011-03-10)",
             "Kept; merged into rain/snow only in the ML step",
             "Kept: real rush hours (81% at 8, 17, 18h)")
)
quality
write.csv(quality, "results/1_data_quality.csv", row.names = FALSE)


# ---- Step 7: Data dictionary (one row per column) ------------
descriptions <- c(
  instant = "Row number", dteday = "Date", season = "1 Winter, 2 Spring, 3 Summer, 4 Fall",
  yr = "0 = 2011, 1 = 2012", mnth = "Month 1-12", hr = "Hour 0-23",
  holiday = "1 = public holiday", weekday = "0 = Sunday ... 6 = Saturday",
  workingday = "1 = Mon-Fri and not a holiday",
  weathersit = "1 Clear, 2 Mist, 3 Light rain/snow, 4 Heavy rain/snow",
  temp = "Temperature / 41", atemp = "Feels-like temperature / 50",
  hum = "Humidity / 100 (zeros replaced by median)", windspeed = "Wind speed / 67",
  casual = "Rentals by non-members", registered = "Rentals by members",
  cnt = "Total rentals in the hour (target) = casual + registered",
  season_label = "Season name", year_label = "2011 or 2012", month_label = "Jan ... Dec",
  weekday_label = "Sun ... Sat", day_type = "Working Day / Non-Working Day",
  weather_label = "Weather name", time_period = "Night, Morning, Afternoon, Evening",
  time_period_code = "Label-encoded time_period: 1 Night ... 4 Evening")

dictionary <- data.frame(
  column      = names(data),
  type        = sapply(data, function(x) class(x)[1]),
  source      = ifelse(names(data) %in% names(read.csv("dataset/hour.csv", nrows = 1)), "original", "added"),
  description = descriptions[names(data)],
  row.names   = NULL)
dictionary
write.csv(dictionary, "results/1_data_dictionary.csv", row.names = FALSE)