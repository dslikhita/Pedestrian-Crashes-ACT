# =============================================================================
# 01_data_cleaning.R
# ACT Pedestrian Crash Analysis: prepare the raw crash records for analysis
#
# Input : data/raw/act_pedestrian_crashes_2012_2021.csv  (ACT open data, 563 rows)
# Output: data/clean/pedestrian_crashes_clean.csv
#
# Run from the repository root:  Rscript R/01_data_cleaning.R
# =============================================================================

library(dplyr)
library(stringr)

raw_path   <- "data/raw/act_pedestrian_crashes_2012_2021.csv"
clean_path <- "data/clean/pedestrian_crashes_clean.csv"

raw <- read.csv(raw_path, check.names = FALSE, encoding = "UTF-8",
                stringsAsFactors = FALSE, na.strings = c("", "NA"))
# The export starts with a byte-order mark; remove it from the first column name
names(raw)[1] <- "Crash ID"
cat("Raw records:", nrow(raw), "\n")

# 1. Drop columns that are more than 90% empty (the export has a blank trailing column)
mostly_empty <- names(raw)[colMeans(is.na(raw)) > 0.9]
raw <- raw[, !names(raw) %in% mostly_empty]

# 2. Rename columns to analysis-friendly names
clean <- raw %>%
  rename(
    Crash_ID              = `Crash ID`,
    Crash_Date            = `Crash Date`,
    Crash_Time            = `Crash Time`,
    Severity              = `Severity`,
    Crash_Type            = `Crash Type`,
    Pedestrians_Involved  = `Pedestrians`,
    Pedestrian_Casualties = `Pedestrian Casualties`,
    Reported_Location     = `Reported Location`,
    Location              = `Location`
  )

# 3. Standardise dates, times and suburb names
clean <- clean %>%
  mutate(
    Crash_Date        = as.Date(Crash_Date, format = "%d-%m-%Y"),
    Crash_Time        = format(strptime(Crash_Time, "%H:%M"), "%H:%M"),
    Reported_Location = toupper(str_trim(Reported_Location))
  )

# 4. Extract latitude and longitude from the "(lat, long)" location text
coords <- str_match(clean$Location, "\\((-?[0-9.]+),\\s*(-?[0-9.]+)\\)")
clean$Latitude  <- as.numeric(coords[, 2])
clean$Longitude <- as.numeric(coords[, 3])

# 5. Add date and time parts used by the dashboard
clean <- clean %>%
  mutate(
    Year    = as.integer(format(Crash_Date, "%Y")),
    Month   = as.integer(format(Crash_Date, "%m")),
    Day     = as.integer(format(Crash_Date, "%d")),
    Weekday = weekdays(Crash_Date),
    Hour    = as.integer(substr(Crash_Time, 1, 2))
  )

# 6. Validation checks: stop if anything unexpected appears
stopifnot(
  nrow(clean) == 563,
  !any(duplicated(clean$Crash_ID)),
  !any(is.na(clean$Crash_Date)),
  !any(is.na(clean$Hour))
)
cat("Duplicate crash IDs:", sum(duplicated(clean$Crash_ID)), "\n")
cat("Records without coordinates (left off the map):", sum(is.na(clean$Latitude)), "\n")
cat("Date range:", format(min(clean$Crash_Date)), "to", format(max(clean$Crash_Date)), "\n")

# 7. Save the clean file (dates written as YYYY-MM-DD)
dir.create(dirname(clean_path), showWarnings = FALSE, recursive = TRUE)
write.csv(clean, clean_path, row.names = FALSE)
cat("Saved", nrow(clean), "records to", clean_path, "\n")
