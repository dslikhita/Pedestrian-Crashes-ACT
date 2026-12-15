# =============================================================================
# 02_key_findings.R
# Recalculates every figure quoted in the README and saves the summary charts
#
# Input : data/clean/pedestrian_crashes_clean.csv  (run 01_data_cleaning.R first)
# Output: images/crashes_by_hour.png, images/crashes_by_suburb.png,
#         images/crashes_by_year.png, and key figures printed to the console
#
# Run from the repository root:  Rscript R/02_key_findings.R
# =============================================================================

library(dplyr)
library(ggplot2)

crashes <- read.csv("data/clean/pedestrian_crashes_clean.csv", stringsAsFactors = FALSE)
n <- nrow(crashes)
pct <- function(x) sprintf("%.0f%%", 100 * x / n)

# ---- Key figures -------------------------------------------------------------
on_road <- sum(crashes$Crash_Type == "Struck pedestrian (On Road)")
injury  <- sum(crashes$Severity == "Injury")
fatal   <- sum(crashes$Severity == "Fatal")
thu_fri <- sum(crashes$Weekday %in% c("Thursday", "Friday"))
city    <- sum(crashes$Reported_Location == "CANBERRA CITY")

cat("Total crashes:               ", n, "\n")
cat("Struck on the road:          ", on_road, pct(on_road), "\n")
cat("Injury crashes:              ", injury, pct(injury), "\n")
cat("Fatal crashes:               ", fatal, pct(fatal), "\n")
cat("Thursday or Friday:          ", thu_fri, pct(thu_fri), "\n")
cat("Canberra City:               ", city, pct(city), "\n")
cat("Suburbs with a crash:        ", n_distinct(crashes$Reported_Location), "\n")

# ---- Chart style -------------------------------------------------------------
base_col <- "#9DB4C8"
peak_col <- "#1F5A8A"
theme_set(theme_minimal(base_size = 12) +
            theme(panel.grid.minor = element_blank(),
                  panel.grid.major.x = element_blank(),
                  plot.title = element_text(face = "bold"),
                  plot.caption = element_text(colour = "grey40", hjust = 0)))
source_note <- "Source: ACT pedestrian crash records 2012-2021 (563 records)"

# ---- Crashes by hour of day --------------------------------------------------
by_hour <- crashes %>%
  count(Hour) %>%
  mutate(Peak = ifelse(Hour %in% c(8, 15), "Peak hours (8am, 3pm)", "Other hours"))

p_hour <- ggplot(by_hour, aes(Hour, n, fill = Peak)) +
  geom_col(width = 0.8) +
  scale_fill_manual(values = c("Other hours" = base_col, "Peak hours (8am, 3pm)" = peak_col)) +
  scale_x_continuous(breaks = 0:23) +
  labs(title = "Pedestrian crashes peak at 8am and 3pm",
       x = "Hour of day (24-hour clock)", y = "Crashes", fill = NULL,
       caption = source_note) +
  theme(legend.position = "top", legend.justification = "left")
ggsave("images/crashes_by_hour.png", p_hour, width = 9, height = 4.5, dpi = 150, bg = "white")

# ---- Top 8 suburbs -----------------------------------------------------------
by_suburb <- crashes %>%
  count(Reported_Location, sort = TRUE) %>%
  slice_head(n = 8) %>%
  mutate(Suburb = tools::toTitleCase(tolower(Reported_Location)),
         Suburb = reorder(Suburb, n))

p_suburb <- ggplot(by_suburb, aes(n, Suburb)) +
  geom_col(fill = ifelse(by_suburb$Reported_Location == "CANBERRA CITY", peak_col, base_col),
           width = 0.7) +
  geom_text(aes(label = n), hjust = -0.3, size = 3.8) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "One in five pedestrian crashes is in Canberra City",
       subtitle = "Top 8 of 80 suburbs. Counts, not rates: busier areas have more pedestrians.",
       x = "Crashes", y = NULL, caption = source_note) +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line())
ggsave("images/crashes_by_suburb.png", p_suburb, width = 8, height = 4.5, dpi = 150, bg = "white")

# ---- Crashes by year -----------------------------------------------------------
by_year <- crashes %>% count(Year)

p_year <- ggplot(by_year, aes(Year, n)) +
  geom_line(colour = peak_col, linewidth = 1) +
  geom_point(colour = peak_col, size = 2.5) +
  scale_x_continuous(breaks = 2012:2021) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Pedestrian crashes per year, 2012 to 2021",
       subtitle = "2021 is a part year: the records end on 6 July 2021.",
       x = NULL, y = "Crashes", caption = source_note) +
  theme(panel.grid.major.x = element_line())
ggsave("images/crashes_by_year.png", p_year, width = 8, height = 4, dpi = 150, bg = "white")

cat("Charts saved to images/\n")
