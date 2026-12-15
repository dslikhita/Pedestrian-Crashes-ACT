# ACT Pedestrian Crash Analysis Dashboard

**Where, when and how are pedestrians being hit on Canberra's roads?**
An analysis of 563 real ACT pedestrian crash records (2012 to July 2021), with an interactive R Shiny dashboard and a data-driven recommendation for road-safety planners.

`R` · `flexdashboard` · `Shiny` · `plotly` · `leaflet` · `ggplot2` · `dplyr`

---

## Business problem

Road-safety planners need to know where, when and how pedestrians are being hit, so they can target crossings, speed management and safety campaigns. The ACT records are a flat table with one row per crash, which is hard to explore and easy to misread.

**Stakeholders:** ACT road-safety and traffic-management teams, city planners, and the pedestrians who use Canberra's streets.

**Current process:** To spot a pattern by year, suburb or hour, someone has to filter and pivot the table by hand, and there is no map view of hotspots.

## My role

This was a university course project with a team of three (University of Canberra, team "Magic Leap"). I did the **data preparation, the analysis and the interactive dashboard in R**.

## Data

| | |
|---|---|
| Source | ACT Government open data: Pedestrian crashes (Transport Canberra and City Services) |
| Records | 563 crashes, 21 Jan 2012 to 6 Jul 2021 (2021 is a part year) |
| Fields | Crash ID, date, time, severity, crash type, pedestrians involved, pedestrian casualties, suburb, location |

**Data preparation** (`R/01_data_cleaning.R`)
- Removed an empty trailing column and gave the columns analysis-friendly names
- Standardised dates and times, and upper-cased suburb names
- Extracted latitude and longitude from the location text
- Added year, month, weekday and hour fields for the dashboard
- Validation checks: 563 unique crash IDs and no duplicates; 1 record has no location, so it is left off the map

## Key findings

All figures are recalculated from the records by `R/02_key_findings.R`.

| Finding | Figure |
|---|---|
| Pedestrians struck **on the road** | **84%** (472 of 563) |
| Crashes causing injury | 64% (363) |
| Fatal crashes | 2% (11) |
| Crashes on a **Thursday or Friday** | **36%** (205) |
| Crashes in **Canberra City** | **21%** (117), the highest of 80 suburbs |

![Crashes by hour of day](images/crashes_by_hour.png)

Crashes peak at **8am** and **3pm**, with elevated counts through to 6pm: the school and commuter peaks.

![Crashes by suburb](images/crashes_by_suburb.png)

![Crashes by year](images/crashes_by_year.png)

## Recommendation

1. **Prioritise crossing and speed-management reviews in Canberra City** (21% of crashes), then Woden, Belconnen and Gungahlin.
2. **Time safety campaigns and enforcement to the 8am and 3pm to 6pm peaks**, especially on Thursdays and Fridays.
3. **Focus on on-road risk:** 84% of crashes are pedestrians struck on the road.
4. **Add pedestrian-volume data before ranking suburbs by risk** (see the limitation below).

**Limitation that matters:** these are counts, not rates. Canberra City probably has the most foot traffic, so it may not be the riskiest place per pedestrian.

## Interactive dashboard
![Dashboard insights page](images/dashboard_insights.png)
![Dashboard hotspot map](images/dashboard_map.png)
The dashboard (`dashboard/pedestrian_dashboard.Rmd`) has four pages:

- **Insights:** filter by year, severity and crash type; headline figures
- **Time of day:** crashes by hour (interactive), time-of-day bands and crash types
- **Patterns:** monthly view for a chosen year, and the trend for the top 3 suburbs
- **Canberra map:** clustered hotspot map of every crash with a location

**Dashboard Walkthrough**
https://github.com/user-attachments/assets/a3ffdceb-702c-4a9d-9558-60f5d2f0b499

**Hotspot map**
https://github.com/user-attachments/assets/ca277638-26df-464e-9321-2082f486b51e



Live version of the team dashboard: https://u3245851-alishabaniya.shinyapps.io/MagicLeap_PedestrianCrashes/

## How to run it

1. Install R and RStudio, then install the packages:
   ```r
   install.packages(c("dplyr", "stringr", "ggplot2", "plotly", "leaflet", "shiny", "flexdashboard", "rmarkdown"))
   ```
2. Open the project folder in RStudio and set it as the working directory.
3. Run the cleaning and findings scripts:
   ```r
   source("R/01_data_cleaning.R")
   source("R/02_key_findings.R")
   ```
4. Open `dashboard/pedestrian_dashboard.Rmd` and click **Run Document**.

## Repository structure

```
├── data/
│   ├── raw/act_pedestrian_crashes_2012_2021.csv     # original ACT open-data export
│   └── clean/pedestrian_crashes_clean.csv           # output of 01_data_cleaning.R
├── R/
│   ├── 01_data_cleaning.R                           # cleaning and validation
│   └── 02_key_findings.R                            # figures and charts in this README
├── dashboard/
│   └── pedestrian_dashboard.Rmd                     # interactive flexdashboard (Shiny)
└── images/                                          # charts and dashboard screenshots
```

## Team

Alisha Baniya, Sebastian Joseph and Sai Likhita Damarla, University of Canberra.

---

**Sai Likhita Damarla**: Business Analyst / Data Analyst, Canberra · [LinkedIn](https://www.linkedin.com/in/dslikhita)
