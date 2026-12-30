# Cyclistic bike-share case study

Capstone of the Google Data Analytics Professional Certificate (Coursera). The question from the course: how do casual riders and yearly members use the bikes differently?

| File | What it does |
|---|---|
| `Cyclistic_R_project.R` | Combines twelve months of trips (2022), adds ride length, weekday and month, and removes missing values, negative ride lengths and duplicates |
| `Cyclistic_data_vis.twb` | Tableau workbook that compares casual riders with members |

**Tools:** R (tidyverse, janitor, skimr, lubridate), Tableau.

**Data:** the public Divvy trip data for 2022. The files are large and are not in this repository; the script expects them in `Raw_Data/`.
