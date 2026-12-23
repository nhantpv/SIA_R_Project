# Heatwaves and public transport ridership in Ile-de-France

Question: do riders react to temperature, or to the red heat alert and train cancellations?

Run `Rscript run_all.R` (needs `unzip`, `awk`, `zcat`). Raw files are downloaded to data-raw/ (not committed).

| Script | Does |
|---|---|
| R/functions.R | rules shared by all years: reading, cleaning, day phases, index, tests |
| R/01_validations.R | downloads and cleans IDFM rail validations (Q2 2026; Q2 and early July 2025; July 2019 and 2022) |
| R/02_weather.R | Paris-Montsouris daily temperature, Meteo-France |
| R/03_stations.R | station coordinates and lines |
| R/04_index.R | day phases, normal level, index by day and station |
| R/05_tests.R | confidence intervals and tests, year by year |
| R/06_confirm.R | does 2025 confirm what 2026 suggested? |
| R/07_alert_or_heat.R | very hot days without red alert (July 2019, July 2022); prediction check |
| R/07b_closed_stations.R | same tests without stations closed for works (metro line 3 in 2025) |
| R/08_app_data.R | small tables for the dashboard, in app/data |
| app/app.R | the Shiny dashboard: open it and click Run App |

Hypotheses were written and locked before opening the 2025 data: docs/hypotheses.md, docs/hypotheses_lock.txt.
Q2 2026 is exploratory; 2025 is the confirmation set.

Known limits: seven red-alert days in three years (2019, 2025, 2026); the alert, train cancellations and school closures came together; July 2019 and 2022 are school holidays, with 8 and 7 cool days.

Sources: Ile-de-France Mobilites open data (ODbL / Licence Ouverte), Meteo-France (Licence Ouverte).
