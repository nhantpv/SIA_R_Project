# Small tables for the dashboard, written to app/data
source("R/functions.R")
dir.create("app/data", showWarnings = FALSE, recursive = TRUE)
put <- function(x, f) { fwrite(x, file.path("app/data", f)); cat(sprintf("%-14s %5d rows\n", f, nrow(x))) }
years <- c("2025", "2026")
groups <- c("All riders", "Metro", "RER (RATP)", "SNCF", "Navigo", "Imagine R", "Amethyste", "Solidarite", "Short tickets")

# riders by day against the normal level, and temperature
day <- rbindlist(lapply(years, function(y) cbind(year = y, readRDS(sprintf("data/daily_index_%s.rds", y)))))[group %in% groups]
put(day[order(year, group, date), .(year, date, phase, tmax, group, n, base, change = round(100 * (index - 1), 2))], "daily.csv")
e <- fread("data/events.csv"); e[, date := as.IDate(date)]
d <- rbindlist(lapply(years, function(y) cbind(year = y, readRDS(sprintf("data/days_%s.rds", y)))))
d[e, on = "date", event := i.label]
put(d[, .(year, date, tmax, phase, event)], "days.csv")

# tests, with 95% confidence intervals
R <- rbindlist(lapply(years, function(y) cbind(year = y, fread(sprintf("data/tests_%s.csv", y)))))
put(R[, .(year, series, effect, trend, pct = round(pct, 4), lo = round(lo, 4), hi = round(hi, 4))], "effects.csv")

# stations
s <- rbindlist(lapply(years, function(y) cbind(year = y, readRDS(sprintf("data/station_phase_%s.rds", y)))))
# a drop of 80% or more is a closed station (works), not heat: left out of the map
put(s[!is.na(red) & !is.na(hot) & !is.na(lat) & red > -80, .(year, name, lat = round(lat, 5), lon = round(lon, 5), lines, daily = round(daily), hot = round(hot, 1), red = round(red, 1))], "stations.csv")

# single hot days of 2019, 2022, 2025, 2026 (trend-adjusted)
x <- fread("data/day_effects.csv"); x[, date := as.IDate(date)]
put(x[group %in% groups, .(date, tmax, phase, group, change)], "hot_days.csv")

# scenario: change = slope per degree above 30 C, plus a red-alert effect; typical error on held-out heat episodes
hd <- readRDS("data/weather.rds")[tmax >= 30, date]; ep <- data.table(date = hd, episode = cumsum(c(1, diff(hd) > 3)))
x <- merge(x, ep, by = "date"); x[, `:=`(y = log(1 + change / 100), deg = tmax - 30, red = +(phase == "red"))]
sc <- x[, { m <- lm(y ~ 0 + deg + red, .SD)
  err <- sapply(unique(episode), function(q) { p <- predict(lm(y ~ 0 + deg + red, .SD[episode != q]), .SD[episode == q]); mean(abs(100 * (exp(p) - exp(y[episode == q])))) })
  .(slope = 100 * (exp(coef(m)[[1]]) - 1), red = 100 * (exp(coef(m)[[2]]) - 1), error = mean(err)) }, by = group]
print(sc); put(sc, "scenario.csv")
put(unique(day[year == "2026" & group %in% sc$group, .(group, wd, base)])[order(group, wd)], "normal_level.csv")
put(fread("data/confirm.csv"), "confirm.csv")
# error on held-out heatwaves: trend-adjusted days (used in the app) and raw index (check fixed in advance)
mae <- function(f) fread(f)[, .(mae = mean(abs(actual - predicted))), by = .(model, episode)][, .(mae = mean(mae)), by = model]
put(merge(mae("data/prediction_check_adjusted.csv"), mae("data/prediction_check.csv")[, .(model, mae_locked = mae)], by = "model"), "prediction.csv")
# same tests without stations closed on some days
put(fread("data/tests_without_closed.csv")[, .(year, series, effect, trend, pct = round(pct, 4), lo = round(lo, 4), hi = round(hi, 4))], "without_closed.csv")
