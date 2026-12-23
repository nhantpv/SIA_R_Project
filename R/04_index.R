# Day phases, normal level and index (1 = as usual), one year at a time
source("R/functions.R")
e <- fread("data/events.csv"); e[, date := as.IDate(date)]
w <- readRDS("data/weather.rds")
# window: first Monday after the spring holidays to the day before the summer holidays (2026: last day published)
# July 2019 and 2022: summer holidays only (docs/hypotheses_lock.txt)
years <- list("2019" = c("val_201907.rds", "2019-07-08", "2019-07-31"),
              "2022" = c("val_202207.rds", "2022-07-11", "2022-07-29"),
              "2025" = c("val_2025.rds", "2025-04-28", "2025-07-04"),
              "2026" = c("val_2026Q2.rds", "2026-05-04", "2026-06-30"))
for (y in names(years)) {
  p <- years[[y]]; cat("\n==", y, "\n")
  v <- readRDS(file.path("data", p[1])); d <- day_phases(w, e, p[2], p[3])
  d[phase != "out", cat(sprintf("%-8s %2d days, %.1f to %.1f C: %s\n", phase, .N, min(tmax), max(tmax), paste(format(date, "%d/%m"), collapse = " "))), by = phase]
  stopifnot(d[phase != "out", all(date %in% v$date)])
  saveRDS(d, sprintf("data/days_%s.rds", y))

  s <- rbind(v[, .(n = sum(n), kind = "total", group = "All riders"), by = date],
             v[, .(n = sum(n), kind = "ticket"), by = .(date, group = ticket)],
             v[, .(n = sum(n), kind = "network"), by = .(date, group = network)], use.names = TRUE)
  day <- add_index(s, c("kind", "group"), d)
  saveRDS(day[order(kind, group, date)], sprintf("data/daily_index_%s.rds", y))
  print(dcast(day[, .(pct = round(100 * (mean(index) - 1), 1)), by = .(kind, group, phase)], kind + group ~ phase, value.var = "pct"))

  if (y %in% c("2019", "2022")) next            # too few cool days for a station level
  # stations with at least 500 riders a day (rule of E. Come) and 12 cool days
  si <- add_index(v[!is.na(zdc), .(n = sum(n)), by = .(date, zdc)], "zdc", d)
  keep <- si[phase == "cool", .(daily = mean(n), days = .N), by = zdc][daily >= 500 & days >= 12]
  sp <- dcast(si[zdc %in% keep$zdc & phase %in% c("hot", "red"), .(pct = 100 * (mean(index) - 1)), by = .(zdc, phase)], zdc ~ phase, value.var = "pct")
  sp <- merge(sp, keep, by = "zdc"); all <- nrow(sp)
  sp <- merge(sp, readRDS("data/stations.rds"), by = "zdc")
  saveRDS(sp, sprintf("data/station_phase_%s.rds", y))
  cat("stations kept:", all, " with coordinates:", nrow(sp), " median drop, red alert:", round(median(sp$red, na.rm = TRUE), 1), "%  quartiles:", round(quantile(sp$red, c(.25, .75), na.rm = TRUE), 1), " no data on red days:", sum(is.na(sp$red)), "\n")
}
