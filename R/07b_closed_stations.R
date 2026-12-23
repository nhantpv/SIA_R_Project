# Check: do the results hold without stations that were closed on some days?
# (metro line 3 was closed for works from Opera to Gallieni from 28 June to 3 August 2025, red-alert day included)
# Added after seeing the results. A station counts as closed when it has under 20% of its usual riders on an analysed day.
source("R/functions.R"); options(width = 100)
files <- c("2019" = "val_201907.rds", "2022" = "val_202207.rds", "2025" = "val_2025.rds", "2026" = "val_2026Q2.rds")
day <- list(); closed <- list(); tests <- list()
for (y in names(files)) {
  v <- readRDS(file.path("data", files[[y]])); d <- readRDS(sprintf("data/days_%s.rds", y))
  v <- v[date %in% d[phase != "out", date]]; v[, station := paste(network, name, sep = " | ")]
  g <- v[, .(n = sum(n)), by = .(date, station)][CJ(date = unique(v$date), station = unique(v$station)), on = c("date", "station")]
  g[is.na(n), n := 0]; g[, usual := as.numeric(median(n)), by = station]
  g <- merge(g[usual >= 500 & n < 0.2 * usual], d[, .(date, phase)], by = "date")
  closed[[y]] <- g[, .(year = y, days = .N, hot_or_red_days = sum(phase %in% c("hot", "very hot", "red")), usual = usual[1]), by = station]
  cat("==", y, " stations closed on some day:", nrow(closed[[y]]), " share of riders:", round(100 * v[station %in% closed[[y]]$station, sum(n)] / sum(v$n), 1), "%\n")
  v <- v[!station %in% closed[[y]]$station]
  s <- rbind(v[, .(n = sum(n), group = "All riders"), by = date], v[, .(n = sum(n)), by = .(date, group = ticket)], v[, .(n = sum(n)), by = .(date, group = network)], use.names = TRUE)
  day[[y]] <- cbind(year = y, add_index(s, "group", d))
  if (y %in% c("2025", "2026")) tests[[y]] <- cbind(year = y, run_tests(day[[y]]))
}
fwrite(rbindlist(closed), "data/closed_stations.csv")
D <- dcast(rbindlist(day[c("2019", "2022")])[phase %in% c("cool", "hot", "very hot", "red", "after")], year + date + wd + tmax + phase ~ group, value.var = "n")[order(date)]
J <- rbindlist(lapply(c(FALSE, TRUE), function(tr) { m <- july(D, D[["All riders"]], tr)
  rbind(cbind(effect = "very hot, no red alert", estimate(m, c(vhot = 1))), cbind(effect = "red alert", estimate(m, c(red = 1))))[, `:=`(year = "July 2019 and 2022", series = "All riders", trend = tr)] }))
R <- rbind(rbindlist(tests), J, fill = TRUE); fwrite(R, "data/tests_without_closed.csv")
cat("\nWithout closed stations: effect in % [95% CI], no trend | with trend\n")
P <- R[trend == FALSE][R[trend == TRUE], on = .(year, series, effect), nomatch = NULL][series %in% c("All riders", "Metro", "SNCF", "SNCF vs Metro", "Amethyste vs Navigo", "Short tickets") & effect != "after"]
invisible(P[, cat(sprintf("%s %s, %s: %.1f [%.1f; %.1f] | %.1f [%.1f; %.1f]\n", year, series, effect, pct, lo, hi, i.pct, i.lo, i.hi), sep = "")])
