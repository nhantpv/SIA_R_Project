# Does 2025 confirm what 2026 suggested? Rules fixed in docs/hypotheses.md and docs/hypotheses_lock.txt
source("R/functions.R")
R <- rbindlist(lapply(c("2026", "2025"), function(y) cbind(year = y, fread(sprintf("data/tests_%s.csv", y)))))
H <- data.table(h = c("H1a", "H1b", "H1c", "H2", "H3", "H6"),
  claim = c("no clear drop on hot days without red alert", "drop on red-alert days", "red alert days lose more than hot days",
            "SNCF loses more than metro when the alert turns red", "older riders react before the red alert", "the anti-pollution pass brings extra short-ticket riders"),
  series = c("All riders", "All riders", "All riders", "SNCF vs Metro", "Amethyste vs Navigo", "Short tickets"),
  effect = c("hot, no red alert", "red alert", "red minus hot", "red minus hot", "hot, no red alert", "red alert"),
  sign = c(0, -1, -1, -1, -1, 1))
x <- H[R, on = .(series, effect), nomatch = NULL]
x[, side := fcase(hi < 0, -1, lo > 0, 1, default = 0)]
verdict <- x[, .(verdict = if (all(side == sign[1])) "supported" else if (uniqueN(side) == 1) "not supported" else "undecided"), by = .(h, year)]
x <- verdict[x, on = .(h, year)][order(h, -year, trend)]
fwrite(x[, .(h, claim, year, trend, pct, lo, hi, verdict)], "data/confirm.csv")
for (k in H$h) { cat("\n", k, ": ", H[h == k, claim], "\n", sep = "")
  x[h == k, cat(sprintf("  %s %-13s %6.1f%% [%5.1f; %5.1f]  %s\n", year, fifelse(trend, "with trend", "no trend"), pct, lo, hi, verdict), sep = "")] }

cat("\nWarmest days, all riders (index 1 = cool day of the same weekday)\n")
day <- rbindlist(lapply(c("2025", "2026"), function(y) readRDS(sprintf("data/daily_index_%s.rds", y))))
h <- dcast(day[tmax >= 30 & group %in% c("All riders", "Metro", "SNCF", "Amethyste")], date + tmax + phase ~ group, value.var = "index")[order(tmax)]
h[, c("All riders", "Amethyste", "Metro", "SNCF") := lapply(.SD, function(z) round(100 * (z - 1), 1)), .SDcols = c("All riders", "Amethyste", "Metro", "SNCF")]
print(h)
