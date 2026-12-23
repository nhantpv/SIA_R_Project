# Alert or heat? Very hot days without red alert, July 2019 and July 2022.
# Rules fixed in docs/hypotheses_lock.txt before these files were opened.
source("R/functions.R"); options(width = 110)
day <- rbindlist(lapply(c("2019", "2022", "2025", "2026"), function(y) cbind(year = y, readRDS(sprintf("data/daily_index_%s.rds", y)))))

# 1. both Julys in one model
D <- dcast(day[year %in% c("2019", "2022") & phase %in% c("cool", "hot", "very hot", "red", "after")], year + date + wd + tmax + phase ~ group, value.var = "n")[order(date)]
K <- list("hot (30-37 C), no red" = c(hot = 1), "very hot (37+), no red" = c(vhot = 1), "red alert (25/7/2019)" = c(red = 1), "red minus very hot" = c(red = 1, vhot = -1))
S <- list("All riders" = D[["All riders"]], Navigo = D$Navigo, Amethyste = D$Amethyste, Metro = D$Metro, "RER (RATP)" = D[["RER (RATP)"]], SNCF = D$SNCF,
          "SNCF vs Metro" = D$SNCF / D$Metro, "Amethyste vs Navigo" = D$Amethyste / D$Navigo)
R <- rbindlist(lapply(names(S), function(s) rbindlist(lapply(c(FALSE, TRUE), function(tr) { m <- july(D, S[[s]], tr)
  rbindlist(lapply(names(K), function(k) cbind(series = s, effect = k, trend = tr, estimate(m, K[[k]])))) }))))
fwrite(R, "data/tests_july.csv")
cat("days used: 2019", D[year == "2019", .N], " 2022", D[year == "2022", .N], "\n"); print(D[, .N, by = .(year, phase)][order(year, phase)])
cat("\nEffect in % [95% CI], without trend | with trend\n")
P <- R[trend == FALSE][R[trend == TRUE], on = .(series, effect)]
invisible(P[, cat(sprintf("%-20s %-23s %5.1f [%5.1f;%5.1f] | %5.1f [%5.1f;%5.1f]\n", series, effect, pct, lo, hi, i.pct, i.lo, i.hi), sep = "")])


# 2. verdict on H1, rule written in advance
v <- R[series == "All riders" & effect == "very hot (37+), no red"]
one <- v[, fcase(lo > -13, "supported", lo <= -13 & hi >= -13 & hi < 0, "rejected", default = "undecided")]
cat("\nH1 (the alert matters beyond temperature):", if (uniqueN(one) == 1) one[1] else "undecided", " [", paste(one, collapse = " / "), "]\n")
cat("extreme heat alone goes with fewer riders:", if (all(v$hi < 0)) "yes" else "not shown by both versions", "\n")

# 3. the named pair
cat("\n19 July 2022 (40.5 C, orange), all riders\n")
for (tr in c(FALSE, TRUE)) { m <- july(D, D[["All riders"]], tr, "d19")
  x <- estimate(m, c(vhot = 1, d19 = 1)); cat(sprintf("  %-10s %5.1f [%5.1f;%5.1f]\n", if (tr) "with trend" else "no trend", x$pct, x$lo, x$hi)) }
cat("24 June 2026 (40.6 C, red), index:", day[date == as.IDate("2026-06-24") & group == "All riders", round(100 * (index - 1), 1)], "\n")

# 4. robustness
cat("\nVery hot days without red alert, all riders, other choices (no trend | with trend)\n")
rob <- function(lab, D, y = "All riders", k = c(vhot = 1)) { x <- lapply(c(FALSE, TRUE), function(tr) estimate(july(D, D[[y]], tr), k))
  cat(sprintf("%-34s %5.1f [%5.1f;%5.1f] | %5.1f [%5.1f;%5.1f]\n", lab, x[[1]]$pct, x[[1]]$lo, x[[1]]$hi, x[[2]]$pct, x[[2]]$lo, x[[2]]$hi)) }
rob("2019 only", D[year == "2019"]); rob("2022 only", D[year == "2022"])
E <- copy(D)[date == as.IDate("2019-07-24"), phase := "red"]; rob("24 July 2019 counted as red", E); rob("  red alert effect then", E, k = c(red = 1))


# 5. every hot day of the four years
h <- day[tmax >= 30 & phase %in% c("hot", "very hot", "red")]
cat("\nChange in % against a cool day of the same weekday\n")
print(dcast(h[tmax >= 35 & group %in% c("All riders", "Navigo", "Amethyste", "Metro", "SNCF")], date + tmax + phase ~ group, value.var = "index", fun.aggregate = function(x) round(100 * (x - 1), 1))[order(tmax)])

# 6. prediction: leave out one heat episode at a time
w <- readRDS("data/weather.rds"); hd <- w[tmax >= 30, date]; ep <- data.table(date = hd, episode = cumsum(c(1, diff(hd) > 3)))
A <- merge(h[group == "All riders"], ep, by = "date"); A[, `:=`(y = log(index), x = tmax - 30, red = +(phase == "red"), top = +(tmax >= 37))]
A[, label := paste0(format(min(date), "%d/%m/%y"), "-", format(max(date), "%d/%m")), by = episode]; A[, episode := label]
M <- list("no effect" = NULL, "temperature" = y ~ 0 + x, "temperature + red alert" = y ~ 0 + x + red, "(explor.) temperature + step at 37 C" = y ~ 0 + x + top)
pr <- rbindlist(lapply(names(M), function(k) rbindlist(lapply(unique(A$episode), function(q) { tr <- A[episode != q]; te <- A[episode == q]
  p <- if (is.null(M[[k]])) rep(0, nrow(te)) else predict(lm(M[[k]], tr), te)
  data.table(model = k, episode = q, date = te$date, actual = 100 * (exp(te$y) - 1), predicted = 100 * (exp(p) - 1)) }))))
fwrite(pr, "data/prediction_check.csv")
mae <- pr[, .(days = .N, mae = mean(abs(actual - predicted))), by = .(model, episode)]
cat("\nMean absolute error, percentage points, by held-out episode\n"); print(dcast(mae, episode + days ~ model, value.var = "mae")[, lapply(.SD, function(z) if (is.double(z)) round(z, 1) else z)])
cat("average over episodes:\n"); print(mae[, .(mae = round(mean(mae), 2)), by = model][order(mae)])
for (k in names(M)[-1]) { b <- lm(M[[k]], A); cat(k, ":", paste(names(coef(b)), round(100 * (exp(coef(b)) - 1), 2), "%", collapse = "  "), "\n") }


# 7. (added after seeing the results) July riders fall week after week, so the raw index misleads for single July days:
#    day effect = observed against weekday + trend fitted on cool days only
eff <- function(d, f) { m <- lm(f, d[phase == "cool"]); d[phase %in% c("hot", "very hot", "red"), .(date, tmax, phase, group, y = log(n) - predict(m, .SD))] }
X <- day[group %in% c("All riders", "Navigo", "Amethyste", "Metro", "RER (RATP)", "SNCF")]
X[, t := as.numeric(date - min(date)) / 7, by = year]
X[, `:=`(t19 = t * (year == "2019"), t22 = t * (year == "2022"))]
J <- rbindlist(lapply(unique(X$group), function(g) rbind(eff(X[group == g & year %in% c("2019", "2022")], log(n) ~ 0 + factor(wd) + year + t19 + t22),
  eff(X[group == g & year == "2025"], log(n) ~ 0 + factor(wd) + t), eff(X[group == g & year == "2026"], log(n) ~ 0 + factor(wd) + t))))
fwrite(J[, .(date, tmax, phase, group, change = round(100 * (exp(y) - 1), 2))], "data/day_effects.csv")
cat("\nTrend-adjusted change in %, single days\n")
print(dcast(J[tmax >= 35], date + tmax + phase ~ group, value.var = "y", fun.aggregate = function(z) round(100 * (exp(z) - 1), 1))[order(phase, tmax)])
B <- merge(J[group == "All riders"], unique(A[, .(date, episode, x, red, top)]), by = "date")
pb <- rbindlist(lapply(names(M), function(k) rbindlist(lapply(unique(B$episode), function(q) { te <- B[episode == q]
  p <- if (is.null(M[[k]])) rep(0, nrow(te)) else predict(lm(M[[k]], B[episode != q]), te)
  data.table(model = k, episode = q, date = te$date, actual = 100 * (exp(te$y) - 1), predicted = 100 * (exp(p) - 1)) }))))
fwrite(pb, "data/prediction_check_adjusted.csv")
cat("\nPrediction check with trend-adjusted days, mean absolute error\n")
print(pb[, .(mae = mean(abs(actual - predicted))), by = .(model, episode)][, .(mae = round(mean(mae), 2)), by = model][order(mae)])
b <- lm(M[[3]], B); print(round(100 * (exp(cbind(effect = coef(b), confint(b))) - 1), 2))
cat("red effect when one episode is left out:", sapply(unique(B$episode), function(q) round(100 * (exp(coef(lm(M[[3]], B[episode != q]))["red"]) - 1), 1)), "\n")

