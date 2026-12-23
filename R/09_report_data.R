# 09_report_data.R
# Writes the numbers used by the figures and tables of the report (Overleaf) to report/numbers.txt.
# Nothing is computed here: it only rounds and prints the tables of app/data and data/.
options(width = 200, scipen = 99)
rd <- function(f) read.csv(file.path("app/data", f))
r1 <- function(x) formatC(round(x, 1), format = "f", digits = 1)
dir.create("report", showWarnings = FALSE)
sink("report/numbers.txt")
day <- rd("daily.csv"); day <- day[day$group == "All riders", ]
for (y in c(2025, 2026)) {
  d <- day[day$year == y, ]; d <- d[order(d$date), ]
  cat("#DAILY", y, "mmdd change tmax phase; n =", nrow(d), "\n")
  s <- paste0(gsub("-", "", substr(d$date, 6, 10)), " ", r1(d$change), " ", r1(d$tmax), " ", d$phase)
  cat(paste(strwrap(paste(gsub(" ", "_", s), collapse = " "), 76), collapse = "\n"), "\n")
  print(table(d$phase))
}
e <- rd("effects.csv")
for (y in c(2025, 2026)) for (f in unique(e$effect)) {
  x <- e[e$year == y & e$effect == f, ]
  a <- x[!x$trend, ]; b <- x[x$trend, ]; b <- b[match(a$series, b$series), ]
  cat("#EFFECT", y, f, "\n")
  cat(paste0(a$series, ": ", r1(a$pct), " [", r1(a$lo), "; ", r1(a$hi), "] | ", r1(b$pct), " [", r1(b$lo), "; ", r1(b$hi), "]"), sep = "\n")
}
sink()
cat(length(readLines("report/numbers.txt")), "lines\n")

# more tables: hot days, prediction, rule, stations
sink("report/numbers.txt", append = TRUE)
cat("#HOT DAYS, trend-adjusted, all riders\n"); h <- rd("hot_days.csv"); print(h[h$group == "All riders", ], row.names = FALSE)
cat("#PREDICTION\n"); print(rd("prediction.csv"), row.names = FALSE)
cat("#RULE\n"); print(rd("scenario.csv"), row.names = FALSE)
s <- rd("stations.csv"); s <- s[s$year == 2026, ]
cat("#STATIONS 2026:", nrow(s), "; share below -10%:", r1(100 * mean(s$red < -10)), "; share above 0:", r1(100 * mean(s$red > 0)), "\n")
print(tapply(s$red, ifelse(grepl("METRO", s$lines), "with metro", "without metro"), median))
sink()
