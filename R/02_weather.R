# Daily temperature at Paris-Montsouris (Meteo-France station 75114001)
suppressPackageStartupMessages(library(data.table))
base <- "https://meteofrance.s3.sbg.io.cloud.ovh.net/data/synchro_ftp/BASE/QUOT/"
w <- rbindlist(lapply(c("Q_75_previous-1950-2024_RR-T-Vent.csv.gz", "Q_75_latest-2025-2026_RR-T-Vent.csv.gz"), function(f) {
  raw <- file.path("data-raw", f)
  if (!file.exists(raw)) download.file(paste0(base, f), raw, mode = "wb", quiet = TRUE)
  fread(cmd = paste("zcat", raw, "| grep -E \"^(NUM_POSTE|75114001)\""), sep = ";", select = c("NUM_POSTE","NOM_USUEL","AAAAMMJJ","TX","TN"),
        colClasses = c(NUM_POSTE = "character", AAAAMMJJ = "character"))
}))
stopifnot(all(w$NUM_POSTE == "75114001"))
w[, date := as.IDate(AAAAMMJJ, "%Y%m%d")]
w <- w[year(date) %in% c(2019, 2022, 2025, 2026), .(date, tmax = TX, tmin = TN)][order(date)]
print(w[, .(days = .N, from = min(date), to = max(date), missing_tmax = sum(is.na(tmax))), by = .(year = year(date))])
for (p in list(c("2019-07-08", "2019-07-31"), c("2022-07-11", "2022-07-29"), c("2025-06-10", "2025-07-04"), c("2026-05-18", "2026-06-30")))
  cat(year(as.IDate(p[1])), ":", w[date %between% as.IDate(p), paste(format(date, "%d/%m"), tmax, collapse = " | ")], "\n")
saveRDS(w, "data/weather.rds")
