# Read and clean the IDFM rail validations: Q2 2026; Q2 and early July 2025; July 2019 and July 2022
source("R/functions.R")
options(timeout = 900)
portal <- "https://data.iledefrance-mobilites.fr/api/explore/v2.1/catalog/datasets/"

cat("== 2026\n")
raw <- "data-raw/val_2026Q2.csv"
if (!file.exists(raw)) download.file(paste0(portal, "validations-reseau-ferre-nombre-validations-par-jour-2eme-trimestre/exports/csv?use_labels=true&delimiter=%3B"), raw, mode = "wb", quiet = TRUE)
v <- fread(raw, sep = ";", encoding = "UTF-8", colClasses = "character")
setnames(v, toupper(names(v)))
v <- clean_validations(v)
stopifnot(nrow(v) == 464229, sum(v$n) == 579350789)   # totals shown on the IDFM portal
# two stations without a usable id, matched by hand
v[LIBELLE_ARRET %like% "port d.Orly", ID_ZDC := "63284"]
v[LIBELLE_ARRET %like% "^PONT DE L.ALMA$", ID_ZDC := "71271"]
save_validations(v, "data/val_2026Q2.rds")
rm(v); invisible(gc())

cat("\n== 2025\n")
zip <- "data-raw/data-rf-2025.zip"
if (!file.exists(zip)) download.file(paste0(portal, "histo-validations-reseau-ferre/files/f23d8b3b613b51008b8419a33a47e0cf"), zip, mode = "wb", quiet = TRUE)
read_quarter <- function(q, last) {
  f <- sprintf("2025_%s_NB_FER.xlsx", q)
  if (!file.exists(file.path("data-raw/2025", f)))
    unzip(zip, files = sprintf("data-rf-2025/%s FER/%s", q, f), exdir = "data-raw/2025", junkpaths = TRUE)
  cat("\n--", f, "\n")
  x <- clean_validations(read_big_xlsx(file.path("data-raw/2025", f)))
  x[date <= as.IDate(last), .(date, CODE_STIF_ARRET, ID_ZDC, LIBELLE_ARRET, network, ticket, n)]
}
v <- rbind(read_quarter("T2", "2025-06-30"), read_quarter("T3", "2025-07-04"))
save_validations(v, "data/val_2025.rds")
rm(v); invisible(gc())

# July 2019 and July 2022: one text file per half-year, only the July rows are read
files <- c("2019" = "6d7e7b859e6acac7bebad18bdb37bfc3", "2022" = "2a6afefb59a0ccd657ba46962c96d90b")
for (y in names(files)) {
  cat("\n== July", y, "\n")
  zip <- sprintf("data-raw/data-rf-%s.zip", y)
  if (!file.exists(zip)) download.file(paste0(portal, "histo-validations-reseau-ferre/files/", files[[y]]), zip, mode = "wb", quiet = TRUE)
  v <- fread(cmd = sprintf("unzip -p %s data-rf-%s/%s_S2_NB_FER.txt | tr -d \"\\r\" | awk \"NR==1 || /^[0-9][0-9]\\/07\\//\"", zip, y, y),
             colClasses = "character", encoding = "UTF-8", quote = "")          # 2019: tab, 2022: semicolon
  v[, LIBELLE_ARRET := trimws(LIBELLE_ARRET)]
  save_validations(clean_validations(v), sprintf("data/val_%s07.rds", y))
}
