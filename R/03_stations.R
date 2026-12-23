# Station coordinates and lines (IDFM, emplacement-des-gares-idf)
suppressPackageStartupMessages(library(data.table))
url <- "https://data.iledefrance-mobilites.fr/api/explore/v2.1/catalog/datasets/emplacement-des-gares-idf/exports/csv?use_labels=false&delimiter=%3B"
raw <- "data-raw/stations.csv"
if (!file.exists(raw)) download.file(url, raw, mode = "wb", quiet = TRUE)
s <- fread(raw, sep = ";", encoding = "UTF-8", colClasses = "character")
setnames(s, tolower(names(s)))
cat(names(s), "\n")
geo <- intersect(c("geo_point_2d", "geo_point"), names(s))[1]
s[, c("lat", "lon") := tstrsplit(get(geo), ",", type.convert = TRUE)]
cooled <- c("1", "2", "5", "9", "11", "14")      # fully cooled lines, source: IDFM
st <- s[, .(name = nom_zdc[1], lat = mean(lat), lon = mean(lon),
            modes = paste(sort(unique(mode)), collapse = "+"),
            lines = paste(sort(unique(res_com)), collapse = ", "),
            metro_lines  = uniqueN(indice_lig[mode == "METRO"]),
            cooled_lines = uniqueN(indice_lig[mode == "METRO" & indice_lig %in% cooled])),
        by = .(zdc = sub("[.]0+$", "", id_ref_zdc))]
cat("stations:", nrow(st), " missing coords:", sum(is.na(st$lat)), "\n")
v <- readRDS("data/val_2026Q2.rds")
tot <- v[, .(n = sum(n)), by = .(stop, zdc, name)]
bad <- tot[!zdc %in% st$zdc | is.na(zdc)]
cat("stops without a match:", nrow(bad), " share of riders:", round(100 * sum(bad$n) / sum(tot$n), 2), "%\n")
print(bad[order(-n)][1:min(12, .N)])
saveRDS(st, "data/stations.rds")
