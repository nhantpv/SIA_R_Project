# Shared functions: every year goes through the same rules
suppressPackageStartupMessages({library(data.table); library(sandwich)})

# Large Excel sheet read as a stream: readxl needs more memory than this project has (1 GB)
read_big_xlsx <- function(f) {
  con <- pipe(paste("unzip -p", shQuote(f), "xl/sharedStrings.xml; echo"))   # echo: the file has no final newline
  s <- paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = ""); close(con)
  count <- as.integer(sub(".*uniqueCount=\"([0-9]+)\".*", "\\1", substr(s, 1, 400)))
  s <- gsub("<[^>]+>", "", regmatches(s, gregexpr("<si>.*?</si>", s, perl = TRUE))[[1]])
  for (k in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "\u0027"), c("&amp;", "&"))) s <- gsub(k[1], k[2], s, fixed = TRUE)
  stopifnot(length(s) == count)
  x <- fread(cmd = paste("unzip -p", shQuote(f), "xl/worksheets/sheet1.xml | awk -f R/xlsx_rows.awk"),
             sep = "\t", header = FALSE, colClasses = "character", quote = "", encoding = "UTF-8")
  for (j in names(x)) {
    i <- which(startsWith(x[[j]], "#"))
    set(x, i, j, s[as.integer(substring(x[[j]][i], 2)) + 1L])
  }
  setnames(x, as.character(unlist(x[1])))
  x[-1]
}


# raw export -> date, network, stop, zdc, name, ticket, n
clean_validations <- function(v) {
  id <- intersect(c("ID_ZDC", "ID_ZdC", "ID_REFA_LDA", "ID_LDA", "LDA", "lda", "ida"), names(v))[1]
  cat("columns:", names(v), "| station id column:", id, "\n")
  setnames(v, c(id, intersect("Date", names(v))), c("ID_ZDC", if ("Date" %in% names(v)) "JOUR"))   # day column: JOUR or Date
  stopifnot(all(c("JOUR","CODE_STIF_TRNS","CODE_STIF_ARRET","ID_ZDC","LIBELLE_ARRET","CATEGORIE_TITRE","NB_VALD") %in% names(v)))
  # some codes are exported as "800.0": drop the decimal part
  for (k in grep("^(CODE_|ID_ZDC)", names(v), value = TRUE)) set(v, j = k, value = sub("[.]0+$", "", v[[k]]))

  small <- grepl("moins", v$NB_VALD, ignore.case = TRUE)
  v[small, NB_VALD := "5"]                              # same rule as E. Come
  stopifnot(!any(grepl("[A-Za-z]", v$NB_VALD)))
  v[, `:=`(date = if (grepl("/", JOUR[1])) as.IDate(JOUR, "%d/%m/%Y") else as.IDate(substr(JOUR, 1, 10)),
           n    = as.numeric(gsub("[^0-9.]", "", NB_VALD)))]
  stopifnot(!anyNA(v$date), !anyNA(v$n))
  cat("rows:", nrow(v), " total:", format(sum(v$n), big.mark = " "), " days:", uniqueN(v$date),
      " from", format(min(v$date)), "to", format(max(v$date)), " small counts:", sum(small), "\n")
  cat("duplicated keys:", v[, .N, by = .(date, CODE_STIF_TRNS, CODE_STIF_ARRET, CATEGORIE_TITRE)][N > 1, .N], "\n")

  # network from the operator code, not from the station table
  v[, network := fcase(CODE_STIF_TRNS %in% c("100", "760", "761", "762"), "Metro",   # 760-762: new line 14 stations
                       CODE_STIF_TRNS == "810", "RER (RATP)",
                       CODE_STIF_TRNS == "800", "SNCF",
                       default = "Tram-train")]             # 764: T11, T14
  v[grepl(" T1[1-4]$", LIBELLE_ARRET), network := "Tram-train"]   # 2025 files code T11-T14 as SNCF
  print(v[, .(n = sum(n), stops = uniqueN(CODE_STIF_ARRET)), by = .(network, CODE_STIF_TRNS)][order(-n)])

  # one ticket group for short tickets: the anti-pollution pass moves riders
  # from "Forfaits courts" to "Autres titres"
  v[, ticket := fcase(CATEGORIE_TITRE %in% c("Forfait Navigo", "NAVIGO"), "Navigo",
                      toupper(CATEGORIE_TITRE) == "IMAGINE R", "Imagine R",
                      toupper(CATEGORIE_TITRE) == "AMETHYSTE", "Amethyste",
                      grepl("Solidar", CATEGORIE_TITRE) | CATEGORIE_TITRE %in% c("TST", "FGT"), "Solidarite",   # TST, FGT: names before 2023
                      CATEGORIE_TITRE %in% c("Forfaits courts", "Autres titres", "NAVIGO JOUR", "AUTRE TITRE"), "Short tickets",
                      default = "Undefined")]
  print(v[, .(n = sum(n)), by = .(CATEGORIE_TITRE, ticket)][order(-n)])

  v[ID_ZDC == "", ID_ZDC := NA]
  cat("rows without station id:", v[is.na(ID_ZDC), .N], "\n")
  v[]
}
save_validations <- function(v, f) {
  out <- v[, .(n = sum(n)), by = .(date, network, stop = CODE_STIF_ARRET, zdc = ID_ZDC, name = LIBELLE_ARRET, ticket)]
  saveRDS(out, f)
  cat("saved", nrow(out), "rows,", uniqueN(out$stop), "stops in", f, "\n")
}


# day phases, rules of docs/hypotheses.md
day_phases <- function(w, e, from, to) {
  d <- w[date %between% as.IDate(c(from, to))]
  e <- e[year(date) == year(as.IDate(from))]
  red <- e[type == "red", date]; off <- e[type %in% c("off", "strike"), date]
  d[, wd := wday(date)]
  d[, phase := fcase(wd %in% c(1, 7) | date %in% off, "out",
                     tmax >= 30 & date %in% red, "red",
                     tmax >= 37, "very hot",                  # no red alert: only July 2019 and 2022
                     tmax >= 30, "hot",
                     tmax < 28, "cool",
                     date > max(c(red, as.IDate("1900-01-01"))) & length(red) > 0, "after", default = "between")]
  d[]
}

# normal level = median of cool days, same group and same weekday
add_index <- function(x, by, d) {
  x <- merge(x, d[phase != "out", .(date, wd, phase, tmax)], by = "date")
  b <- x[phase == "cool", .(base = as.numeric(median(n))), by = c(by, "wd")]
  x <- merge(x, b, by = c(by, "wd")); x[, index := n / base]; x[]
}


# effect in % with 95% CI; standard error = largest of classical, HC3, Newey-West
# HC3: a day alone in its phase has leverage 1 and gets no HC3 term (docs/hypotheses_lock.txt)
hc3 <- function(r, h, df) ifelse(h > 1 - 1e-8, 0, r^2 / (1 - h)^2)
estimate <- function(m, k) {
  L <- setNames(rep(0, length(coef(m))), names(coef(m))); L[names(k)] <- k
  V <- list(vcov(m), vcovHC(m, omega = hc3), NeweyWest(m, lag = 3, prewhite = FALSE, adjust = TRUE))
  se <- max(sapply(V, function(x) sqrt(drop(t(L) %*% x %*% L)))); b <- sum(L * coef(m)); q <- qt(.975, m$df.residual)
  data.table(pct = 100 * (exp(b) - 1), lo = 100 * (exp(b - q * se) - 1), hi = 100 * (exp(b + q * se) - 1), p = 2 * pt(-abs(b / se), m$df.residual))
}

# log(riders) ~ weekday + phase (+ trend); effects in %, 95% CI, Holm correction
run_tests <- function(day) {
  W <- dcast(day[phase %in% c("cool", "hot", "red", "after")], date + wd + phase ~ group, value.var = "n")[order(date)]
  W[, `:=`(hot = +(phase == "hot"), red = +(phase == "red"), after = +(phase == "after"), t = as.numeric(date - min(date)) / 7)]
  ph <- intersect(c("hot", "red", "after"), W$phase)          # a phase can be empty in a year
  fit <- function(y, trend) lm(as.formula(paste("y ~ 0 + factor(wd) +", paste(ph, collapse = " + "), if (trend) "+ t")), data = cbind(W, y = y))

  K <- list("hot, no red alert" = c(hot = 1), "red alert" = c(red = 1), "red minus hot" = c(red = 1, hot = -1), "after" = c(after = 1))
  K <- Filter(function(k) all(names(k) %in% ph), K)
  run <- function(Y, trend) rbindlist(lapply(names(Y), function(g) { m <- fit(log(Y[[g]]), trend); rbindlist(lapply(names(K), function(k) cbind(series = g, effect = k, trend = trend, estimate(m, K[[k]])))) }))
  g <- c("All riders", "Navigo", "Imagine R", "Amethyste", "Solidarite", "Short tickets", "Metro", "RER (RATP)", "SNCF")
  groups <- setNames(lapply(g, function(x) W[[x]]), g)
  gaps <- list("SNCF vs Metro" = W$SNCF / W$Metro, "Amethyste vs Navigo" = W$Amethyste / W$Navigo,
               "Solidarite vs Navigo" = W$Solidarite / W$Navigo, "Imagine R vs Navigo" = W[["Imagine R"]] / W$Navigo)
  R <- rbind(cbind(table = "groups", rbind(run(groups, FALSE), run(groups, TRUE))), cbind(table = "gaps", rbind(run(gaps, FALSE), run(gaps, TRUE))))
  R[, p_holm := p.adjust(p, "holm"), by = .(table, effect, trend)]
  cat("days used:", nrow(W), "\n")
  R[]
}
# one line per test: without trend | with trend
show_tests <- function(R, tab) {
  J <- R[trend == FALSE & table == tab][R[trend == TRUE & table == tab], on = .(table, series, effect)]
  J[, cat(sprintf("%-20s %-17s %5.1f [%5.1f;%5.1f] %.3f | %5.1f [%5.1f;%5.1f] %.3f\n", series, effect, pct, lo, hi, p_holm, i.pct, i.lo, i.hi, i.p_holm), sep = "")]
  invisible()
}

# both Julys (2019, 2022) in one model; very hot = 37 C or more without red alert
july <- function(D, y, trend, extra = character()) {
  D <- copy(D)[, `:=`(y = log(y), y22 = +(year == "2022"), hot = +(phase == "hot"), vhot = +(phase == "very hot"), red = +(phase == "red"), after = +(phase == "after"),
    d19 = +(date == as.IDate("2022-07-19")),
    t19 = (year == "2019") * as.numeric(date - as.IDate("2019-07-08")) / 7, t22 = (year == "2022") * as.numeric(date - as.IDate("2022-07-11")) / 7)]
  x <- c("y22", "hot", "vhot", "red", "after", extra, if (trend) c("t19", "t22"))
  x <- x[sapply(x, function(k) uniqueN(D[[k]]) > 1)]
  lm(as.formula(paste("y ~ 0 + factor(wd) +", paste(x, collapse = " + "))), data = D)
}
