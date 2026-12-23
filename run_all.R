# Rebuild everything from the raw open data: Rscript run_all.R
for (f in sort(list.files("R", "^[0-9].*[.]R$", full.names = TRUE))) {
  cat("\n==", f, "\n")
  if (system2("Rscript", f, stdout = file.path("data", sub("[.]R$", ".log", basename(f)))) != 0) stop(f, " failed")
}
cat("\nAll scripts finished.\n")
