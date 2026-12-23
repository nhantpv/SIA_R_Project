# Inference, same model for both years. 2026 generated the hypotheses, 2025 tests them.
# columns: effect in % [95% CI] Holm p, without trend | with trend
source("R/functions.R")
for (y in c("2026", "2025")) {
  cat("\n==", y, "\n")
  R <- run_tests(readRDS(sprintf("data/daily_index_%s.rds", y)))
  fwrite(R, sprintf("data/tests_%s.csv", y))
  show_tests(R, "groups"); cat("\n"); show_tests(R, "gaps")
}
