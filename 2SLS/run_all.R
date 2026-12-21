# =============================================================================
# run_all.R — run the full 2SLS analysis chain in one R session
# =============================================================================
# Open industrialflex_dk.Rproj in RStudio and run this file (or, from the repo
# root: Rscript 2SLS/run_all.R). All scripts run in the same session, because
# the supporting scripts use objects created by Final Script.R.
#
# Runtime with the default switches: roughly 15-20 minutes.
#
# Not included:
#   - 01_data_fetch (Python; raw data is already in data/raw/)
#   - 02_data_prep/datacleaning.R (needs source files that are not in the repo)
#   - 02_data_prep/DK19DK36DK10 Method.R (downloads from the API; its output is
#     not used by the analysis)
# =============================================================================

# ── Switches (see top of Final Script.R) ─────────────────────────────────────
RUN_AR_GRID   <- FALSE   # TRUE: recompute Anderson-Rubin sets (slow)
RUN_POWER_SIM <- FALSE   # TRUE: rerun power simulations (many hours)

# ── Scripts, in run order ────────────────────────────────────────────────────
.ra_scripts <- c(
  "2SLS/03_main_analysis/Final Script.R",           # builds consumption_panel + all main models
  "2SLS/04_supporting_analysis/APPENDIX SCRIPT.R",
  "2SLS/04_supporting_analysis/Visuals.R",
  "2SLS/04_supporting_analysis/Sensitivity Tables Export.R",  # writes data/tables/
  "2SLS/04_supporting_analysis/tF valid inference.R",
  "2SLS/04_supporting_analysis/Estimations Year over Year.R",
  "2SLS/04_supporting_analysis/Identification chain.R",
  "2SLS/04_supporting_analysis/Consumption shares script.R",
  "2SLS/04_supporting_analysis/Correlation_weights.R",
  "2SLS/04_supporting_analysis/Lagged.R",            # last: it re-sorts consumption_panel
  "2SLS/02_data_prep/Diagnostics data v0.1.R",       # needs prices_wide from Final Script
  "2SLS/04_supporting_analysis/Flexibillityband.R"   # stops: needs inputs not in the repo
)

# Bookkeeping variables start with "." so the sourced scripts, which share this
# session, cannot overwrite them (Final Script.R uses its own loop variable `i`).
.ra_root   <- here::here()
.ra_status <- data.frame(script = .ra_scripts, ok = NA, minutes = NA_real_, message = "",
                         stringsAsFactors = FALSE)

for (.ra_i in seq_along(.ra_scripts)) {
  .ra_path <- file.path(.ra_root, .ra_scripts[.ra_i])
  cat("\n\n#####################################################################\n")
  cat("## Running:", .ra_scripts[.ra_i], "\n")
  cat("#####################################################################\n")
  .ra_t0  <- Sys.time()
  .ra_res <- tryCatch({
    source(.ra_path, encoding = "UTF-8", echo = FALSE)
    "ok"
  }, error = function(e) conditionMessage(e))
  .ra_status$minutes[.ra_i] <- round(as.numeric(difftime(Sys.time(), .ra_t0, units = "mins")), 1)
  .ra_status$ok[.ra_i]      <- identical(.ra_res, "ok")
  .ra_status$message[.ra_i] <- if (.ra_status$ok[.ra_i]) "" else substr(.ra_res, 1, 120)
}

setwd(.ra_root)
cat("\n\n=========================== RUN SUMMARY ===========================\n")
print(.ra_status[, c("script", "ok", "minutes")], right = FALSE, row.names = FALSE)
if (any(!.ra_status$ok)) {
  cat("\nErrors:\n")
  for (.ra_j in which(!.ra_status$ok)) cat(" -", .ra_status$script[.ra_j], ":", .ra_status$message[.ra_j], "\n")
}
