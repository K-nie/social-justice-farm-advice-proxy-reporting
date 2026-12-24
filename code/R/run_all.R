# Rebuild every result table and figure from the raw survey files, in order.
# Run from the paper2 folder: Rscript code/R/run_all.R
# The raw data go in ../data/raw (see README). Intermediate files are written to data_processed/.

scripts <- c("01_nigeria.R", "02_malawi.R", "03_uganda.R", "04_tanzania.R", "05_ethiopia.R", "06_ghana.R",
             "07_households.R", "08_gaps.R", "09_respondent.R", "10_lists.R", "11_channels.R", "12_ethiopia.R",
             "13_poverty_assets.R", "14a_rainfall_data.R", "14_rainfall.R", "15_advice_practice.R", "16_inference.R",
             "17_tables.R", "18_figures.R")
for (s in scripts) {
  t0 <- Sys.time(); message("== ", s)
  local(source(file.path("code", "R", s), local = TRUE))
  message("   ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
si <- capture.output(sessionInfo())
writeLines(sub("^(BLAS/LAPACK: ).*/([^/;]+;)", "\\1\\2", si), "sessionInfo.txt")   # library name only, not the local path
