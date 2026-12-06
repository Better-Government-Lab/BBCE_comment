# Convert the public SNAP QC case files from FNS's SPSS (.sav, FY2017 on) or Stata (.dta, FY2016 and earlier) format to CSV,
# the format the scripts in 02_resource_estimate_reconstruction/ and 03_state_checks/ read. Values are written as stored
# (labels dropped) and variable names in upper case, as in the FY2017 and later files; nothing else changes.
#   Rscript qc_to_csv.R <qc_pub_fyYYYY.sav or .dta> [<more files>]
# Each CSV is written next to its source file with the same name (qc_pub_fyYYYY.csv).
suppressMessages(library(data.table))
for (f in commandArgs(trailingOnly = TRUE)) {
  x <- if (grepl("\\.dta$", f, ignore.case = TRUE)) haven::read_dta(f) else haven::read_sav(f)
  x <- as.data.table(haven::zap_labels(x)); setnames(x, toupper(names(x)))
  out <- sub("\\.(sav|dta)$", ".csv", f, ignore.case = TRUE)
  fwrite(x, out)
  cat(f, "->", out, ":", nrow(x), "cases\n")
}
