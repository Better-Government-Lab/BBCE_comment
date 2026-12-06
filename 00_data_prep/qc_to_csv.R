# Convert the public SNAP QC case files from FNS's SPSS (.sav, FY2017 on) or Stata (.dta, FY2016 and earlier) format to CSV,
# the format the scripts in 02_resource_estimate_reconstruction/ and 03_state_checks/ read. Values are written as stored
# (labels dropped) and variable names in upper case, as in the FY2017 and later files. The .sav files lack the STATENAME
# column that FNS's CSV downloads carry, so it is added from 00_qc_analysis_file/additional_data/state_data.csv (the same
# names as in the CSV downloads); nothing else changes.
#   Rscript qc_to_csv.R <qc_pub_fyYYYY.sav or .dta> [<more files>]
# Each CSV is written next to its source file with the same name (qc_pub_fyYYYY.csv).
suppressMessages(library(data.table))
here_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
sd <- fread(file.path(here_dir, "..", "00_qc_analysis_file", "additional_data", "state_data.csv"), encoding = "UTF-8")
setnames(sd, c("state", "fips")); sd[, fips := as.integer(fips)]
for (f in commandArgs(trailingOnly = TRUE)) {
  x <- if (grepl("\\.dta$", f, ignore.case = TRUE)) haven::read_dta(f) else haven::read_sav(f)
  x <- as.data.table(haven::zap_labels(x)); setnames(x, toupper(names(x)))
  if (!"STATENAME" %in% names(x)) { x[, STATE := as.integer(STATE)]; x[sd, STATENAME := i.state, on = c(STATE = "fips")] }
  out <- sub("\\.(sav|dta)$", ".csv", f, ignore.case = TRUE)
  fwrite(x, out)
  cat(f, "->", out, ":", nrow(x), "cases\n")
}
