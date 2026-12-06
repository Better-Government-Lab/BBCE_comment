# SIPP-reported SNAP units in December 2019 against FY2019 QC households.
# Usage: Rscript sipp_snap_undercount.R sipp_units.rds qc_pub_fy2019.csv
suppressMessages(library(data.table))
a <- commandArgs(trailingOnly = TRUE)
x <- readRDS(a[1])
cat("objects:", names(x), "\n")
U <- as.data.table(x$U); H <- as.data.table(x$H)
cat("U cols:", paste(names(U), collapse = " "), "\n")
ycol <- intersect(c("dec", "yr", "year"), names(U))[1]
cat("year col:", ycol, "\n")
print(U[, .(units_m = sum(w) / 1e6, people_m = sum(w * n_cov) / 1e6, n = .N), by = c(ycol)])
qc <- fread(a[2], select = c("HHLDNO", "HWGT", "FYWGT", "CERTHHSZ", "STATE"))
wcol <- if ("FYWGT" %in% names(qc) && !all(is.na(qc$FYWGT))) "FYWGT" else "HWGT"
qc <- qc[!STATE %in% c(66, 78)]
cat("QC FY2019 households (m):", sum(qc[[wcol]]) / 1e6, " people (m):", sum(qc[[wcol]] * qc$CERTHHSZ) / 1e6, " weight:", wcol, "\n")
