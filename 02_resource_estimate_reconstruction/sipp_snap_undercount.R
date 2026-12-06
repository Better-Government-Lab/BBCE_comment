# Counts SNAP units that report SNAP in the December 2019 SIPP against FY2019 QC households: the net shortfall of about 19 percent
# (15.2 million against 18.8 million) in the note to Table C4.
# Usage: cd 02_resource_estimate_reconstruction; Rscript sipp_snap_undercount.R data/sipp_units.rds qc_pub_fy2019.csv
# Reads: data/sipp_units.rds (from build_sipp_units.R) and the FY2019 QC file (CSV).
# Writes: prints to the console; saved as outputs/sipp_snap_undercount_output.txt.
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
