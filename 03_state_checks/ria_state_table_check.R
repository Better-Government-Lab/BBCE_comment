# What the QC file records about assets where an asset test applies (FY2023), and the resource-based losses implied by the RIA's
# state table (Appendix C) once FY2019 income failures are subtracted: Texas, Idaho, Nebraska and Indiana (Part 3).
# Usage (from the repository root): Rscript 03_state_checks/ria_state_table_check.R qc_pub_fy2023.csv qc_pub_fy2019.csv
#   02_resource_estimate_reconstruction/inputs/ria_2026_text_conversion.txt
# Reads: the two QC files (CSV) and the RIA text (its Appendix C table).
# Writes: prints to the console; saved as outputs/ria_state_table_check_output.txt.
suppressPackageStartupMessages(library(data.table)); a <- commandArgs(TRUE)
cols <- c("STATE", "STATENAME", "FYWGT", "FSUSIZE", "FSNELDER", "FSNDIS", "FSGRINC", "FSNETINC", "FSBEN", "PURE_PA", "CAT_ELIG", "FSASSET", "LIQRESOR", "VEHICLEA", "GROSSCRN", "NETSCRN")
rd <- function(f) { q <- fread(f, select = cols, showProgress = FALSE)[STATE <= 56]
  q[, eod := FSNELDER > 0 | FSNDIS > 0]
  q[, inc_ok := fifelse(eod, fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN, FSGRINC <= GROSSCRN & fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN)]; q }
q <- rd(a[1]); q19 <- rd(a[2])
NONB23 <- c(2, 5, 20, 28, 29, 46, 47, 49, 56); LIM23 <- c(16, 18, 31, 48)        # no BBCE; BBCE with a state asset limit (ID, IN, NE, TX)
q[, grp := fifelse(STATE %in% NONB23, "1 federal asset test (9 states)", fifelse(STATE %in% LIM23, "2 BBCE with state asset limit (ID, IN, NE, TX)", "3 BBCE, no asset test"))]
q[, lim := fifelse(eod, 4250, 2750)]; q[, ast := fcoalesce(as.numeric(FSASSET), 0)]
tab <- function(d) d[, .(cases = .N, hh_m = round(sum(FYWGT) / 1e6, 2),
  any_asset_pct = round(100 * weighted.mean(ast > 0, FYWGT), 1),
  over_fed_limit_pct = round(100 * weighted.mean(ast > lim, FYWGT), 2), over_5000_pct = round(100 * weighted.mean(ast > 5000, FYWGT), 2),
  mean_asset_if_any = round(weighted.mean(ast[ast > 0], FYWGT[ast > 0])), p90_if_any = round(quantile(ast[ast > 0], .9)))]
cat("== FY2023 QC, all households, by asset rule\n"); print(q[, tab(.SD), by = grp][order(grp)])
cat("\n== same, households that pass the federal income tests and are not pure PA\n"); print(q[inc_ok == TRUE & PURE_PA != 1, tab(.SD), by = grp][order(grp)])
cat("\n== by state, asset-limit BBCE states and the nine federal-test states (income-eligible, not pure PA)\n")
print(q[inc_ok == TRUE & PURE_PA != 1 & grp != "3 BBCE, no asset test", tab(.SD), by = .(grp, STATENAME)][order(grp, STATENAME)])
# USDA's state totals (households) less income failures on FY2019 QC = implied resource share
ria <- readLines(a[3], encoding = "UTF-8"); i0 <- grep("^All States \\| 16.9", ria)
stt <- rbindlist(lapply(ria[(i0 + 1):(i0 + 55)], function(z) { x <- strsplit(z, " \\| ")[[1]]; if (length(x) == 4) data.table(STATENAME = gsub("\\*", "", x[1]), usda_hh = as.numeric(x[2])) }))
NONB19 <- c(2, 5, 20, 22, 28, 29, 46, 47, 49, 51, 56)
I <- q19[, .(income19 = round(100 * sum(FYWGT[PURE_PA != 1 & !inc_ok & !(STATE %in% NONB19)]) / sum(FYWGT), 1)), by = STATENAME]
S <- merge(stt, I, by = "STATENAME"); S[, implied_assets := usda_hh - income19]
cat("\n== USDA household totals, our FY2019 income failures, and the implied resource share\n")
print(S[STATENAME %in% c("Texas", "Idaho", "Indiana", "Nebraska", "Michigan", "Alaska", "Arkansas", "Louisiana", "Virginia", "Mississippi", "Missouri")])
