# Builds SNAP-unit and household files from the December SIPP person records of 2019, 2022, 2023 and 2024, for the
# household-level shortfall in the note to Table C4.
# Usage: cd 02_resource_estimate_reconstruction; Rscript build_sipp_units.R <folder with sipp_dec_2022.rds to sipp_dec_2024.rds>
#   sipp_dec_2019.rds inputs/state_vehicle_rules.csv data/sipp_units.rds usda_common.R
# Reads: the December extracts (sipp_dec_2019.rds from 00_data_prep/sipp/sipp2020_extract.R; 2022-2024 from the caches that
#   bbce_rule_analysis.R writes in 00_qc_analysis_file/sipp_assets/data/), the vehicle rules and usda_common.R.
# Writes: data/sipp_units.rds; prints unit counts, saved as outputs/build_sipp_units_output.txt.
suppressPackageStartupMessages(library(data.table))
a <- commandArgs(TRUE); source(a[5])
veh_rules <- fread(a[3], header = TRUE); veh_rules[, adult_cap := fcoalesce(as.numeric(adult_cap), Inf)]
# December Y falls in fiscal year Y+1. Limits, poverty guidelines (48 states base/add, AK, HI), standard deductions (1-3, 4, 5, 6+)
LIM <- list("2020" = c(2250, 3500), "2023" = c(2750, 4250), "2024" = c(2750, 4250), "2025" = c(3000, 4500))
FPL <- c(FPL, list("2020" = c(12490, 4420, 15600, 5530, 14380, 5080)))
SD  <- list("2020" = c(167, 178, 209, 240), "2023" = c(193, 193, 225, 258), "2024" = c(198, 208, 244, 279), "2025" = c(204, 217, 254, 291))
# BBCE status by December (FY2020 differs from FY2023-25: LA and VA had no BBCE, MI had a $15,000 limit)
NONB <- list("2020" = c(2, 5, 20, 22, 28, 29, 46, 47, 49, 51, 56), "2023" = NONBBCE, "2024" = NONBBCE, "2025" = NONBBCE)
STT  <- list("2020" = c(48, 16, 18, 31, 26), "2023" = c(STTEST, 26), "2024" = STTEST, "2025" = STTEST)
count_veh2 <- function(g, memb, rule = NULL) { if (!is.null(rule)) { g <- copy(g); g[, `:=`(veh_rule = rule, adult_cap = Inf)] }; count_veh(g, memb) }
finish <- function(x, fy) {
  x[, state_name := fips[sprintf("%02d", state)]]
  x <- merge(x, veh_rules[, .(state_name, veh_rule, adult_cap)], by = "state_name", all.x = TRUE); x[is.na(veh_rule), `:=`(veh_rule = "excess_each", adult_cap = Inf)]
  f <- FPL[[fy]]; k <- fifelse(x$state == 2L, 3L, fifelse(x$state == 15L, 5L, 1L))
  x[, pov := ceiling((f[k] + f[k + 1L] * (n - 1)) / 12)]
  sd <- SD[[fy]]; x[, std := sd[pmin(pmax(n, 3), 6) - 2L]]
  x[, `:=`(gross_pct = 100 * inc / pov, net_pct = 100 * pmax(0, inc - 0.2 * earn - std) / pov, lim_own = fifelse(eod, LIM[[fy]][2], LIM[[fy]][1]), lim23 = fifelse(eod, 4250, 2750))]
  x[, inc_ok := fifelse(eod, net_pct <= 100, gross_pct <= 130 & net_pct <= 100)]
  x[, regime := fifelse(state %in% NONB[[fy]], "No BBCE", fifelse(state %in% STT[[fy]], "State test", "BBCE no test"))]
  x
}
agg <- quote(list(n = .N, n_cov = sum(cov), eod = any(eod_i), eld = any(eld_i), dis = any(dis_i), kids = sum(!adult), has_child = any(!adult), n_adult = sum(adult), n_16plus = sum(age16), n_emp_stu = sum(emp_stu),
               pa_all = all(pa_i), pure_pa = sum(adult) > 0 & all(pa_i[adult]), ssi = any(RSSI_MNYN %in% 1), tanf = any(RTANF_MNYN %in% 1), ss = any(fcoalesce(as.numeric(TSSSAMT), 0) + fcoalesce(as.numeric(TSSCAMT), 0) > 0),
               inc = max(0, sum(inc_i)), earn = max(0, sum(earn_i)), fin = sum(assets_i), fin_doc = sum(doc_i), fin_all = sum(assets_all), bank = sum(bank_i), ret = sum(ret_i), oth = sum(oth_i), snap_amt = sum(fcoalesce(as.numeric(TSNAP_AMT), 0))))
build <- function(p, y) {
  fy <- as.character(y + 1L)
  p <- as.data.table(p)[RIN_UNIV %in% 1 & WPFINWGT > 0]
  p[, pnum := as.integer(PNUM)]; p[, SSUID := if (inherits(SSUID, "integer64")) bit64::as.character.integer64(SSUID) else as.character(SSUID)]
  p[, `:=`(cov = RSNAP_MNYN %in% 1, pa_i = RTANF_MNYN %in% 1 | RSSI_MNYN %in% 1, eld_i = (TAGE_EHC >= 60) %in% TRUE, adult = (TAGE_EHC >= 18) %in% TRUE, age16 = (TAGE_EHC >= 16) %in% TRUE)]
  p[, dis_i := !eld_i & (RSSI_MNYN %in% 1 | ESSRSN2YN %in% 1)]; p[, eod_i := eld_i | dis_i]
  p[, emp_stu := RMESR %in% 1:5 | (RENROLL %in% 1 & age16)]
  p[, assets_all := rowSums(pmax(as.matrix(.SD), 0), na.rm = TRUE), .SDcols = A]; p[, assets_i := fifelse(pa_i, 0, assets_all)]
  p[, doc_i := fifelse(pa_i, 0, rowSums(pmax(as.matrix(.SD), 0), na.rm = TRUE)), .SDcols = c("TVAL_BANK", "TVAL_STMF", "TVAL_BOND", "TOINVVAL")]   # the 2020 MATH SIPP+ guide: accounts, bonds, stocks, mutual funds, other investments
  p[, bank_i := fifelse(pa_i, 0, pmax(fcoalesce(as.numeric(TVAL_BANK), 0), 0))]
  for (v in c("TVAL_RET", "TVAL_OTH", "TEQ_BUS", "TEQ_RENT")) if (!v %in% names(p)) p[, (v) := 0]
  p[, ret_i := fifelse(pa_i, 0, pmax(fcoalesce(as.numeric(TVAL_RET), 0), 0))]
  p[, oth_i := fifelse(pa_i, 0, pmax(fcoalesce(as.numeric(TVAL_OTH), 0), 0) + pmax(fcoalesce(as.numeric(TEQ_BUS), 0), 0) + pmax(fcoalesce(as.numeric(TEQ_RENT), 0), 0))]
  p[, `:=`(inc_i = fcoalesce(as.numeric(TPTOTINC), 0), earn_i = fcoalesce(as.numeric(TPEARN), 0))]
  cv <- p[cov == TRUE]; cv[, owner := fcoalesce(as.integer(ESNAP_OWN), pnum)]; cv[, id := paste(y, SSUID, owner)]; setorder(cv, id, pnum)
  u <- cv[, c(list(SSUID = SSUID[1], owner = owner[1], state_1 = TEHC_ST[1], w_first = WPFINWGT[1]), eval(agg)), by = id]
  u <- merge(u, p[, .(SSUID, owner = pnum, state_own = TEHC_ST, w_owner = WPFINWGT)], by = c("SSUID", "owner"), all.x = TRUE)
  u[, `:=`(state = fcoalesce(as.integer(state_own), as.integer(state_1)), w = fcoalesce(w_owner, w_first))]
  u <- finish(u, fy); u <- merge(u, cv[cv[, .I[1L], by = id]$V1, c("id", VV), with = FALSE], by = "id")
  u <- merge(u, count_veh2(u, cv[, .(id, pnum)]), by = "id", all.x = TRUE)
  u <- merge(u, setnames(count_veh2(u, cv[, .(id, pnum)], "excess_each"), "veh_c", "veh_fed"), by = "id", all.x = TRUE)
  p[, id := paste(y, SSUID, ERESIDENCEID)]; setorder(p, id, pnum)
  h <- p[, c(list(state = as.integer(TEHC_ST[1]), w = WPFINWGT[1]), eval(agg)), by = id]
  h <- finish(h, fy); h <- merge(h, p[p[, .I[1L], by = id]$V1, c("id", VV), with = FALSE], by = "id")
  h <- merge(h, count_veh2(h, NULL), by = "id", all.x = TRUE)
  h <- merge(h, setnames(count_veh2(h, NULL, "excess_each"), "veh_c", "veh_fed"), by = "id", all.x = TRUE)
  # household (address) totals attached to each unit, for variants that count everyone at the address
  cv[, hid := paste(y, SSUID, ERESIDENCEID)]
  u <- merge(u, unique(cv[, .(id, hid)], by = "id"), by = "id")
  u <- merge(u, h[, .(hid = id, h_n = n, h_fin = fin, h_fin_all = fin_all, h_veh_fed = fcoalesce(veh_fed, 0), h_inc = inc)], by = "hid", all.x = TRUE)
  keep <- c("id", "state", "state_name", "regime", "w", "n", "n_cov", "eod", "eld", "dis", "kids", "has_child", "n_adult", "pa_all", "pure_pa", "ssi", "tanf", "ss", "inc", "earn", "pov", "gross_pct", "net_pct", "inc_ok",
            "lim_own", "lim23", "fin", "fin_doc", "fin_all", "bank", "ret", "oth", "veh_c", "veh_fed", "snap_amt", "THVAL_VEH", "TVEH_NUM")
  for (d in list(u, h)) d[, `:=`(veh_c = fcoalesce(veh_c, 0), veh_fed = fcoalesce(veh_fed, 0), dec = y)]
  list(u = u[, c(keep, "dec", "h_n", "h_fin", "h_fin_all", "h_veh_fed", "h_inc"), with = FALSE], h = h[, c(keep, "dec"), with = FALSE])
}
res <- c(list(build(readRDS(a[2]), 2019L)), lapply(2022:2024, function(y) build(readRDS(file.path(a[1], sprintf("sipp_dec_%d.rds", y))), y)))
U <- rbindlist(lapply(res, `[[`, "u")); H <- rbindlist(lapply(res, `[[`, "h"))
saveRDS(list(U = U, H = H), a[4])
print(U[, .(units = .N, wt_m = round(sum(w) / 1e6, 2), exposed = sum(!pa_all), inc_ok_exposed = sum(!pa_all & inc_ok)), by = .(dec, regime)][order(dec, regime)])
