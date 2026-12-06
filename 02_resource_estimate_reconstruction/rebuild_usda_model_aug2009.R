# Rebuild of USDA's resource model on the August 2009 SIPP (2008 panel, wave 4), the survey behind the 2019 RIA's equation.
# Same steps as the December 2019 rebuild (state_estimates_check.R, lines 6-192): SNAP units, eligibility, participant selection matched to QC totals,
# a logistic equation for resources over the limit fit on selected units in BBCE states, applied to QC households.
# What changes: the survey (2008 panel variables, built by usda_sipp2008_prep.R), August 2009 policy (FY2009), the QC months the selection
# matches (April-September 2009, after the ARRA benefit increase), the BBCE states and limits (FY2009, from bbce_income.csv and bbce_asset.csv),
# the federal asset limits ($2,000; $3,000 with an elderly or disabled member), and the 2009 guide's 12 selection controls (no noncitizen control).
# Kept as in the December 2019 rebuild, so that differences come from the survey: the unit-formation rule, the countable-asset definition
# (bank accounts, bonds, stocks and funds, other investments; not retirement accounts or real estate), state vehicle rules, and the equation's form.
# Approximations: FY2009 utility allowances are the FY2020 values times 0.88 (CPI fuels and utilities, 2009 against 2019); Alaska and Hawaii
# deductions and allotments are scaled from the 48-state values with FY2020 ratios; child support paid and the student rule are not modeled.
# The equation is applied to FY2016 QC, to compare with the 2019 RIA (households 4.1, people 3.8, benefits 3.9, children 3.4, elderly 5.8,
# disabled 1.3, earnings 3.9, no children 4.6), and to FY2023 QC, to compare with the December 2019 rebuild.
# Usage: Rscript rebuild_usda_model_aug2009.R <sipp_aug_2009.rds> <state_vehicle_rules.csv> <usda_common.R> <qc_pub_fy2009.dta> <qc_pub_fy2016.dta> <qc_pub_fy2023.csv> <bbce_income.csv> <bbce_asset.csv>
suppressPackageStartupMessages(library(data.table)); set.seed(20261122)
a <- commandArgs(TRUE); source(a[3]); options(width = 220)
num <- function(x) fcoalesce(as.numeric(x), 0)
nz <- function(x, bad) { x <- as.integer(x); x[x %in% bad | x <= 0] <- NA_integer_; x }
# ---------------- August 2009 policy (FY2009)
FP <- c(10400, 3600, 13000, 4500, 11960, 4140)                      # 2008 HHS guidelines, used for FY2009 SNAP: base, per person; AK; HI
povm <- function(n, st) { k <- fifelse(st == 2L, 3L, fifelse(st == 15L, 5L, 1L)); ceiling((FP[k] + FP[k + 1L] * (n - 1)) / 12) }
SD09 <- c(144, 144, 144, 147, 172, 197)                             # FY2009 standard deduction, 48 states and DC
stdd <- function(n, st) { i <- pmin(pmax(n, 1), 6); fifelse(st == 2L, round(SD09 * c(286, 286, 286, 286, 286, 300) / c(167, 167, 167, 178, 209, 240))[i],
  fifelse(st == 15L, round(SD09 * c(236, 236, 236, 236, 240, 275) / c(167, 167, 167, 178, 209, 240))[i], SD09[i])) }
MB09 <- c(200, 367, 526, 668, 793, 952, 1052, 1202, 150)             # maximum allotments April-September 2009 (ARRA), 48 states and DC
MAXB <- list(us = MB09, ak = round(MB09 * c(238, 437, 627, 796, 945, 1134, 1254, 1433, 179) / c(194, 355, 509, 646, 768, 921, 1018, 1164, 146)),
             hi = round(MB09 * c(356, 654, 936, 1189, 1412, 1695, 1873, 2141, 268) / c(194, 355, 509, 646, 768, 921, 1018, 1164, 146)))
maxben <- function(n, st) { f <- function(m) fifelse(n <= 8, m[pmin(n, 8)], m[8] + m[9] * (n - 8)); fifelse(st == 2L, f(MAXB$ak), fifelse(st == 15L, f(MAXB$hi), f(MAXB$us))) }
SUA20 <- c("1"=384,"2"=401,"5"=286,"6"=432,"8"=485,"9"=736,"10"=434,"11"=327,"12"=361,"13"=378,"16"=344,"17"=478,"18"=419,"19"=485,"20"=364,"21"=328,"22"=350,"23"=782,"24"=404,
         "25"=646,"26"=518,"27"=490,"28"=286,"29"=394,"30"=546,"31"=490,"32"=280,"33"=718,"34"=548,"35"=340,"36"=743,"38"=611,"39"=548,"40"=355,"41"=444,"42"=594,"44"=636,
         "45"=298,"46"=750,"48"=355,"49"=364,"50"=822,"53"=437,"54"=412,"55"=456,"56"=397,"4"=289,"15"=233,"37"=434,"47"=317,"51"=303)
sua <- function(n, st) round(0.88 * fcoalesce(unname(SUA20[as.character(st)]), 430))
LIM09 <- c(2000, 3000)
# FY2009 BBCE: gross income limit (% of poverty) and asset limit by state, from bbce_income.csv and bbce_asset.csv (fiscal-year columns; blank = no BBCE; 0 = no asset test)
fipsn <- setNames(as.integer(names(fips)), fips)
rd <- function(f, yr) { x <- fread(f, header = TRUE); x <- x[, .(state_name, v = suppressWarnings(as.numeric(get(yr))))]; x[, st := fipsn[state_name]]; x[!is.na(st) & !is.na(v), setNames(v, st)] }
G09 <- rd(a[7], "2009"); A09 <- rd(a[8], "2009"); A09 <- A09[A09 > 0]
BB09 <- as.integer(names(G09))
cat(sprintf("FY2009 BBCE states (%d): %s. Asset limits under BBCE: %s.\n", length(BB09), paste(sort(BB09), collapse = " "), paste(sprintf("%s $%s", names(A09), A09), collapse = "; ")))
# ---------------- people (2008 panel, August 2009)
p <- as.data.table(readRDS(a[1]))[WPFINWGT > 0]
p[, `:=`(w0 = WPFINWGT / 1e4, pnum = as.integer(EPPPNUM), hid = paste(SSUID, SHHADID), st = as.integer(TFIPSST), age = as.integer(TAGE))]
p[, `:=`(snap = RCUTYP27 %in% 1, ssi_i = RCUTYP03 %in% 1 | RCUTYP04 %in% 1, tanf_i = RCUTYP20 %in% 1, eld_i = age >= 60, inc_i = num(TPTOTINC), earn_i = num(TPEARN))]
p[, pa_i := ssi_i | tanf_i]; p[, dis_i := !eld_i & (ssi_i | ERESNSS1 %in% 2 | ERESNSS2 %in% 2)]; p[, eod_i := eld_i | dis_i]
AV <- c("TIAJTA", "TIAITA", "TALJCHA", "TALICHA", "TIMJA", "TIMIA", "TALSBV", "TSMJV", "TSMIV", "TOAEQ")     # joint amounts are already split between spouses
if (Sys.getenv("ASSETDEF") == "guide2009") AV <- c("TIAJTA", "TIAITA", "TSMJV", "TSMIV")   # 2009 guide VII.B.3 lists interest-earning accounts (savings, money market, CDs, interest checking) and stocks and funds
p[, doc_i := fifelse(pa_i, 0, rowSums(pmax(as.matrix(.SD), 0), na.rm = TRUE)), .SDcols = AV]
p[, `:=`(med_i = fifelse(eod_i, (num(TMDPAY) + num(THIPAY)) / 12, 0), csp_i = 0, ss_i = RCUTYP01 %in% 1)]
p[, `:=`(sp = nz(EPNSPOUS, 9999), p1 = nz(EPNMOM, 9999), p2 = nz(EPNDAD, 9999), fam = as.integer(RFID), famref = as.integer(EFREFPER), href = as.integer(EHREFPER))]
p[is.na(p1) & is.na(p2), p1 := nz(EPNGUARD, 9999)]
p[, partner := { x <- pnum[ERRP == 10]; if (length(x)) x[1] else NA_integer_ }, by = hid]       # ERRP 10: unmarried partner of the household reference person
p[, co := NA_integer_]; p[ERRP == 10, co := href]; p[pnum == href & !is.na(partner), co := partner]
p[, care_i := fifelse(pnum == href, num(TCARECST), 0)]                                            # household child or adult care cost, assigned to the reference person's unit
p[, `:=`(TVEH1VAL = TCARVAL1, TVEH2VAL = TCARVAL2, TVEH3VAL = TCARVAL3, TVEH1DEBTVAL = TA1AMT, TVEH2DEBTVAL = TA2AMT, TVEH3DEBTVAL = TA3AMT,
         EVEH1USE = EA1USE, EVEH2USE = EA2USE, EVEH3USE = EA3USE, EVEH1OWNER1 = EA1OWN1, EVEH1OWNER2 = EA1OWN2, EVEH1OWNER3 = NA_integer_,
         EVEH2OWNER1 = EA2OWN1, EVEH2OWNER2 = EA2OWN2, EVEH2OWNER3 = NA_integer_, EVEH3OWNER1 = EA3OWN1, EVEH3OWNER2 = EA3OWN2, EVEH3OWNER3 = NA_integer_,
         TVEH_NUM = pmin(num(EAUTONUM), 3), THVAL_VEH = num(TCARVAL1) + num(TCARVAL2) + num(TCARVAL3))]
p[, hh_n := .N, by = hid]; p[, lowinc := sum(inc_i) / povm(.N, st[1]) <= 2.5, by = hid]; p[, u := runif(.N)]
form_units <- function(pnum, age, fam, famref, sp, co, p1, p2, earn, lowinc, u) {            # as in state_estimates_check.R
  n <- length(pnum); unit <- famref; bad <- is.na(unit) | !(unit %in% pnum); if (any(bad)) unit[bad] <- ave(pnum, fam, FUN = min)[bad]
  if (n == 1L) return(unit)
  home <- unit; idx <- function(x) match(x, pnum)
  kids <- function(unit, i, old) { k <- which((p1 %in% pnum[i] | p2 %in% pnum[i]) & unit == old & age < 22); if (length(k)) { unit[k] <- unit[i]; for (j in k) unit <- kids(unit, j, old) }; unit }
  if (lowinc[1]) for (i in order(pnum)) {
    if (age[i] < 22 || pnum[i] == unit[i] || unit[i] != home[i]) next
    h <- idx(unit[i]); if (is.na(h) || (!is.na(sp[i]) && sp[i] == pnum[h])) next
    par <- c(pnum[h], sp[h]); par <- par[!is.na(par)]
    rate <- if (p1[i] %in% par || p2[i] %in% par) { if (age[i] <= 25) .65 else if (age[i] <= 40) { if (earn[i] > 0) .90 else .75 } else 1 }
            else if (pnum[i] %in% c(p1[h], p2[h])) 1 else if (!is.na(sp[i]) || !is.na(co[i])) 1 else if (earn[i] > 0) 1 else .80
    if (u[i] <= rate) { old <- unit[i]; unit[i] <- pnum[i]; unit <- kids(unit, i, old)
      s <- idx(sp[i]); if (!is.na(s) && unit[s] == old && pnum[s] != old) { unit[s] <- pnum[i]; unit <- kids(unit, s, old) } }
  }
  for (i in which(!is.na(co))) { j <- idx(co[i]); if (is.na(j) || unit[i] == unit[j] || pnum[i] > pnum[j]) next
    oth <- function(k) any(unit == unit[k] & age >= 22 & seq_len(n) != k); oi <- oth(i); oj <- oth(j)
    if (!oj) unit[unit == unit[j]] <- unit[i] else if (!oi) unit[unit == unit[i]] <- unit[j] }
  unit
}
setorder(p, hid, pnum)
p[, unit := form_units(pnum, age, fam, famref, sp, co, p1, p2, earn_i, lowinc, u), by = hid]
p[, uid := paste(hid, unit)]; m <- p
U <- m[, .(hid = hid[1], st = st[1], n = .N, hh_n = hh_n[1], n_eld = sum(eld_i), n_ed = sum(eod_i), k04 = sum(age < 5), k517 = sum(age >= 5 & age < 18), kids = sum(age < 18), n_adult = sum(age >= 18),
           n_16plus = sum(age >= 16), n_emp_stu = sum(RMESR %in% 1:5 | (RENROLL %in% 1 & age >= 16)), eod = any(eod_i), eld = any(eld_i), dis = any(dis_i), ssi = any(ssi_i), tanf = any(tanf_i),
           ss = any(ss_i), pure_pa = all(pa_i), noncit = any(ECITIZEN %in% 2), inc = max(0, sum(inc_i)), earn = max(0, sum(earn_i)), fin = sum(doc_i), med = sum(med_i), csp = sum(csp_i),
           care = sum(care_i), rpt = any(snap), n_rpt = sum(snap), w = w0[1], rent = num(THOMEAMT[1]), util = num(TUTILS[1]) > 0 | any(EEGYAST %in% 1)), by = .(id = uid)]
U[, has_child := kids > 0]; U[, state_name := fips[sprintf("%02d", st)]]
vr <- fread(a[2], header = TRUE); vr[, adult_cap := fcoalesce(as.numeric(adult_cap), Inf)]
U <- merge(U, vr[, .(state_name, veh_rule, adult_cap)], by = "state_name", all.x = TRUE); U[is.na(veh_rule), `:=`(veh_rule = "excess_each", adult_cap = Inf)]
U <- merge(U, m[m[, .I[1L], by = uid]$V1, c("uid", VV), with = FALSE], by.x = "id", by.y = "uid")
U <- merge(U, count_veh(U, m[, .(id = uid, pnum)]), by = "id", all.x = TRUE); U[, veh_c := fcoalesce(veh_c, 0)]
# ---------------- eligibility, August 2009
U[, pov := povm(n, st)]; U[, share := n / hh_n]
U[, shelter := share * (rent + fifelse(util, sua(n, st), 0))]
U[, net0 := pmax(0, inc - stdd(n, st) - 0.2 * earn - care - fifelse(eod, pmax(0, med - 35), 0) - csp)]
U[, xs := pmax(0, shelter - 0.5 * net0)]; U[eod == FALSE, xs := pmin(xs, fifelse(st == 2L, 712, fifelse(st == 15L, 601, 446)))]
U[, net := pmax(0, net0 - xs)]; U[, `:=`(gross_pct = 100 * inc / pov, net_pct = 100 * net / pov, earn_pct = 100 * earn / pov, mb = maxben(n, st))]
U[, ben := pmax(0, floor(mb - 0.3 * net))]; U[n <= 2, ben := pmax(ben, fifelse(st == 2L, 17, fifelse(st == 15L, 25, 14)))]
U[, lim := fifelse(eod, LIM09[2], LIM09[1])]; U[, fed_inc := fifelse(eod, net_pct <= 100, gross_pct <= 130 & net_pct <= 100)]; U[, fed_ast := fin + veh_c <= lim]
U[, bbce := st %in% BB09]; U[, bb_g := fifelse(bbce, fifelse(eod, pmax(unname(G09[as.character(st)]), 200), unname(G09[as.character(st)])), NA_real_)]
U[, bb_al := fcoalesce(unname(A09[as.character(st)]), Inf)]
U[, bb_ok := bbce & gross_pct <= bb_g & fin + fifelse(st == 48L, veh_c, 0) <= bb_al]
U[, elig := (pure_pa | bb_ok | (fed_inc & fed_ast)) & (ben > 0) & st <= 56]
E <- U[elig == TRUE]
cat(sprintf("People %.1fM; reporting SNAP %.1fM. SNAP units formed: %.1fM; units with a member reporting SNAP %.1fM, of which simulated eligible %.1fM (%.0f%%).\n",
  p[, sum(w0)] / 1e6, p[snap == TRUE, sum(w0)] / 1e6, U[, sum(w)] / 1e6, U[rpt == TRUE, sum(w)] / 1e6, E[rpt == TRUE, sum(w)] / 1e6, 100 * E[rpt == TRUE, sum(w)] / U[rpt == TRUE, sum(w)]))
cat(sprintf("Simulated eligible units: %.1fM (people %.1fM). Reporting %.1fM, not reporting %.1fM.\n", E[, sum(w)] / 1e6, E[, sum(w * n)] / 1e6, E[rpt == TRUE, sum(w)] / 1e6, E[rpt == FALSE, sum(w)] / 1e6))
# ---------------- selection: QC targets, April-September 2009 (after the ARRA increase), 2009 guide's 12 controls
QV <- c("YRMONTH", "STATE", "FYWGT", "FSUSIZE", "FSNELDER", "FSNK0T4", "FSNK5T17", "FSNDIS", "FSNONCIT", "FSBEN", "BENMAX", "FSGRINC", "FSEARN", "FSSSI", "FSTANF", "FSSLTDED",
        "FSNKID", "FSNETINC", "FSSOCSEC", "PURE_PA", "NETSCRN", "GROSSCRN")
rdta <- function(f, cols) { nm <- names(haven::read_dta(f, n_max = 0)); x <- haven::read_dta(f, col_select = tidyselect::all_of(nm[toupper(nm) %in% cols]))
  names(x) <- toupper(names(x)); x <- as.data.table(x); x[, (names(x)) := lapply(.SD, function(v) as.numeric(v))]; x }
qc <- rdta(a[4], QV)[STATE <= 56]
T09 <- 2 * qc[YRMONTH %in% 200904:200909, sum(FYWGT)]               # monthly average, April-September 2009 (each month's weights sum to its caseload / 12)
qc <- qc[YRMONTH %in% 200904:200909]; qc[, wq := FYWGT * T09 / sum(FYWGT)]; qc[, pov := povm(FSUSIZE, as.integer(STATE))]
cat(sprintf("Selection targets: FY2009 QC, April-September 2009, %d cases, %.1fM units a month.\n", nrow(qc), T09 / 1e6))
bn <- function(x, br, lb) as.character(cut(x, br, labels = lb))
ctl <- function(size, ne, k04, k517, dis, nc, br, gp, ep, ssi, tanf, sh, st) data.table(size = pmin(size, 6), ne = pmin(ne, 2), k04 = pmin(k04, 3), k517 = pmin(k517, 2), dis = dis, nc = nc,
  br = bn(br, c(-Inf, .2, .4, .6, .8, .995, Inf), c("1-20", "21-40", "41-60", "61-80", "81-99", "max")), gp = bn(gp, c(-Inf, 50, 100, 130, Inf), c("0-50", "51-100", "101-130", "131+")),
  ep = bn(ep, c(-Inf, 0, 50, 100, Inf), c("0", "1-50", "51-100", "101+")), ssi = ssi, tanf = tanf, sh = sh, st = st)
CQ <- qc[, ctl(FSUSIZE, FSNELDER, FSNK0T4, FSNK5T17, FSNDIS > 0, fcoalesce(FSNONCIT, 0) > 0, FSBEN / BENMAX, 100 * FSGRINC / pov, 100 * FSEARN / pov, FSSSI > 0, FSTANF > 0,
              fcoalesce(as.numeric(FSSLTDED), 0) > 0, as.integer(STATE))]; CQ[, w := qc$wq]
ctlE <- function(E) E[, ctl(n, n_eld, k04, k517, dis, noncit, ben / mb, gross_pct, earn_pct, ssi, tanf, xs > 0, st)]
VARS <- setdiff(names(CQ), c("w", "nc", "st"))                       # 2009 guide: 12 controls, no noncitizen; national model, no state raking
TG <- lapply(VARS, function(v) CQ[, .(target = sum(w)), by = c(v)])
select <- function(E) {
  C <- cbind(ctlE(E), w = E$w, rid = seq_len(nrow(E)))
  S <- rbind(cbind(CQ[, c(VARS, "w"), with = FALSE], y = 1), cbind(C[, c(VARS, "w"), with = FALSE], y = 0)); S[, w := w / mean(w)]
  f <- suppressWarnings(glm(y ~ factor(size) + factor(ne) + factor(k04) + factor(k517) + dis + br + gp + ep + ssi + tanf + sh, data = S, weights = w, family = quasibinomial()))
  C[, p := pmin(1, exp(predict(f, newdata = C)))]
  for (it in 1:10) for (j in seq_along(VARS)) { v <- VARS[j]
    cur <- C[, .(cur = sum(w * p)), by = c(v)]; r <- merge(cur, TG[[j]], by = v, all.x = TRUE)[, f := fifelse(cur > 0 & !is.na(target), target / cur, 1)]
    C <- merge(C, r[, c(v, "f"), with = FALSE], by = v, sort = FALSE); C[, p := pmin(1, p * f)][, f := NULL] }
  setorder(C, rid); C$p
}
E[, p := select(E)]; E[, ws := w * p]
cat(sprintf("Selected participants: %.1fM units (QC %.1fM), %.1fM people. Did not report SNAP: %.0f%% of selected units. Mean probability: reporters %.2f, non-reporters %.2f.\n",
  E[, sum(ws)] / 1e6, T09 / 1e6, E[, sum(ws * n)] / 1e6, 100 * E[, sum(ws[!rpt]) / sum(ws)], E[rpt == TRUE, weighted.mean(p, w)], E[rpt == FALSE, weighted.mean(p, w)]))
CS <- cbind(ctlE(E), w = E$ws)
cat("Selected against QC, percent difference by category:\n")
for (j in seq_along(VARS)) { v <- VARS[j]; x <- merge(CS[, .(sel = sum(w)), by = c(v)], TG[[j]], by = v, all = TRUE)[order(get(v))]
  cat("  ", paste(sprintf("%s %s %+.0f%%", v, x[[v]], 100 * (fcoalesce(x$sel, 0) / x$target - 1)), collapse = "; "), "\n") }
# ---------------- the equation's sample: FY2009 BBCE states, federal income tests passed, not pure PA
Q <- E[bbce & !pure_pa & fed_inc]
ovr <- function(d, wt) 100 * weighted.mean(d$fin + d$veh_c > d$lim, wt)
cat(sprintf("\nEquation sample: eligible %.1fM (reporting %.1fM, not reporting %.1fM); selected %.1fM, %.1f%% of them did not report SNAP. Reporters selected %.0f%%, non-reporters selected %.0f%%.\n",
  Q[, sum(w)] / 1e6, Q[rpt == TRUE, sum(w)] / 1e6, Q[rpt == FALSE, sum(w)] / 1e6, Q[, sum(ws)] / 1e6, 100 * Q[, sum(ws[!rpt]) / sum(ws)], 100 * Q[rpt == TRUE, sum(ws) / sum(w)], 100 * Q[rpt == FALSE, sum(ws) / sum(w)]))
cat(sprintf("Over the federal limit ($2,000 / $3,000): reporting units %.1f%%, eligible non-reporting units %.1f%% (selected weight %.1f%%), selected sample %.1f%%. Survey cases: %d reporting, %d not.\n",
  ovr(Q[rpt == TRUE], Q[rpt == TRUE]$w), ovr(Q[rpt == FALSE], Q[rpt == FALSE]$w), ovr(Q[rpt == FALSE], Q[rpt == FALSE]$ws), ovr(Q, Q$ws), Q[rpt == TRUE, .N], Q[rpt == FALSE, .N]))
# ---------------- QC files the equation is applied to
feat <- function(n, child, eld, dis, earn, ss, ssi, tanf, gp) data.table(size_b = factor(pmin(n, 5), levels = 1:5), child = child, eld = eld, dis = dis, earn = earn, ss = ss, ssi = ssi, tanf = tanf,
  inc_b = cut(gp, c(-Inf, 0, 50, 100, Inf), labels = c("0", "1-50", "51-100", "101+")))
FORM0 <- y ~ size_b + child + eld + dis + earn + ss + ssi + tanf + inc_b
G16 <- c(6, 10, 11, 12, 15, 24, 25, 26, 30, 32, 37, 38, 53, 55, 4, 9, 23, 33, 34, 41, 44, 50, 17, 27, 35, 48, 19, 42, 36, 1, 8, 13, 16, 21, 28, 31, 39, 40, 45, 54)   # FY2016 BBCE states, as in apply_2019_ria_equation.R
q16 <- rdta(a[5], QV)[STATE <= 56]
q16[, eod := FSNELDER > 0 | FSNDIS > 0]; q16[, inc_ok := fifelse(eod, fcoalesce(FSNETINC, 0) <= NETSCRN, FSGRINC <= GROSSCRN & fcoalesce(FSNETINC, 0) <= NETSCRN)]
q16[, gross_pct := 100 * FSGRINC / (GROSSCRN / 1.3)]; q16[, exposed := (STATE %in% G16 & PURE_PA != 1 & inc_ok) %in% TRUE]
qcols <- c("STATE", "STATENAME", "FYWGT", "FSUSIZE", "FSNKID", "FSNELDER", "FSNDIS", "FSEARN", "FSSSI", "FSTANF", "FSSOCSEC", "FSGRINC", "FSNETINC", "FSBEN", "PURE_PA")
q23 <- fread(a[6], select = qcols, showProgress = FALSE); FP23 <- c(13590, 4720, 16990, 5900, 15630, 5430)
q23[, k := fifelse(STATE == 2L, 3L, fifelse(STATE == 15L, 5L, 1L))]; q23[, pov := ceiling((FP23[k] + FP23[k + 1L] * (FSUSIZE - 1)) / 12)]
q23[, `:=`(eod = FSNELDER > 0 | FSNDIS > 0, gross_pct = 100 * FSGRINC / pov, net_pct = 100 * fcoalesce(as.numeric(FSNETINC), 0) / pov)]
q23[, inc_ok := fifelse(eod, net_pct <= 100, gross_pct <= 130 & net_pct <= 100)]; q23[, exposed := (!(STATE %in% c(2, 5, 20, 28, 29, 46, 47, 49, 56)) & STATE <= 56 & PURE_PA != 1 & inc_ok) %in% TRUE]
mkapp <- function(q) list(q = q, FQ = q[, feat(FSUSIZE, FSNKID > 0, FSNELDER > 0, FSNDIS > 0 & FSNELDER == 0, FSEARN > 0, FSSOCSEC > 0, FSSSI > 0, FSTANF > 0, gross_pct)],
  tot = q[, .(hh = sum(FYWGT), pers = sum(FYWGT * FSUSIZE), ben = sum(FYWGT * FSBEN))])
APP <- list(fy2016 = mkapp(q16), fy2023 = mkapp(q23))
groups <- list(children = quote(FSNKID > 0), elderly = quote(FSNELDER > 0), disabled = quote(FSNDIS > 0), earnings = quote(FSEARN > 0), nochild = quote(FSNKID == 0))
fitw <- function(d, wt) { X <- d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)]; set(X, j = "y", value = as.numeric(d$fin + d$veh_c > d$lim)); set(X, j = "w", value = wt / mean(wt))
  suppressWarnings(glm(FORM0, data = X[w > 0], weights = w, family = quasibinomial())) }
summ <- function(mdl, ap) { q <- ap$q; pp <- numeric(nrow(q)); pp[q$exposed] <- predict(mdl, newdata = ap$FQ[q$exposed], type = "response"); q[, p := pp]
  g <- sapply(groups, function(e) q[eval(e), 100 * sum(FYWGT * p) / sum(FYWGT)])
  c(hh = q[, 100 * sum(FYWGT * p)] / ap$tot$hh, pers = q[, 100 * sum(FYWGT * p * FSUSIZE)] / ap$tot$pers, ben = q[, 100 * sum(FYWGT * p * FSBEN)] / ap$tot$ben, g, avg_ben = q[, sum(FYWGT * p * FSBEN) / sum(FYWGT * p)]) }
mixr <- function(m, d = Q) { k <- m / (1 - m) * d[rpt == TRUE, sum(w)] / d[rpt == FALSE, sum(ws)]; fifelse(d$rpt, d$w, d$ws * k) }
RIA19 <- c(hh = 4.1, pers = 3.8, ben = 3.9, children = 3.4, elderly = 5.8, disabled = 1.3, earnings = 3.9, nochild = 4.6)
row <- function(lab, wt) { mdl <- fitw(Q, wt); v16 <- summ(mdl, APP$fy2016); v23 <- summ(mdl, APP$fy2023)
  data.table(sample = lab, nonrep = round(100 * sum(wt[!Q$rpt]) / sum(wt), 1), t(round(v16[1:8], 1)), gap16 = round(mean(abs(v16[1:8] - RIA19)), 2), fy2023_hh = round(v23[["hh"]], 1), fy2023_pers = round(v23[["pers"]], 1)) }
R <- rbind(row("reporters only", fifelse(Q$rpt, Q$w, 0)), row("reporters + 23% non-reporters", mixr(0.23)),
           row("every reporter + the non-reporters the model picks (D1)", fifelse(Q$rpt, Q$w, Q$ws)), row("model as documented (selection weights)", Q$ws),
           row("all eligible units at survey weight", Q$w))
hh16 <- function(m) summ(fitw(Q, mixr(m)), APP$fy2016)[["hh"]]
s41 <- tryCatch(uniroot(function(m) hh16(m) - 4.1, c(0.001, 0.95), tol = 1e-4)$root, error = function(e) NA_real_)
if (!is.na(s41)) R <- rbind(R, row(sprintf("share that gives 4.1%% on FY2016 (%.1f%% non-reporters)", 100 * s41), mixr(s41)))
for (m in as.numeric(strsplit(Sys.getenv("EXTRA_SHARES"), ",")[[1]])) if (!is.na(m)) R <- rbind(R, row(sprintf("reporters + %.0f%% non-reporters", 100 * m), mixr(m)))   # optional fixed shares for decompositions
cat("\nEquation fit on August 2009 SIPP, applied to FY2016 QC (BBCE states, not pure PA, income-eligible). 2019 RIA, FY2016: households 4.1, people 3.8, benefits 3.9, children 3.4,\n")
cat("elderly 5.8, disabled 1.3, earnings 3.9, no children 4.6. gap16 = mean absolute gap from those eight. fy2023_* = the same equation applied to FY2023 QC (compare the December 2019 rebuild).\n")
print(R)
cat(sprintf("\nShare of non-reporters that reproduces the 2019 RIA's 4.1%%: %s\n", if (is.na(s41)) "none in 0-95%" else sprintf("%.1f%%", 100 * s41)))
saveRDS(list(E = E, Q = Q, R = R), if (Sys.getenv("ASSETDEF") == "guide2009") "data/rebuild_2009_guide2009.rds" else "data/rebuild_2009.rds")
