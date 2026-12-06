# Rebuilds the Department's microsimulation model (2020 MATH SIPP+) from its public documentation on the December 2019 SIPP:
# SNAP units, eligibility, participants selected from all eligible units and adjusted toward the FY2020 QC caseload, and a
# resource equation fit on the selected units in BBCE states and applied to FY2023 QC. Produces Table C3, row 4 (12.9 percent,
# with 66 percent non-reporters) and the footnote that describes it.
# Usage: cd 02_resource_estimate_reconstruction; mkdir data usda; Rscript rebuild_usda_model_dec2019.R sipp_dec_2019_rb.rds
#   inputs/state_vehicle_rules.csv usda_common.R qc_pub_fy2020.csv qc_pub_fy2023.csv qc_pub_fy2019.csv
#   inputs/ria_2026_text_conversion.txt <bootstrap draws>
# Reads: sipp_dec_2019_rb.rds (from 00_data_prep/sipp/usda_rb_extract.R), the QC files (CSV), usda_common.R, and the RIA text
#   (its Appendix C state table).
# Writes: usda/rebuild.rds; prints to the console, saved as outputs/rebuild_usda_model_dec2019_output.txt.
# Note: not rebuilt: simulated SSI and TANF, state weights, noncitizen and time-limit exclusions, the 2023 SIPP patch files.
suppressPackageStartupMessages(library(data.table)); set.seed(20261122)
a <- commandArgs(TRUE); source(a[3]); REPS <- as.integer(a[8])
OPT <- if (length(a) >= 9) strsplit(a[9], ",")[[1]] else c("ssfix", "medfull", "national")   # documented steps that can be switched off for comparison
num <- function(x) fcoalesce(as.numeric(x), 0)
FP <- c(12490, 4420, 15600, 5530, 14380, 5080)                       # 2019 HHS guidelines (FY2020): base, per person; AK; HI
povm <- function(n, st) { k <- fifelse(st == 2L, 3L, fifelse(st == 15L, 5L, 1L)); ceiling((FP[k] + FP[k + 1L] * (n - 1)) / 12) }
stdd <- function(n, st) { i <- pmin(pmax(n, 1), 6); fifelse(st == 2L, c(286, 286, 286, 286, 286, 300)[i], fifelse(st == 15L, c(236, 236, 236, 236, 240, 275)[i], c(167, 167, 167, 178, 209, 240)[i])) }
MAXB <- list(us = c(194, 355, 509, 646, 768, 921, 1018, 1164, 146), ak = c(238, 437, 627, 796, 945, 1134, 1254, 1433, 179), hi = c(356, 654, 936, 1189, 1412, 1695, 1873, 2141, 268))
maxben <- function(n, st) { f <- function(m) fifelse(n <= 8, m[pmin(n, 8)], m[8] + m[9] * (n - 8)); fifelse(st == 2L, f(MAXB$ak), fifelse(st == 15L, f(MAXB$hi), f(MAXB$us))) }
# heating and cooling standard utility allowances, working paper Tables VIII.6a and VIII.6b (New York is the weighted average of its three areas)
SUA <- c("1"=384,"2"=401,"5"=286,"6"=432,"8"=485,"9"=736,"10"=434,"11"=327,"12"=361,"13"=378,"16"=344,"17"=478,"18"=419,"19"=485,"20"=364,"21"=328,"22"=350,"23"=782,"24"=404,
         "25"=646,"26"=518,"27"=490,"28"=286,"29"=394,"30"=546,"31"=490,"32"=280,"33"=718,"34"=548,"35"=340,"36"=743,"38"=611,"39"=548,"40"=355,"41"=444,"42"=594,"44"=636,
         "45"=298,"46"=750,"48"=355,"49"=364,"50"=822,"53"=437,"54"=412,"55"=456,"56"=397)
SUA_SZ <- list("4" = c(289, 289, 289, 390), "15" = c(233, 254, 293, 364, 364, 428, 485), "37" = c(434, 482, 530, 578, 626), "47" = c(317, 328, 341, 353, 364, 376, 387, 399, 413, 423), "51" = c(303, 303, 303, 379))
sua <- function(n, st) { s <- as.character(st); out <- unname(SUA[s]); for (k in names(SUA_SZ)) { v <- SUA_SZ[[k]]; i <- s == k; out[i] <- v[pmin(n[i], length(v))] }; fcoalesce(out, 430) }
NONB <- c(2, 5, 20, 22, 28, 29, 46, 47, 49, 51, 56)                      # no BBCE in December 2019

# ---------------- people
p <- as.data.table(readRDS(a[1]))[RIN_UNIV %in% 1 & WPFINWGT > 0]
p[, pnum := as.integer(PNUM)]; p[, SSUID := if (inherits(SSUID, "integer64")) bit64::as.character.integer64(SSUID) else as.character(SSUID)]
p[, hid := paste(SSUID, ERESIDENCEID)]; p[, st := as.integer(TEHC_ST)]; p[, age := as.integer(TAGE_EHC)]
p[, `:=`(snap = RSNAP_MNYN %in% 1, ssi_i = RSSI_MNYN %in% 1, tanf_i = RTANF_MNYN %in% 1, eld_i = (age >= 60) %in% TRUE, inc_i = num(TPTOTINC), earn_i = num(TPEARN))]
# the guide (chapter II.2): SIPP income counts Medicare premiums twice for Social Security recipients; subtract them
if ("ssfix" %in% OPT) p[ESSSMNYN %in% 1, inc_i := inc_i - pmax(num(ESSPARTBKNOW), 0) - pmax(num(TSSPARTCAMT), 0) - pmax(num(TSSPARTDAMT), 0)]
p[, pa_i := ssi_i | tanf_i]; p[, dis_i := !eld_i & (ssi_i | ESSRSN2YN %in% 1)]; p[, eod_i := eld_i | dis_i]
p[, doc_i := fifelse(pa_i, 0, rowSums(pmax(as.matrix(.SD), 0), na.rm = TRUE)), .SDcols = c("TVAL_BANK", "TVAL_STMF", "TVAL_BOND", "TOINVVAL")]
p[, `:=`(med_i = fifelse(eod_i, (num(TMDPAY) + num(THIPAYC) + if ("medfull" %in% OPT) pmax(num(TOTCMDPAY), 0) + num(THIPAYS) else 0) / 12, 0), csp_i = num(TAMOUNTPAID) / 12, care_i = num(TPAYWK) * 4.33, ss_i = num(TSSSAMT) + num(TSSCAMT) > 0)]
p[, `:=`(sp = as.integer(EPNSPOUSE), co = as.integer(EPNCOHAB), p1 = as.integer(EPNPAR1), p2 = as.integer(EPNPAR2), fam = as.integer(RFAMNUM), famref = as.integer(RFAMREF))]
p[, kid6 := any(age < 6), by = hid]
p[, student := age %in% 19:49 & RENROLL %in% 1 & EEDFTPT %in% 1 & num(TMWKHRS) < 20 & !pa_i & !dis_i & !kid6]     # full-time students without an exemption
p[, hh_n := .N, by = hid]; p[, lowinc := sum(inc_i) / povm(.N, st[1]) <= 2.5, by = hid]; p[, u := runif(.N)]
form_units <- function(pnum, age, fam, famref, sp, co, p1, p2, earn, lowinc, u) {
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
  for (i in which(!is.na(co))) { j <- idx(co[i]); if (is.na(j) || unit[i] == unit[j] || pnum[i] > pnum[j]) next      # unmarried partners
    oth <- function(k) any(unit == unit[k] & age >= 22 & seq_len(n) != k); oi <- oth(i); oj <- oth(j)
    if (!oj) unit[unit == unit[j]] <- unit[i] else if (!oi) unit[unit == unit[i]] <- unit[j] }
  unit
}
setorder(p, hid, pnum)
p[, unit := form_units(pnum, age, fam, famref, sp, co, p1, p2, earn_i, lowinc, u), by = hid]
p[, uid := paste(hid, unit)]
m <- p[student == FALSE]
U <- m[, .(hid = hid[1], st = st[1], n = .N, hh_n = hh_n[1], n_eld = sum(eld_i), n_ed = sum(eod_i), k04 = sum(age < 5), k517 = sum(age >= 5 & age < 18), kids = sum(age < 18), n_adult = sum(age >= 18), n_16plus = sum(age >= 16),
               n_emp_stu = sum(RMESR %in% 1:5 | (RENROLL %in% 1 & age >= 16)), eod = any(eod_i), eld = any(eld_i), dis = any(dis_i), ssi = any(ssi_i), tanf = any(tanf_i), ss = any(ss_i),
               pure_pa = all(pa_i), noncit = any(ECITIZEN %in% 2), inc = max(0, sum(inc_i)), earn = max(0, sum(earn_i)), fin = sum(doc_i), med = sum(med_i), csp = sum(csp_i), care = sum(care_i),
               rpt = any(snap), n_rpt = sum(snap), w = WPFINWGT[1], rent = num(TRENTMORT[1]), util = (num(TUTILS[1]) > 0 | EUTILITIES[1] %in% 1 | EENERGY_ASST[1] %in% 1)), by = .(id = uid)]
U[, has_child := kids > 0]; U[, state_name := fips[sprintf("%02d", st)]]
vr <- fread(a[2], header = TRUE); vr[, adult_cap := fcoalesce(as.numeric(adult_cap), Inf)]
U <- merge(U, vr[, .(state_name, veh_rule, adult_cap)], by = "state_name", all.x = TRUE); U[is.na(veh_rule), `:=`(veh_rule = "excess_each", adult_cap = Inf)]
U <- merge(U, m[m[, .I[1L], by = uid]$V1, c("uid", VV), with = FALSE], by.x = "id", by.y = "uid")
U <- merge(U, count_veh(U, m[, .(id = uid, pnum)]), by = "id", all.x = TRUE); U[, veh_c := fcoalesce(veh_c, 0)]
# ---------------- eligibility
U[, pov := povm(n, st)]; U[, share := n / hh_n]
U[, shelter := share * (rent + fifelse(util, sua(n, st), 0))]
U[, net0 := pmax(0, inc - stdd(n, st) - 0.2 * earn - care - fifelse(eod & !("nomed" %in% OPT), pmax(0, med - 35), 0) - csp)]      # "nomed" is a diagnostic: no medical deduction
U[, xs := pmax(0, shelter - 0.5 * net0)]; U[eod == FALSE, xs := pmin(xs, fifelse(st == 2L, 908, fifelse(st == 15L, 766, 569)))]
U[, net := pmax(0, net0 - xs)]; U[, `:=`(gross_pct = 100 * inc / pov, net_pct = 100 * net / pov, earn_pct = 100 * earn / pov, mb = maxben(n, st))]
U[, ben := pmax(0, floor(mb - 0.3 * net))]; U[n <= 2, ben := pmax(ben, fifelse(st == 2L, 19, fifelse(st == 15L, 29, 16)))]
U[, lim := fifelse(eod, 3500, 2250)]; U[, fed_inc := fifelse(eod, net_pct <= 100, gross_pct <= 130 & net_pct <= 100)]; U[, fed_ast := fin + veh_c <= lim]
U[, all_ed := n_ed >= n]
bb <- function(st, eod, all_ed, kids, care, earn) {                    # BBCE gross limit, net test, asset limit: working paper Table VIII.2
  g <- rep(NA_real_, length(st)); nt <- rep(FALSE, length(st)); al <- rep(Inf, length(st))
  s <- function(i, gv, ntv = FALSE, alv = Inf) { i <- i & is.na(g); g[i] <<- gv; nt[i] <<- ntv; al[i] <<- alv }
  s(st == 1 & all_ed, 200, TRUE); s(st == 1, 130); s(st %in% c(4, 9, 34, 41, 50), 185); s(st %in% c(6, 10, 11, 12, 15, 24, 32, 37, 53, 54, 55), 200)
  s(st %in% c(8, 25, 30, 38), 200, TRUE); s(st == 13 & all_ed, 200); s(st == 13, 130); s(st == 16 & eod, Inf, TRUE, 5000); s(st == 16, 130, TRUE, 5000)
  s(st == 17 & eod, 200); s(st == 17, 165); s(st == 18 & eod, Inf, FALSE, 5000); s(st == 18, 130, FALSE, 5000); s(st == 19, 160)
  s(st == 21 & eod, 200); s(st == 21, 130); s(st == 23, 185, FALSE, 5000); s(st == 26, 200, FALSE, 15000); s(st %in% c(27, 35), 165)
  s(st == 31 & eod, Inf, TRUE, 25000); s(st == 31, 130, TRUE, 25000); s(st == 33 & kids > 0, 185)
  s(st == 36 & (eod | care > 0), 200); s(st == 36 & earn > 0, 150); s(st == 36, 130); s(st %in% c(39, 45) & eod, 200); s(st %in% c(39, 45), 130)
  s(st == 40 & eod, Inf, TRUE); s(st == 40, 130, TRUE); s(st == 42 & eod, 200); s(st == 42, 160); s(st == 44 & eod, 200); s(st == 44, 185); s(st == 48, 165, FALSE, 5000)
  list(g = g, nt = nt, al = al)
}
B <- U[, bb(st, eod, all_ed, kids, care, earn)]; U[, `:=`(bb_g = B$g, bb_nt = B$nt, bb_al = B$al)]
U[, bb_ok := !is.na(bb_g) & gross_pct <= bb_g & (!bb_nt | net_pct <= 100) & fin + fifelse(st %in% c(16, 48), veh_c, 0) <= bb_al]
U[, elig := (pure_pa | bb_ok | (fed_inc & fed_ast)) & (ben > 0) & st <= 56]
E <- U[elig == TRUE]
cat(sprintf("SNAP units formed: %.1fM (households %.1fM). Units with a member reporting SNAP: %.1fM; of those simulated eligible: %.1fM (%.0f%%).\n",
  U[, sum(w)] / 1e6, U[, sum(w[!duplicated(hid)])] / 1e6, U[rpt == TRUE, sum(w)] / 1e6, E[rpt == TRUE, sum(w)] / 1e6, 100 * E[rpt == TRUE, sum(w)] / U[rpt == TRUE, sum(w)]))
cat(sprintf("Simulated eligible units: %.1fM, people %.1fM. Reporting %.1fM, not reporting %.1fM.\n", E[, sum(w)] / 1e6, E[, sum(w * n)] / 1e6, E[rpt == TRUE, sum(w)] / 1e6, E[rpt == FALSE, sum(w)] / 1e6))
# ---------------- selection: QC targets, pre-pandemic FY2020
qc <- fread(a[4], showProgress = FALSE, select = c("YRMONTH", "STATE", "FYWGT", "FSUSIZE", "FSNELDER", "FSNK0T4", "FSNK5T17", "FSNDIS", "FSNONCIT", "FSBEN", "BENMAX", "FSGRINC", "FSEARN", "FSSSI", "FSTANF", "FSSLTDED"))
qc <- qc[YRMONTH <= 202002 & STATE <= 56]; qc[, wq := FYWGT * 18631929 / sum(FYWGT)]; qc[, pov := povm(FSUSIZE, as.integer(STATE))]
bn <- function(x, br, lb) as.character(cut(x, br, labels = lb))
ctl <- function(size, ne, k04, k517, dis, nc, br, gp, ep, ssi, tanf, sh, st) data.table(size = pmin(size, 6), ne = pmin(ne, 2), k04 = pmin(k04, 3), k517 = pmin(k517, 2), dis = dis, nc = nc,
  br = bn(br, c(-Inf, .2, .4, .6, .8, .995, Inf), c("1-20", "21-40", "41-60", "61-80", "81-99", "max")), gp = bn(gp, c(-Inf, 50, 100, 130, Inf), c("0-50", "51-100", "101-130", "131+")),
  ep = bn(ep, c(-Inf, 0, 50, 100, Inf), c("0", "1-50", "51-100", "101+")), ssi = ssi, tanf = tanf, sh = sh, st = st)
CQ <- qc[, ctl(FSUSIZE, FSNELDER, FSNK0T4, FSNK5T17, FSNDIS > 0, fcoalesce(FSNONCIT, 0L) > 0, FSBEN / BENMAX, 100 * FSGRINC / pov, 100 * FSEARN / pov, FSSSI > 0, FSTANF > 0, fcoalesce(as.numeric(FSSLTDED), 0) > 0, as.integer(STATE))]; CQ[, w := qc$wq]
ctlE <- function(E) E[, ctl(n, n_eld, k04, k517, dis, noncit, ben / mb, gross_pct, earn_pct, ssi, tanf, xs > 0, st)]
VARS <- setdiff(names(CQ), "w"); if ("national" %in% OPT) VARS <- setdiff(VARS, "st")      # the national model does not rake to state totals
TG <- lapply(VARS, function(v) CQ[, .(target = sum(w)), by = c(v)])
select <- function(E) {
  C <- cbind(ctlE(E), w = E$w, rid = seq_len(nrow(E)))
  S <- rbind(cbind(CQ[, c(VARS, "w"), with = FALSE], y = 1), cbind(C[, c(VARS, "w"), with = FALSE], y = 0)); S[, w := w / mean(w)]
  f <- suppressWarnings(glm(y ~ factor(size) + factor(ne) + factor(k04) + factor(k517) + dis + nc + br + gp + ep + ssi + tanf + sh, data = S, weights = w, family = quasibinomial()))
  C[, p := pmin(1, exp(predict(f, newdata = C)))]                      # probability of being in QC relative to the SIPP extract
  for (it in 1:10) for (j in seq_along(VARS)) { v <- VARS[j]
    cur <- C[, .(cur = sum(w * p)), by = c(v)]; r <- merge(cur, TG[[j]], by = v, all.x = TRUE)[, f := fifelse(cur > 0 & !is.na(target), target / cur, 1)]
    C <- merge(C, r[, c(v, "f"), with = FALSE], by = v, sort = FALSE); C[, p := pmin(1, p * f)][, f := NULL] }
  setorder(C, rid); C$p
}
E[, p := select(E)]; E[, ws := w * p]
cat(sprintf("\nSelected participants: %.1fM units (QC %.1fM), %.1fM people. Did not report SNAP: %.0f%% of selected units. Mean probability: reporters %.2f, non-reporters %.2f.\n",
  E[, sum(ws)] / 1e6, sum(CQ$w) / 1e6, E[, sum(ws * n)] / 1e6, 100 * E[, sum(ws[!rpt]) / sum(ws)], E[rpt == TRUE, weighted.mean(p, w)], E[rpt == FALSE, weighted.mean(p, w)]))
CS <- cbind(ctlE(E), w = E$ws)
cat("Selected against QC, percent difference (the model's own national figures in the working paper are in brackets where given):\n")
tw <- c("size 3" = -20.9, "size 4" = -11.7, "k04 1" = -17.5, "k04 2" = -30.5, "k517 2" = -16.8, "nc TRUE" = 14.2, "br 61-80" = -13.2, "br 81-99" = -28.1, "gp 101-130" = -3.0, "ssi TRUE" = -5.3)
for (j in seq_along(VARS)[1:12]) { v <- VARS[j]; x <- merge(CS[, .(sel = sum(w)), by = c(v)], TG[[j]], by = v, all = TRUE)[order(get(v))]
  lab <- paste(v, x[[v]]); cat("  ", paste(sprintf("%s %+.0f%%%s", lab, 100 * (fcoalesce(x$sel, 0) / x$target - 1), ifelse(lab %in% names(tw), sprintf(" [%+.0f]", tw[lab]), "")), collapse = "; "), "\n") }
# ---------------- resource equation, applied to FY2023 QC
qcols <- c("STATE", "STATENAME", "FYWGT", "FSUSIZE", "FSNKID", "FSNELDER", "FSNDIS", "FSEARN", "FSSSI", "FSTANF", "FSSOCSEC", "FSGRINC", "FSNETINC", "FSBEN", "PURE_PA")
prep <- function(file, fpl, nonb) { q <- fread(file, select = qcols, showProgress = FALSE)
  q[, k := fifelse(STATE == 2L, 3L, fifelse(STATE == 15L, 5L, 1L))]; q[, pov := ceiling((fpl[k] + fpl[k + 1L] * (FSUSIZE - 1)) / 12)]
  q[, `:=`(eod = FSNELDER > 0 | FSNDIS > 0, gross_pct = 100 * FSGRINC / pov, net_pct = 100 * fcoalesce(as.numeric(FSNETINC), 0) / pov)]
  q[, inc_ok := fifelse(eod, net_pct <= 100, gross_pct <= 130 & net_pct <= 100)]; q[, bbce := !(STATE %in% nonb) & STATE <= 56]; q[, exposed := (bbce & PURE_PA != 1 & inc_ok) %in% TRUE]; q }
q   <- prep(a[5], c(13590, 4720, 16990, 5900, 15630, 5430), c(2, 5, 20, 28, 29, 46, 47, 49, 56))
q19 <- prep(a[6], c(12140, 4320, 15180, 5400, 13960, 4970), NONB)
feat <- function(n, child, eld, dis, earn, ss, ssi, tanf, gp) data.table(size_b = factor(pmin(n, 5), levels = 1:5), child = child, eld = eld, dis = dis, earn = earn, ss = ss, ssi = ssi, tanf = tanf,
  inc_b = cut(gp, c(-Inf, 0, 50, 100, Inf), labels = c("0", "1-50", "51-100", "101+")))
FQ <- q[, feat(FSUSIZE, FSNKID > 0, FSNELDER > 0, FSNDIS > 0 & FSNELDER == 0, FSEARN > 0, FSSOCSEC > 0, FSSSI > 0, FSTANF > 0, gross_pct)]
tot <- q[, .(hh = sum(FYWGT), pers = sum(FYWGT * FSUSIZE), ben = sum(FYWGT * FSBEN))]
groups <- list(children = quote(FSNKID > 0), elderly = quote(FSNELDER > 0), disabled = quote(FSNDIS > 0), earnings = quote(FSEARN > 0), nochild = quote(FSNKID == 0))
TGT <- c(hh = 11.5, pers = 12.9, ben = 14.3, children = 13.3, elderly = 10.7, disabled = 3.7, earnings = 14.0, nochild = 10.6)
FORM0 <- y ~ size_b + child + eld + dis + earn + ss + ssi + tanf + inc_b
fitp <- function(d, wt, form = FORM0) { X <- d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)]; X[, y := as.numeric(d$fin + d$veh_c > d$lim)]; X[, w := wt / mean(wt)]
  mdl <- suppressWarnings(glm(form, data = X[w > 0], weights = w, family = quasibinomial()))
  pp <- numeric(nrow(q)); pp[q$exposed] <- predict(mdl, newdata = FQ[q$exposed], type = "response"); pp }
summ <- function(pp) { q[, p := pp]; g <- sapply(groups, function(e) q[eval(e), 100 * sum(FYWGT * p) / sum(FYWGT)])
  c(hh = q[, 100 * sum(FYWGT * p)] / tot$hh, pers = q[, 100 * sum(FYWGT * p * FSUSIZE)] / tot$pers, ben = q[, 100 * sum(FYWGT * p * FSBEN)] / tot$ben, g, avg_ben = q[, sum(FYWGT * p * FSBEN) / sum(FYWGT * p)]) }
Q <- E[!(st %in% NONB) & !pure_pa & fed_inc]                           # the equation's sample: BBCE states, federal income tests passed, not pure PA
ovr <- function(d, wt) 100 * weighted.mean(d$fin + d$veh_c > d$lim, wt)
cat(sprintf("\nEquation sample (BBCE states, passes federal income tests, not pure PA): eligible %.1fM (reporting %.1fM), selected %.1fM, %.0f%% of selected did not report SNAP.\n",
  Q[, sum(w)] / 1e6, Q[rpt == TRUE, sum(w)] / 1e6, Q[, sum(ws)] / 1e6, 100 * Q[, sum(ws[!rpt]) / sum(ws)]))
cat(sprintf("Over the federal limit: reporting units %.1f%%, non-reporting eligible units %.1f%%, selected sample %.1f%%.\n", ovr(Q[rpt == TRUE], Q[rpt == TRUE]$w), ovr(Q[rpt == FALSE], Q[rpt == FALSE]$w), ovr(Q, Q$ws)))
ol <- Q[fin + veh_c > lim]; cat(sprintf("Scenario B check: of selected over-limit units, %.0f%% hold under $5,000 (USDA: 25%%). Reporters only: %.0f%%.\n",
  100 * ol[, weighted.mean(fin + veh_c < 5000, ws)], 100 * ol[rpt == TRUE, weighted.mean(fin + veh_c < 5000, w)]))
mix <- function(m) { k <- m / (1 - m) * Q[rpt == TRUE, sum(w)] / Q[rpt == FALSE, sum(w)]; fifelse(Q$rpt, Q$w, Q$w * k) }
specs <- list("Rebuilt model: documented selection" = Q$ws, "Rebuilt eligibility, reporters only" = fifelse(Q$rpt, Q$w, 0), "Rebuilt eligibility, all eligible units" = Q$w,
              "Rebuilt eligibility, 40% non-reporters" = mix(0.4), "Rebuilt eligibility, 50% non-reporters" = mix(0.5), "Rebuilt eligibility, 60% non-reporters" = mix(0.6))
P <- lapply(specs, function(wt) fitp(Q, wt))
res <- rbindlist(lapply(names(P), function(nm) { v <- summ(P[[nm]]); data.table(model = nm, t(round(v[1:8], 1)), avg_ben = round(v[["avg_ben"]]), abs_err = round(mean(abs(v[1:8] - TGT)), 2)) }))
cat("\n== Applied to FY2023 QC. USDA: hh 11.5, pers 12.9, ben 14.3, children 13.3, elderly 10.7, disabled 3.7, earnings 14.0, nochild 10.6, avg_ben 411\n"); options(width = 220); print(res)
# the equation's predictors are not documented: same selected sample, other specifications
forms <- list("ours: size, children, elderly, disabled, earnings, Social Security, SSI, TANF, income band" = FORM0,
  "without Social Security" = y ~ size_b + child + eld + dis + earn + ssi + tanf + inc_b,
  "without elderly and Social Security" = y ~ size_b + child + dis + earn + ssi + tanf + inc_b,
  "size, earnings, income band only" = y ~ size_b + earn + inc_b,
  "income band only" = y ~ inc_b,
  "ours plus elderly by income band" = y ~ size_b + child + eld * inc_b + dis + earn + ss + ssi + tanf,
  "no predictors (one rate for all)" = y ~ 1)
sp <- rbindlist(lapply(names(forms), function(nm) { v <- summ(fitp(Q, Q$ws, forms[[nm]])); data.table(equation = nm, t(round(v[1:8], 1)), avg_ben = round(v[["avg_ben"]]), abs_err = round(mean(abs(v[1:8] - TGT)), 2)) }))
cat("
== Same selected sample, different equations (USDA: hh 11.5, pers 12.9, ben 14.3, children 13.3, elderly 10.7, disabled 3.7, earnings 14.0, nochild 10.6, avg_ben 411)
"); print(sp)
# states
ria <- readLines(a[7], encoding = "UTF-8"); i0 <- grep("^All States \\| 16.9", ria); stt <- rbindlist(lapply(ria[(i0 + 1):(i0 + 55)], function(z) { x <- strsplit(z, " \\| ")[[1]]; if (length(x) == 4) data.table(name = gsub("\\*", "", x[1]), usda_hh = as.numeric(x[2])) }))
q[, p1 := P[[1]]]; A <- q[, .(assets = 100 * sum(FYWGT * p1) / sum(FYWGT), bbce23 = bbce[1]), by = .(STATE, name = STATENAME)]
I <- q19[, .(income19 = 100 * sum(FYWGT[PURE_PA != 1 & !inc_ok & bbce]) / sum(FYWGT)), by = STATE]; S <- merge(merge(A, I, by = "STATE"), stt, by = "name")
cat("\nLouisiana and Virginia (USDA household totals 8.7 and 11.3, nearly all resources): rebuilt", paste(sprintf("%s %.1f", S[name %in% c("Louisiana", "Virginia"), name], S[name %in% c("Louisiana", "Virginia"), assets]), collapse = "; "), "\n")
Sb <- S[bbce23 == TRUE]; cat(sprintf("%d BBCE states: correlation of USDA total with ours (FY2019 income + rebuilt assets) %.2f; of implied assets %.2f; mean USDA minus ours %.1f\n", nrow(Sb),
  cor(Sb$usda_hh, Sb$income19 + Sb$assets), cor(Sb$usda_hh - Sb$income19, Sb$assets), mean(Sb$usda_hh - Sb$income19 - Sb$assets)))
if (REPS > 0) {
  bs <- t(replicate(REPS, { Eb <- E[sample(nrow(E), replace = TRUE)]; Eb[, p := select(Eb)]; Eb[, ws := w * p]; Qb <- Eb[!(st %in% NONB) & !pure_pa & fed_inc]
    c(hh = summ(fitp(Qb, Qb$ws))[["hh"]], nonrep_all = 100 * Eb[, sum(ws[!rpt]) / sum(ws)], nonrep_eq = 100 * Qb[, sum(ws[!rpt]) / sum(ws)]) }))
  cat(sprintf("\n== Bootstrap (%d draws of eligible units), 95%% range\n", REPS)); print(round(apply(bs, 2, quantile, c(.025, .5, .975)), 1))
}
el <- Q[eld == TRUE]; cat("
Elderly units in the equation sample: share of selected weight, percent not reporting, percent over the limit, by benefit as a percent of the maximum
")
print(el[, .(share = round(100 * sum(ws) / el[, sum(ws)], 1), nonrep = round(100 * sum(ws[!rpt]) / sum(ws)), over = round(100 * weighted.mean(fin + veh_c > lim, ws), 1), over_rpt = round(100 * weighted.mean((fin + veh_c > lim)[rpt], w[rpt]), 1)), by = .(br = bn(ben / mb, c(-Inf, .2, .4, .6, .8, .995, Inf), c("1-20", "21-40", "41-60", "61-80", "81-99", "max")))][order(br)])
brf <- function(v, k) { x <- merge(CS[, .(sel = sum(w)), by = c(v)], CQ[, .(target = sum(w)), by = c(v)], by = v); 100 * (x[get(v) == k, sel / target] - 1) }
cat(sprintf("SUMMARY %s | hh %.1f pers %.1f ben %.1f child %.1f eld %.1f dis %.1f earn %.1f nochild %.1f avg %.0f | nonrep %.0f%% eq %.0f%% | br1-20 %+.0f%% gp131 %+.0f%% | scenB %.0f%% | LA %.1f VA %.1f
", paste(OPT, collapse = "+"),
  res$hh[1], res$pers[1], res$ben[1], res$children[1], res$elderly[1], res$disabled[1], res$earnings[1], res$nochild[1], res$avg_ben[1], 100 * E[, sum(ws[!rpt]) / sum(ws)], 100 * Q[, sum(ws[!rpt]) / sum(ws)],
  brf("br", "1-20"), brf("gp", "131+"), 100 * ol[, weighted.mean(fin + veh_c < 5000, ws)], S[name == "Louisiana", assets], S[name == "Virginia", assets]))
saveRDS(list(E = E, res = res, states = S), "usda/rebuild.rds")
