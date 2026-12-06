# Why the sample that reproduces the Department's national figures does not reproduce its state table (RIA Appendix C), and the state-level check in the comment's Limitations (correlation 0.81 with state vehicle rules and region). Same eligibility, selection and sample as nonreporter_share_reproduces_usda.R.
# Usage: cd 02_resource_estimate_reconstruction; Rscript state_estimates_check.R <same eight arguments as rebuild_usda_model_dec2019.R, with 0 draws>. For the Limitations figure, pass inputs/state_vehicle_rules_viii8.csv and usda_common_vehicle_rules_viii8.R instead (output state_estimates_check_viii8_output.txt).
# Reads: as rebuild_usda_model_dec2019.R. Writes: usda/state_gap.rds; prints to the console, saved as outputs/state_estimates_check_output.txt.
# Note: decompose_rise_4.1_to_11.5.R, reconstruction_variants.R and reconstruction_weighting_variants.R run this file's code from line 6 through the line
#   "wcor <- function", so this header must stay exactly five lines.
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
mixr <- function(m, d = Q) { k <- m / (1 - m) * d[rpt == TRUE, sum(w)] / d[rpt == FALSE, sum(ws)]; fifelse(d$rpt, d$w, d$ws * k) }   # reporters at full weight; non-reporters by selection probability
mixf <- function(m, d = Q) { k <- m / (1 - m) * d[rpt == TRUE, sum(w)] / d[rpt == FALSE, sum(w)]; fifelse(d$rpt, d$w, d$w * k) }     # reporters at full weight; non-reporters equal
mixs <- function(m, d = Q) { k <- m / (1 - m) * d[rpt == TRUE, sum(ws)] / d[rpt == FALSE, sum(ws)]; fifelse(d$rpt, d$ws, d$ws * k) } # both by selection probability
row <- function(nm, wt, d = Q) { v <- summ(fitp(d, wt)); data.table(model = nm, t(round(v[1:8], 1)), avg_ben = round(v[["avg_ben"]]), abs_err = round(mean(abs(v[1:8] - TGT)), 2)) }
hh <- function(m, f = mixr, d = Q) summ(fitp(d, f(m, d)))[["hh"]]
m0 <- uniroot(function(m) hh(m) - 11.5, c(0.4, 0.7), tol = 1e-4)$root; W0 <- mixr(m0)
options(width = 250)
cat(sprintf("\n\n================ STATES ================\nNon-reporter share %.1f%%. National, our equation: %s\n", 100 * m0, paste(sprintf("%s %.1f", names(TGT), summ(fitp(Q, W0))[1:8]), collapse = "; ")))
# ---- USDA's state table (Appendix C): households, participants, benefits
ria <- readLines(a[7], encoding = "UTF-8"); i0 <- grep("^All States \\| 16.9", ria)
stt <- rbindlist(lapply(ria[(i0 + 1):(i0 + 55)], function(z) { x <- strsplit(z, " \\| ")[[1]]; if (length(x) == 4) data.table(name = gsub("\\*", "", x[1]), u_hh = as.numeric(x[2]), u_pp = as.numeric(x[3]), u_bn = as.numeric(x[4])) }))
# ---- state attributes
MW <- c(17, 18, 26, 39, 55, 19, 20, 27, 29, 31, 38, 46); SO <- c(10, 11, 12, 13, 24, 37, 45, 51, 54, 1, 21, 28, 47, 5, 22, 40, 48); NE <- c(9, 23, 25, 33, 44, 50, 34, 36, 42)
reg <- function(s) factor(fifelse(s %in% NE, "NE", fifelse(s %in% MW, "MW", fifelse(s %in% SO, "S", "W"))), levels = c("NE", "MW", "S", "W"))
vcls <- function(r) factor(fifelse(r == "all_excluded", "none", fifelse(r == "excess_each", "all", "some")), levels = c("none", "some", "all"))
vcls4 <- function(r) factor(fifelse(r == "all_excluded", "none", fifelse(r == "excess_each", "federal", fifelse(r %in% c("one_hh", "ar_emp"), "one per unit", "per adult or larger"))), levels = c("none", "per adult or larger", "one per unit", "federal"))
# general BBCE gross income limit, percent of poverty: December 2019 (working paper Table VIII.2) and FY2023 (as in apply_2019_ria_equation.R)
G19 <- c("1" = 130, "4" = 185, "9" = 185, "34" = 185, "41" = 185, "50" = 185, "6" = 200, "10" = 200, "11" = 200, "12" = 200, "15" = 200, "24" = 200, "32" = 200, "37" = 200, "53" = 200, "54" = 200, "55" = 200,
         "8" = 200, "25" = 200, "30" = 200, "38" = 200, "13" = 130, "16" = 130, "17" = 165, "18" = 130, "19" = 160, "21" = 130, "23" = 185, "26" = 200, "27" = 165, "35" = 165, "31" = 130, "33" = 185,
         "36" = 150, "39" = 130, "45" = 130, "40" = 130, "42" = 160, "44" = 185, "48" = 165)
G23 <- c("6" = 200, "8" = 200, "9" = 200, "10" = 200, "11" = 200, "12" = 200, "15" = 200, "21" = 200, "22" = 200, "24" = 200, "25" = 200, "26" = 200, "27" = 200, "30" = 200, "32" = 200,
         "33" = 200, "35" = 200, "37" = 200, "38" = 200, "41" = 200, "42" = 200, "51" = 200, "53" = 200, "54" = 200, "55" = 200, "4" = 185, "23" = 185, "34" = 185, "44" = 185, "50" = 185,
         "17" = 165, "31" = 165, "48" = 165, "19" = 160, "36" = 150, "1" = 130, "13" = 130, "16" = 130, "18" = 130, "39" = 130, "40" = 130, "45" = 130)
gl <- function(G, s) fcoalesce(unname(G[as.character(s)]), 0)
vrq <- vr$veh_rule[match(q$STATENAME, vr$state_name)]; stopifnot(!anyNA(vrq[q$STATE <= 56]))
XQ <- cbind(FQ, region = reg(q$STATE), veh = vcls(fcoalesce(vrq, "all_excluded")), veh4 = vcls4(fcoalesce(vrq, "all_excluded")), vg19 = gl(G19, q$STATE) >= 160, vg23 = gl(G23, q$STATE) >= 160, g19 = gl(G19, q$STATE), g23 = gl(G23, q$STATE))
XS <- function(d) cbind(d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)], region = reg(d$st), veh = vcls(d$veh_rule), veh4 = vcls4(d$veh_rule), vg = gl(G19, d$st) >= 160, y = as.numeric(d$fin + d$veh_c > d$lim), yfin = as.numeric(d$fin > d$lim))
fit2 <- function(form, wt = W0, vgq = "vg23", d = Q) { X <- XS(d); X[, w := wt / mean(wt)]; mdl <- suppressWarnings(glm(form, data = X[w > 0], weights = w, family = quasibinomial()))
  N <- copy(XQ); N[, vg := get(vgq)]; pp <- numeric(nrow(q)); pp[q$exposed] <- predict(mdl, newdata = N[q$exposed], type = "response"); attr(pp, "mdl") <- mdl; pp }
# ---- state table
I19 <- q19[, .(n19 = .N, i_hh = 100 * sum(FYWGT[PURE_PA != 1 & !inc_ok & bbce]) / sum(FYWGT), i_pp = 100 * sum((FYWGT * FSUSIZE)[PURE_PA != 1 & !inc_ok & bbce]) / sum(FYWGT * FSUSIZE),
               i_bn = 100 * sum((FYWGT * FSBEN)[PURE_PA != 1 & !inc_ok & bbce]) / sum(FYWGT * FSBEN), bbce19 = bbce[1]), by = STATE]
I23 <- q[, .(i23_hh = 100 * sum(FYWGT[PURE_PA != 1 & !inc_ok & bbce]) / sum(FYWGT)), by = STATE]
base <- q[STATE <= 56, .(n23 = .N, hh = sum(FYWGT), pers = sum(FYWGT * FSUSIZE), ben = sum(FYWGT * FSBEN), bbce23 = bbce[1], exposed = 100 * sum(FYWGT[exposed]) / sum(FYWGT),
              eld = 100 * sum(FYWGT[FSNELDER > 0]) / sum(FYWGT), kid = 100 * sum(FYWGT[FSNKID > 0]) / sum(FYWGT), earn = 100 * sum(FYWGT[FSEARN > 0]) / sum(FYWGT)), by = .(STATE, name = STATENAME)]
base <- merge(merge(merge(base, I19, by = "STATE"), I23, by = "STATE"), stt, by = "name")
base[, `:=`(region = reg(STATE), veh = vcls(vr$veh_rule[match(name, vr$state_name)]), g19 = gl(G19, STATE), g23 = gl(G23, STATE), alim = STATE %in% c(16, 18, 23, 26, 31, 48))]
base[, `:=`(imp_hh = u_hh - i_hh, imp_pp = u_pp - i_pp, imp_bn = u_bn - i_bn)]
stsum <- function(pp) { q[, p1 := pp]; q[STATE <= 56, .(a_hh = 100 * sum(FYWGT * p1) / sum(FYWGT), a_pp = 100 * sum(FYWGT * p1 * FSUSIZE) / sum(FYWGT * FSUSIZE), a_bn = 100 * sum(FYWGT * p1 * FSBEN) / sum(FYWGT * FSBEN)), by = STATE] }
wcor <- function(x, y, w) cov.wt(cbind(x, y), w, cor = TRUE)$cor[1, 2]
cat("\n== A. Does Appendix C add up to the national figures? Weighted by FY2023 QC totals (FY2019 in brackets); territories left out\n")
w19 <- q19[STATE <= 56, .(hh19 = sum(FYWGT), pers19 = sum(FYWGT * FSUSIZE), ben19 = sum(FYWGT * FSBEN)), by = STATE]; bw <- merge(base, w19, by = "STATE")
cat(sprintf("  households %.1f [%.1f] (RIA 16.9); participants %.1f [%.1f] (17.6); benefits %.1f [%.1f] (15.5)\n", bw[, weighted.mean(u_hh, hh)], bw[, weighted.mean(u_hh, hh19)], bw[, weighted.mean(u_pp, pers)],
            bw[, weighted.mean(u_pp, pers19)], bw[, weighted.mean(u_bn, ben)], bw[, weighted.mean(u_bn, ben19)]))
cat(sprintf("  our FY2019 income failures, national: households %.1f (RIA 5.4); participants %.1f (4.7); benefits %.1f (1.2)\n", bw[, weighted.mean(i_hh, hh19)], bw[, weighted.mean(i_pp, pers19)], bw[, weighted.mean(i_bn, ben19)]))
cat(sprintf("  implied resources (Appendix C less our income), FY2023 weights: households %.1f (RIA 11.5); participants %.1f (12.9); benefits %.1f (14.3)\n", bw[, weighted.mean(imp_hh, hh)], bw[, weighted.mean(imp_pp, pers)], bw[, weighted.mean(imp_bn, ben)]))
B <- base[bbce23 == TRUE]; B2 <- B[bbce19 == TRUE]
cat(sprintf("\n== B. Spread across the %d states with BBCE in FY2023 (standard deviation, points of households)\n", nrow(B)))
P0 <- fitp(Q, W0); S0 <- merge(B, stsum(P0), by = "STATE")
cat(sprintf("  USDA total %.1f; our FY2019 income failures %.1f; USDA total less income (implied resources) %.1f; our predicted resources %.1f\n", sd(S0$u_hh), sd(S0$i_hh), sd(S0$imp_hh), sd(S0$a_hh)))
cat(sprintf("  range of implied resources %.1f to %.1f; range of ours %.1f to %.1f\n", min(S0$imp_hh), max(S0$imp_hh), min(S0$a_hh), max(S0$a_hh)))
cat(sprintf("  correlation: USDA total with income %.2f; USDA total with income + our resources %.2f; implied resources with ours %.2f; implied resources with income %.2f\n",
            cor(S0$u_hh, S0$i_hh), cor(S0$u_hh, S0$i_hh + S0$a_hh), cor(S0$imp_hh, S0$a_hh), cor(S0$imp_hh, S0$i_hh)))
cat("\n== C. What USDA's implied resource share varies with (42 states; share of variance explained by each state attribute alone, then together)\n")
r2 <- function(f, d = S0) summary(lm(f, data = d))$r.squared
S0[, vg23 := g23 >= 160][, vg19 := g19 >= 160]
cat(sprintf("  vehicle rule (none / some / all counted) %.2f; region %.2f; gross limit FY2023 160%%+ %.2f; December 2019 160%%+ %.2f; own asset limit %.2f; our prediction %.2f; elderly, children, earnings shares %.2f\n",
            r2(imp_hh ~ veh), r2(imp_hh ~ region), r2(imp_hh ~ vg23), r2(imp_hh ~ vg19), r2(imp_hh ~ alim), r2(imp_hh ~ a_hh), r2(imp_hh ~ eld + kid + earn)))
cat(sprintf("  vehicle rule + region %.2f; + gross limit (December 2019) %.2f; + our prediction %.2f\n", r2(imp_hh ~ veh + region), r2(imp_hh ~ veh + region + vg19), r2(imp_hh ~ veh + region + vg19 + a_hh)))
cat("  mean implied resource share by vehicle rule, USDA and ours:\n"); print(S0[, .(states = .N, usda_implied = round(mean(imp_hh), 1), ours = round(mean(a_hh), 1), usda_total = round(mean(u_hh), 1), income19 = round(mean(i_hh), 1)), by = veh][order(veh)])
cat("  by region:\n"); print(S0[, .(states = .N, usda_implied = round(mean(imp_hh), 1), ours = round(mean(a_hh), 1)), by = region][order(region)])
cat("  by December 2019 gross limit:\n"); print(S0[, .(states = .N, usda_implied = round(mean(imp_hh), 1), ours = round(mean(a_hh), 1), income19 = round(mean(i_hh), 1)), by = .(g19)][order(g19)])
print(summary(lm(imp_hh ~ veh + region + vg19, data = S0))$coefficients, digits = 3)
cat("\n== D. The survey sample itself, by vehicle rule of the state (the sample above; percent over the federal limit)\n")
XX <- XS(Q); XX[, w := W0]
print(XX[, .(units = .N, weight_share = round(100 * sum(w) / XX[, sum(w)], 1), over_limit = round(100 * weighted.mean(y, w), 1), over_on_financial_assets_alone = round(100 * weighted.mean(yfin, w), 1)), by = veh][order(veh)])
print(XX[, .(units = .N, over_limit = round(100 * weighted.mean(y, w), 1), financial_alone = round(100 * weighted.mean(yfin, w), 1)), by = region][order(region)])
sv <- cbind(Q[, .(st)], XX)[, .(units = .N, raw = 100 * weighted.mean(y, w)), by = .(STATE = st)]; SS <- merge(S0, sv, by = "STATE")
cat(sprintf("  survey units per state in the equation sample: median %d, smallest %d. Correlation of the raw survey share by state with USDA's implied share %.2f (weighted by units %.2f)\n",
            as.integer(median(SS$units)), min(SS$units), cor(SS$raw, SS$imp_hh), wcor(SS$raw, SS$imp_hh, SS$units)))
cat("\n== E. Equations with state-level terms, same sample, applied to FY2023 QC\n")
ev <- function(lab, pp) { v <- summ(pp); S <- merge(B, stsum(pp), by = "STATE"); S2 <- S[bbce19 == TRUE]; la <- stsum(pp)
  data.table(equation = lab, hh = round(v[["hh"]], 1), abs_err = round(mean(abs(v[1:8] - TGT)), 2), cor_implied = round(cor(S$imp_hh, S$a_hh), 2), cor_40 = round(cor(S2$imp_hh, S2$a_hh), 2), cor_wtd = round(wcor(S$imp_hh, S$a_hh, S$hh), 2),
             cor_total = round(cor(S$u_hh, S$i_hh + S$a_hh), 2), rmse_total = round(sqrt(mean((S$u_hh - S$i_hh - S$a_hh)^2)), 1), mae_total = round(mean(abs(S$u_hh - S$i_hh - S$a_hh)), 1),
             sd_ours = round(sd(S$a_hh), 1), LA = round(la[STATE == 22, a_hh], 1), VA = round(la[STATE == 51, a_hh], 1)) }
F0 <- "y ~ size_b + child + eld + dis + earn + ss + ssi + tanf + inc_b"; fm <- function(x) as.formula(paste(F0, x))
EQ <- list("ours (household characteristics only)" = fit2(fm("")), "+ vehicle rule" = fit2(fm("+ veh")), "+ region" = fit2(fm("+ region")), "+ vehicle rule + region" = fit2(fm("+ veh + region")), "+ vehicle rule in four classes + region" = fit2(fm("+ veh4 + region")),
  "+ gross limit 160%+, FY2023 status" = fit2(fm("+ vg"), vgq = "vg23"), "+ gross limit 160%+, December 2019 status" = fit2(fm("+ vg"), vgq = "vg19"),
  "+ vehicle rule + region + gross limit (FY2023 status)" = fit2(fm("+ veh + region + vg"), vgq = "vg23"), "+ vehicle rule + region + gross limit (December 2019 status)" = fit2(fm("+ veh + region + vg"), vgq = "vg19"),
  "+ vehicle rule + region x gross limit (2019 form; December 2019 status)" = fit2(fm("+ veh + region * vg"), vgq = "vg19"),
  "+ vehicle rule + region x gross limit + vehicle x gross limit (December 2019 status)" = fit2(fm("+ veh * vg + region * vg"), vgq = "vg19"))
res <- rbindlist(lapply(names(EQ), function(nm) ev(nm, EQ[[nm]]))); print(res)
cat("  cor_implied: 42 states, USDA total less our FY2019 income failures against our resources. cor_40: the 40 with BBCE in both years. cor_wtd: weighted by households. cor_total, rmse_total, mae_total: USDA total against income + resources.\n")
best <- "+ vehicle rule + region"
cat("\nCoefficients on the state terms, equation '", best, "' (log odds):\n", sep = ""); cf <- summary(attr(EQ[[best]], "mdl"))$coefficients; print(round(cf[grep("veh|region|vg", rownames(cf)), 1:2], 2))
v <- summ(EQ[[best]]); cat("National figures with that equation:", paste(sprintf("%s %.1f (USDA %.1f)", names(TGT), v[1:8], TGT), collapse = "; "), sprintf("; average benefit $%.0f ($411)\n", v[["avg_ben"]]))
cat("\n== F. State table: USDA total, our FY2019 income failures, implied resources, ours (household characteristics only), ours with state terms\n")
T <- merge(merge(B, stsum(EQ[[1]])[, .(STATE, ours = a_hh)], by = "STATE"), stsum(EQ[[best]])[, .(STATE, ours_state_terms = a_hh)], by = "STATE")
print(T[order(-imp_hh), .(name, veh, region, g19, g23, n23, usda_total = u_hh, income19 = round(i_hh, 1), income23 = round(i23_hh, 1), implied = round(imp_hh, 1), ours = round(ours, 1), ours_state_terms = round(ours_state_terms, 1))], nrows = 60)
cat("\n== G. Same checks on participants and benefits (42 states): correlation of implied resources with ours\n")
for (nm in c(names(EQ)[1], best)) { S <- merge(B, stsum(EQ[[nm]]), by = "STATE"); cat(sprintf("  %-75s households %.2f; participants %.2f; benefits %.2f\n", nm, cor(S$imp_hh, S$a_hh), cor(S$imp_pp, S$a_pp), cor(S$imp_bn, S$a_bn))) }
cat("
== H. Sampling error: 200 resamples of the survey units in the equation sample, weights fixed
")
set.seed(7); st3 <- c(38, 53, 10)
bs <- t(replicate(200, { i <- sample(nrow(Q), replace = TRUE); p0 <- fit2(fm(""), wt = W0[i], d = Q[i]); p1 <- fit2(fm("+ veh + region"), wt = W0[i], d = Q[i])
  S <- merge(B, stsum(p1), by = "STATE"); Sx <- merge(B, stsum(p0), by = "STATE"); cf <- coef(attr(p1, "mdl"))
  c(cor_base = cor(Sx$imp_hh, Sx$a_hh), cor_state_terms = cor(S$imp_hh, S$a_hh), hh = summ(p1)[["hh"]], veh_all = cf[["vehall"]], west = cf[["regionW"]], ND = S[STATE == 38, a_hh], WA = S[STATE == 53, a_hh], DE = S[STATE == 10, a_hh], n_all = sum(Q$veh_rule[i] == "excess_each")) }))
print(round(apply(bs, 2, quantile, c(.025, .5, .975)), 2))
cat("  USDA implied: North Dakota 25.2, Washington 20.9, Delaware 18.8
")
saveRDS(list(base = base, T = T, res = res), "usda/state_gap.rds")
quit(save = "no")
