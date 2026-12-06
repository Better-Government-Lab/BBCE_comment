# Could USDA's national resource figures have been reached another way?
# Same eligibility, selection, and equation sample as nonreporter_share_reproduces_usda.R (the shared block of state_estimates_check.R). Varies, one at a time:
#   1. The year of the resource limits applied to the survey. The RIA's Scenario B and footnotes 78 and 94 name the FY2023 limits ($2,750; $4,250
#      with an elderly or disabled member); the comment's reconstruction used the December 2019 limits ($2,250; $3,500).
#   2. The resource measure: financial assets only; the federal vehicle rule in every state; plus annuities and other real estate; plus retirement accounts.
#   3. The universes: units over the federal income limits in the fitting sample; QC households over the income limits, or pure PA, in the application.
#   4. Whether the eight published figures single out a sample: each sample's equation shifted (constant only) so that it gives 11.5% of households.
# Usage: Rscript reconstruction_variants.R <same eight arguments as state_estimates_check.R; the eighth is the number of bootstrap draws>. To split the bootstrap across processes, set BOOT_CHUNK (added to the seed) and BOOT_RDS (path for the raw draws).
suppressPackageStartupMessages(library(data.table))
ARGS <- commandArgs(TRUE)
src <- readLines("state_estimates_check.R"); stop_at <- grep("^wcor <- function", src)
invisible(capture.output(eval(parse(text = src[6:stop_at]))))
a <- ARGS; REPS <- as.integer(a[8]); options(width = 250); CHUNK <- as.integer(Sys.getenv("BOOT_CHUNK", "0")); BOOT_RDS <- Sys.getenv("BOOT_RDS", "data/national_alternatives_boot.rds")

# ---- extra resource items (zero for SSI or TANF members, as for the financial items) and the federal vehicle rule
ext <- m[, .(ret = sum(fifelse(pa_i, 0, pmax(num(TVAL_RET), 0))), ann = sum(fifelse(pa_i, 0, pmax(num(TANNVAL), 0))), reeq = sum(fifelse(pa_i, 0, pmax(num(TEQ_RE), 0)))), by = .(id = uid)]
E[ext, on = "id", `:=`(ret = i.ret, ann = i.ann, reeq = i.reeq)]
Ef <- copy(E); Ef[, veh_rule := "excess_each"]; vf <- count_veh(Ef, m[, .(id = uid, pnum)])
E[, veh_fed := 0]; E[vf, on = "id", veh_fed := i.veh_c]
E[, lim23 := fifelse(eod, 4250, 2750)]
Q0 <- Q; Q <- E[!(st %in% NONB) & !pure_pa & fed_inc]; stopifnot(identical(Q$id, Q0$id), isTRUE(all.equal(Q$ws, Q0$ws)))
U[, lim23 := fifelse(eod, 4250, 2750)]

# QC count of the equation's universe, pre-pandemic FY2020, for the sample that keeps every eligible reporter and fills the rest with non-reporters
qa <- fread(a[4], showProgress = FALSE, select = c("YRMONTH", qcols))[YRMONTH <= 202002 & STATE <= 56]
qa[, k := fifelse(STATE == 2L, 3L, fifelse(STATE == 15L, 5L, 1L))]; qa[, pov := ceiling((FP[k] + FP[k + 1L] * (FSUSIZE - 1)) / 12)]
qa[, `:=`(eod = FSNELDER > 0 | FSNDIS > 0, gp = 100 * FSGRINC / pov, np = 100 * fcoalesce(as.numeric(FSNETINC), 0) / pov)]; qa[, wq := FYWGT * 18631929 / sum(FYWGT)]
QCU <- qa[!(STATE %in% NONB) & PURE_PA != 1 & fifelse(eod, np <= 100, gp <= 130 & np <= 100), sum(wq)]
fill_share <- function(d = Q) 1 - d[rpt == TRUE, sum(w)] / QCU

# ---- equation with any outcome, applied to any QC universe
fity <- function(d, wt, y, expo = q$exposed) {
  X <- d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)]; set(X, j = "y", value = as.numeric(y)); set(X, j = "w", value = wt / mean(wt))
  mdl <- suppressWarnings(glm(FORM0, data = X[w > 0], weights = w, family = quasibinomial()))
  lp <- predict(mdl, newdata = FQ[expo], type = "link"); pp <- numeric(nrow(q)); pp[expo] <- plogis(lp); attr(pp, "lp") <- lp; attr(pp, "expo") <- expo; pp }
ev <- function(pp) { v <- summ(pp); c(v[1:8], avg_ben = v[["avg_ben"]], err8 = mean(abs(v[1:8] - TGT)), err7 = mean(abs(v[2:8] - TGT[2:8]))) }
hh_m <- function(m, d, y, expo) summ(fity(d, mixr(m, d), y, expo))[["hh"]]
share_for <- function(d, y, expo = q$exposed, target = 11.5) {
  lo <- hh_m(0, d, y, expo); hi <- hh_m(0.95, d, y, expo)
  if (lo >= target) return(0); if (hi <= target) return(NA_real_)
  uniroot(function(m) hh_m(m, d, y, expo) - target, c(0, 0.95), tol = 1e-4)$root }
scenB <- function(A, L, wt) { o <- A > L & wt > 0; 100 * weighted.mean(A[o] < 5000, wt[o]) }
mk <- function(lab, d, wt, A, L, expo = q$exposed) { v <- ev(fity(d, wt, A > L, expo))
  data.table(sample = lab, nonrep = round(100 * sum(wt[!d$rpt]) / sum(wt), 1), hh = v[["hh"]], pers = v[["pers"]], ben = v[["ben"]], children = v[["children"]], elderly = v[["elderly"]],
             disabled = v[["disabled"]], earnings = v[["earnings"]], nochild = v[["nochild"]], avg_ben = round(v[["avg_ben"]]), err8 = round(v[["err8"]], 2),
             over_in_svy = round(100 * weighted.mean(A > L, wt), 1), scenB = round(scenB(A, L, wt))) }
rnd <- function(D) { for (j in c("hh", "pers", "ben", "children", "elderly", "disabled", "earnings", "nochild")) set(D, j = j, value = round(D[[j]], 1)); D }

DEF <- list(
  "Dec 2019 limits $2,250/$3,500 (the comment)"   = list(a = function(d) d$fin + d$veh_c,                   l = function(d) d$lim),
  "FY2023 limits $2,750/$4,250"                    = list(a = function(d) d$fin + d$veh_c,                   l = function(d) d$lim23),
  "FY2023 limits, financial assets only"           = list(a = function(d) d$fin,                             l = function(d) d$lim23),
  "FY2023 limits, federal vehicle rule everywhere" = list(a = function(d) d$fin + d$veh_fed,                 l = function(d) d$lim23),
  "FY2023 limits, + annuities and other real estate" = list(a = function(d) d$fin + d$ann + d$reeq + d$veh_c, l = function(d) d$lim23),
  "FY2023 limits, + retirement accounts"           = list(a = function(d) d$fin + d$ret + d$veh_c,           l = function(d) d$lim23))

cat("USDA: hh 11.5, pers 12.9, ben 14.3, children 13.3, elderly 10.7, disabled 3.7, earnings 14.0, nochild 10.6, avg_ben 411; Scenario B: 25% of over-limit households hold under $5,000 (FY2023 limit).\n")
cat(sprintf("Equation sample: eligible reporters %.2fM; QC equation universe (FY2020) %.2fM; keeping every eligible reporter leaves %.1f%% to non-reporters.\n", Q[rpt == TRUE, sum(w)] / 1e6, QCU / 1e6, 100 * fill_share()))
cat("Columns: nonrep = share of the fitting sample's weight on units not reporting SNAP; err8 = mean absolute gap from USDA's eight figures; over_in_svy = share over the limit in the fitting sample; scenB = % of over-limit units in the sample holding under $5,000.\n")

# ================= 1 and 2: limit year and resource measure
cat("\n================ 1-2. LIMIT YEAR AND RESOURCE MEASURE ================\n")
SH <- list()
for (nm in names(DEF)) { A <- DEF[[nm]]$a(Q); L <- DEF[[nm]]$l(Q); y <- A > L
  s1 <- share_for(Q, y); so <- optimize(function(m) ev(fity(Q, mixr(m, Q), y))[["err8"]], c(0.2, 0.9), tol = 1e-3)$minimum; SH[[nm]] <- c(s1, so)
  R <- rbind(mk("reporters only", Q, fifelse(Q$rpt, Q$w, 0), A, L), mk("23% non-reporters, reporters kept", Q, mixr(0.23, Q), A, L),
             mk("every eligible reporter kept, rest non-reporters", Q, mixr(fill_share(), Q), A, L), mk("documented selection, as rebuilt", Q, Q$ws, A, L),
             if (!is.na(s1) && s1 > 0) mk(sprintf("share that gives 11.5%% (reporters kept)"), Q, mixr(s1, Q), A, L),
             mk(sprintf("share with the smallest gap, %.1f%% (reporters kept)", 100 * so), Q, mixr(so, Q), A, L),
             if (!is.na(s1) && s1 > 0) mk("same share, both groups by selection probability", Q, mixs(s1, Q), A, L),
             if (!is.na(s1) && s1 > 0) mk("same share, all at survey weight", Q, mixf(s1, Q), A, L))
  cat(sprintf("\n-- %s. Share of non-reporters that gives 11.5%%: %s\n", nm, if (is.na(s1)) "not reached at 95%" else if (s1 == 0) "reporters alone already give 11.5% or more" else sprintf("%.1f%%", 100 * s1)))
  print(rnd(R)) }

# ================= 3. universes
cat("\n================ 3. UNIVERSES (FY2023 limits, financial assets + state vehicle rules) ================\n")
yQ <- Q$fin + Q$veh_c > Q$lim23
QI <- E[!(st %in% NONB) & !pure_pa]                                                 # fitting sample with units over the federal income limits
UI <- U[rpt == TRUE & !(st %in% NONB) & st <= 56 & !pure_pa]                        # every reporting unit in a BBCE state, eligible in the simulation or not
yI <- QI$fin + QI$veh_c > QI$lim23; yU <- UI$fin + UI$veh_c > UI$lim23
ex_inc <- (q$bbce & q$PURE_PA != 1) %in% TRUE; ex_ppa <- (q$bbce & q$inc_ok) %in% TRUE
sI <- share_for(QI, yI); sInc <- share_for(Q, yQ, ex_inc); sPpa <- share_for(Q, yQ, ex_ppa)
R3 <- rbind(
  mk("fit with units over the federal income limits: reporters only", QI, fifelse(QI$rpt, QI$w, 0), QI$fin + QI$veh_c, QI$lim23),
  mk("fit on every reporting unit in BBCE states, any income, eligible or not", UI, UI$w, UI$fin + UI$veh_c, UI$lim23),
  mk("fit with units over the federal income limits: documented selection", QI, QI$ws, QI$fin + QI$veh_c, QI$lim23),
  mk(sprintf("fit with units over the federal income limits: %.1f%% gives 11.5%%", 100 * sI), QI, mixr(sI, QI), QI$fin + QI$veh_c, QI$lim23),
  mk("apply to QC households over the income limits too: reporters only", Q, fifelse(Q$rpt, Q$w, 0), Q$fin + Q$veh_c, Q$lim23, ex_inc),
  mk("apply to QC households over the income limits too: documented selection", Q, Q$ws, Q$fin + Q$veh_c, Q$lim23, ex_inc),
  mk(sprintf("apply to QC households over the income limits too: %.1f%% gives 11.5%%", 100 * sInc), Q, mixr(sInc, Q), Q$fin + Q$veh_c, Q$lim23, ex_inc),
  mk("apply to pure PA households too: documented selection", Q, Q$ws, Q$fin + Q$veh_c, Q$lim23, ex_ppa),
  mk(sprintf("apply to pure PA households too: %.1f%% gives 11.5%%", 100 * sPpa), Q, mixr(sPpa, Q), Q$fin + Q$veh_c, Q$lim23, ex_ppa))
print(rnd(R3))
cat(sprintf("QC FY2023 households in the application universe: as in the comment %.1f%% of all; with households over the income limits %.1f%%; with pure PA %.1f%%.\n",
    100 * q[exposed == TRUE, sum(FYWGT)] / tot$hh, 100 * q[ex_inc, sum(FYWGT)] / tot$hh, 100 * q[ex_ppa, sum(FYWGT)] / tot$hh))

# ================= 4. do the eight figures single out the sample?
cat("\n================ 4. EACH SAMPLE'S EQUATION SHIFTED TO GIVE 11.5% OF HOUSEHOLDS (constant only) ================\n")
cat("err7 = mean absolute gap from USDA's seven other figures (people, benefits, five groups). The constant shift is the change in log odds.\n")
shift_to <- function(pp, target = 11.5) { lp <- attr(pp, "lp"); expo <- attr(pp, "expo"); wq <- q$FYWGT[expo]
  dl <- uniroot(function(dd) 100 * sum(wq * plogis(lp + dd)) / tot$hh - target, c(-8, 8), tol = 1e-7)$root
  out <- numeric(nrow(q)); out[expo] <- plogis(lp + dl); attr(out, "delta") <- dl; out }
sh <- function(lab, d, wt, y) { pp <- shift_to(fity(d, wt, y)); v <- ev(pp)
  data.table(sample = lab, shift = round(attr(pp, "delta"), 2), pers = v[["pers"]], ben = v[["ben"]], children = v[["children"]], elderly = v[["elderly"]], disabled = v[["disabled"]],
             earnings = v[["earnings"]], nochild = v[["nochild"]], avg_ben = round(v[["avg_ben"]]), err7 = round(v[["err7"]], 2)) }
for (nm in names(DEF)[1:2]) { A <- DEF[[nm]]$a(Q); L <- DEF[[nm]]$l(Q); y <- A > L; s1 <- SH[[nm]][1]
  S4 <- rbind(sh("reporters only", Q, fifelse(Q$rpt, Q$w, 0), y), sh("23% non-reporters, reporters kept", Q, mixr(0.23, Q), y),
              sh("every eligible reporter kept, rest non-reporters", Q, mixr(fill_share(), Q), y), sh("documented selection", Q, Q$ws, y),
              sh("all eligible units at survey weight", Q, Q$w, y), sh("non-reporters only (selection weight)", Q, fifelse(Q$rpt, 0, Q$ws), y),
              sh(sprintf("%.1f%% non-reporters, reporters kept (no shift needed)", 100 * s1), Q, mixr(s1, Q), y))
  for (j in c("pers", "ben", "children", "elderly", "disabled", "earnings", "nochild")) set(S4, j = j, value = round(S4[[j]], 1))
  cat(sprintf("\n-- %s\n", nm)); print(S4) }
cat("For comparison (apply_2019_ria_equation_output.txt): the 2019 equation with its constant raised to give 11.5% on FY2023 QC gives people 10.7, children 9.0, elderly 13.6, earnings 10.2.\n")

# ================= 5. bootstrap
if (REPS > 0) {
  set.seed(20261205 + CHUNK); G <- c(0.40, 0.48, 0.56, 0.64, 0.72, 0.80, 0.88)
  bs <- t(replicate(REPS, { Eb <- E[sample(nrow(E), replace = TRUE)]; Eb[, p := select(Eb)]; Eb[, ws := w * p]; Qb <- Eb[!(st %in% NONB) & !pure_pa & fed_inc]
    y19 <- Qb$fin + Qb$veh_c > Qb$lim; y23 <- Qb$fin + Qb$veh_c > Qb$lim23
    h19 <- sapply(G, function(m) summ(fity(Qb, mixr(m, Qb), y19))[["hh"]]); h23 <- sapply(G, function(m) summ(fity(Qb, mixr(m, Qb), y23))[["hh"]])
    d23 <- ev(fity(Qb, Qb$ws, y23)); d19 <- ev(fity(Qb, Qb$ws, y19))
    c(share19 = 100 * approx(h19, G, 11.5, rule = 2)$y, share23 = 100 * approx(h23, G, 11.5, rule = 2)$y, doc_nonrep = 100 * Qb[, sum(ws[!rpt]) / sum(ws)],
      doc19_hh = d19[["hh"]], doc23_hh = d23[["hh"]], doc23_eld = d23[["elderly"]], doc23_err8 = d23[["err8"]],
      rep23_hh = summ(fity(Qb, fifelse(Qb$rpt, Qb$w, 0), y23))[["hh"]], m23pct_23 = summ(fity(Qb, mixr(0.23, Qb), y23))[["hh"]],
      fill23 = summ(fity(Qb, mixr(1 - Qb[rpt == TRUE, sum(w)] / QCU, Qb), y23))[["hh"]]) }))
  cat(sprintf("\n================ 5. BOOTSTRAP (%d draws of eligible units, selection rerun each time): 2.5%%, 50%%, 97.5%% ================\n", REPS))
  print(round(apply(bs, 2, quantile, c(.025, .5, .975)), 1))
  saveRDS(bs, BOOT_RDS)
}
