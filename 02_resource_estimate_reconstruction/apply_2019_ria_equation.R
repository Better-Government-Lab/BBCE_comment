# Applies the resource equation printed in the 2019 RIA (docket FNS-2018-0037-0002, Appendix A, Table V.2, fit on the August
# 2009 SIPP) to QC households: FY2016, to check it against the 2019 RIA's figures, and FY2023, for Appendix B (4.4 percent).
# Usage: cd 02_resource_estimate_reconstruction; Rscript apply_2019_ria_equation.R qc_pub_fy2016.csv qc_pub_fy2023.csv
#   inputs/state_vehicle_rules.csv [eldgross]
# Reads: the two QC files (CSV, from 00_data_prep/qc_to_csv.R or snapqcdata.net) and the state vehicle rules. The coefficients
#   are typed into this script.
# Writes: prints to the console; saved as outputs/apply_2019_ria_equation_output.txt.
# Note: two coefficients cannot be read from the printed table: the constant (printed 0.000) and age squared (printed 1.001, so
#   anywhere from 0.0005 to 0.0015). Both are set so that FY2016 QC returns the 2019 RIA's figures; the other figures are checks.
suppressMessages(library(data.table))
a <- commandArgs(TRUE); ELDGROSS <- length(a) >= 4 && a[4] == "eldgross"
OR <- c(midwest = 1.510, south = 1.056, west = 0.356, vg = 2.121, veh_all = 1.966, veh_most = 1.305, vg_veh_all = 0.198, k_u5 = 1.450, k_517 = 0.611, k_mix = 0.853, k_3p = 0.487,
        elderly = 1.114, sfem = 0.482, size = 1.265, size2 = 0.989, age = 0.972, age2 = 1.001, l_earn = 0.709, l_ssi = 0.387, l_ss = 0.641, l_ast = 0.936, l_shel = 1.055,
        nilf = 1.337, ft = 0.935, no_earn = 1.240, no_ssi = 46.42, no_ss = 1.670, no_ast = 0.250, no_shel = 1.230, mw_vg = 2.287, s_vg = 1.904, w_vg = 8.265)
B <- log(OR)
MW <- c(17, 18, 26, 39, 55, 19, 20, 27, 29, 31, 38, 46); SO <- c(10, 11, 12, 13, 24, 37, 45, 51, 54, 1, 21, 28, 47, 5, 22, 40, 48); NE <- c(9, 23, 25, 33, 44, 50, 34, 36, 42)
# BBCE gross income limits (percent of poverty) by FIPS. FY2016 from USDA's BBCE chart as remembered and checked against the QC income distribution; FY2023 likewise.
G <- list("2016" = c("6" = 200, "10" = 200, "11" = 200, "12" = 200, "15" = 200, "24" = 200, "25" = 200, "26" = 200, "30" = 200, "32" = 200, "37" = 200, "38" = 200, "53" = 200, "55" = 200,
                     "4" = 185, "9" = 185, "23" = 185, "33" = 185, "34" = 185, "41" = 185, "44" = 185, "50" = 185, "17" = 165, "27" = 165, "35" = 165, "48" = 165, "19" = 160, "42" = 160, "36" = 150,
                     "1" = 130, "8" = 130, "13" = 130, "16" = 130, "21" = 130, "28" = 130, "31" = 130, "39" = 130, "40" = 130, "45" = 130, "54" = 130),
          "2023" = c("6" = 200, "8" = 200, "9" = 200, "10" = 200, "11" = 200, "12" = 200, "15" = 200, "21" = 200, "22" = 200, "24" = 200, "25" = 200, "26" = 200, "27" = 200, "30" = 200, "32" = 200,
                     "33" = 200, "35" = 200, "37" = 200, "38" = 200, "41" = 200, "42" = 200, "51" = 200, "53" = 200, "54" = 200, "55" = 200, "4" = 185, "23" = 185, "34" = 185, "44" = 185, "50" = 185,
                     "17" = 165, "31" = 165, "48" = 165, "19" = 160, "36" = 150, "1" = 130, "13" = 130, "16" = 130, "18" = 130, "39" = 130, "40" = 130, "45" = 130))
ALIM <- list("2016" = c(16, 26, 48, 31, 23), "2023" = c(16, 18, 48, 31))        # BBCE states with an asset limit
veh <- fread(a[3])[, .(STATENAME = state_name, veh_rule)]

prep <- function(file, yr) {
  h <- names(fread(file, nrows = 0)); np <- max(as.integer(sub("AGE", "", grep("^AGE[0-9]+$", h, value = TRUE))))
  pv <- as.vector(outer(c("AGE", "SEX", "REL", "FSAFIL", "EMPSTA", "EMPSTB"), 1:np, paste0))
  q <- fread(file, showProgress = FALSE, select = c("STATE", "STATENAME", "FYWGT", "FSUSIZE", "FSNKID", "FSNELDER", "FSNDIS", "FSEARN", "FSSSI", "FSSOCSEC", "FSOTHUN", "FSSLTEXP", "FSGRINC", "FSNETINC",
                                                    "FSBEN", "PURE_PA", "NETSCRN", "GROSSCRN", "CAT_ELIG", pv))
  q <- q[STATE <= 56]
  m <- function(v) as.matrix(q[, paste0(v, 1:np), with = FALSE])
  age <- m("AGE"); inu <- (m("FSAFIL") == 1) %in% TRUE; dim(inu) <- dim(age); inu <- inu & !is.na(age)
  sex <- m("SEX"); rel <- m("REL"); ea <- m("EMPSTA"); eb <- m("EMPSTB")
  kid <- inu & age < 18; adu <- inu & age >= 18; pr <- inu & age >= 18 & age <= 59
  hd <- inu & (rel == 1) %in% TRUE; dim(hd) <- dim(age); first <- function(M) { j <- max.col(M, ties.method = "first"); j[rowSums(M) == 0] <- NA; j }
  hj <- first(hd); hj[is.na(hj)] <- first(inu)[is.na(hj)]; hj[is.na(hj)] <- 1L
  q[, `:=`(nk = rowSums(kid), n_u5 = rowSums(kid & age < 5), n_517 = rowSums(kid & age >= 5), n_ad = rowSums(adu), fem1 = rowSums(adu & (sex == 2) %in% TRUE) == 1,
           nilf = rowSums(pr & (ea == 1) %in% TRUE) > 0, ft = rowSums(pr & (eb == 5) %in% TRUE) > 0, hage = fcoalesce(as.numeric(age[cbind(seq_len(nrow(age)), hj)]), 40))]
  q[, `:=`(k_u5 = nk %in% 1:2 & n_517 == 0, k_517 = nk %in% 1:2 & n_u5 == 0, k_mix = nk == 2 & n_u5 == 1 & n_517 == 1, k_3p = nk >= 3, elderly = FSNELDER > 0, sfem = n_ad == 1 & fem1 & nk > 0,
           midwest = STATE %in% MW, south = STATE %in% SO, west = !(STATE %in% c(MW, SO, NE)))]
  q[, pov := as.numeric(NETSCRN)]; q[, eod := FSNELDER > 0 | FSNDIS > 0]
  q[, inc_ok := fifelse(eod, fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN, FSGRINC <= GROSSCRN & fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN)]
  if (ELDGROSS) q[, inc_ok := fifelse(FSNDIS > 0, fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN, FSGRINC <= GROSSCRN & fcoalesce(as.numeric(FSNETINC), 0) <= NETSCRN)]   # diagnostic: gross test also applied to elderly units
  g <- G[[yr]]; q[, glim := g[as.character(STATE)]]; q[, bbce := !is.na(glim)]; q[, alim := STATE %in% ALIM[[yr]]]
  q[, exposed := (bbce & PURE_PA != 1 & inc_ok) %in% TRUE]
  q <- merge(q, veh, by = "STATENAME", all.x = TRUE); q
}
lp <- function(q, vgdef, vehdef, ast, pct, b2) {
  vg <- switch(vgdef, g185 = q$glim >= 185, g200 = q$glim >= 200, g131 = q$glim > 130, noal = !q$alim, g160 = q$glim >= 160) %in% TRUE
  va <- q$veh_rule == "all_excluded"
  vm <- if (vehdef == "narrow") q$veh_rule %in% c("per_adult", "per_driver", "tx", "or_equity", "per_parent") else !(q$veh_rule %in% c("all_excluded", "excess_each"))
  lg <- function(x) { r <- x / q$pov * (if (pct) 100 else 1); ifelse(x > 0, log(r), 0) }
  ai <- if (ast) q$FSOTHUN else 0 * q$FSOTHUN
  x <- B[["midwest"]] * q$midwest + B[["south"]] * q$south + B[["west"]] * q$west + B[["vg"]] * vg + B[["veh_all"]] * va + B[["veh_most"]] * vm + B[["vg_veh_all"]] * (vg & va) +
    B[["k_u5"]] * q$k_u5 + B[["k_517"]] * q$k_517 + B[["k_mix"]] * q$k_mix + B[["k_3p"]] * q$k_3p + B[["elderly"]] * q$elderly + B[["sfem"]] * q$sfem +
    B[["size"]] * q$FSUSIZE + B[["size2"]] * q$FSUSIZE^2 + B[["age"]] * q$hage + b2 * q$hage^2 +
    B[["l_earn"]] * lg(q$FSEARN) + B[["l_ssi"]] * lg(q$FSSSI) + B[["l_ss"]] * lg(q$FSSOCSEC) + B[["l_ast"]] * lg(ai) + B[["l_shel"]] * lg(q$FSSLTEXP) +
    B[["nilf"]] * q$nilf + B[["ft"]] * q$ft + B[["no_earn"]] * (q$FSEARN <= 0) + B[["no_ssi"]] * (q$FSSSI <= 0) + B[["no_ss"]] * (q$FSSOCSEC <= 0) + B[["no_ast"]] * (ai <= 0) +
    B[["no_shel"]] * (q$FSSLTEXP <= 0) + B[["mw_vg"]] * (q$midwest & vg) + B[["s_vg"]] * (q$south & vg) + B[["w_vg"]] * (q$west & vg)
  x
}
groups <- list(children = quote(FSNKID > 0), elderly = quote(FSNELDER > 0), disabled = quote(FSNDIS > 0), earnings = quote(FSEARN > 0), nochild = quote(FSNKID == 0))
summ <- function(q, x, c0) { p <- ifelse(q$exposed, plogis(c0 + x), 0); w <- q$FYWGT
  c(hh = 100 * sum(w * p) / sum(w), pers = 100 * sum(w * p * q$FSUSIZE) / sum(w * q$FSUSIZE), ben = 100 * sum(w * p * q$FSBEN) / sum(w * q$FSBEN),
    sapply(groups, function(e) { i <- q[, eval(e)]; 100 * sum(w[i] * p[i]) / sum(w[i]) }), avg_ben = sum(w * p * q$FSBEN) / sum(w * p)) }
solve_c <- function(q, x, target, which = "hh") uniroot(function(c0) summ(q, x, c0)[[which]] - target, c(-40, 10), tol = 1e-6)$root

q16 <- prep(a[1], "2016"); q23 <- prep(a[2], "2023")
T16 <- c(hh = 4.1, pers = 3.8, ben = 3.9, children = 3.4, elderly = 5.8, disabled = 1.3, earnings = 3.9, nochild = 4.6)
T26 <- c(hh = 11.5, pers = 12.9, ben = 14.3, children = 13.3, elderly = 10.7, disabled = 3.7, earnings = 14.0, nochild = 10.6)
for (nm in c("q16", "q23")) { q <- get(nm); w <- q$FYWGT
  cat(sprintf("%s: households %.3fM; in BBCE states %.1f%%; pure PA %.1f%%; fail federal income tests (BBCE states, not pure PA) %.2f%%; in the equation's universe %.1f%%\n", nm, sum(w) / 1e6,
              100 * sum(w[q$bbce]) / sum(w), 100 * sum(w[q$PURE_PA == 1]) / sum(w), 100 * sum(w[q$bbce & q$PURE_PA != 1 & !q$inc_ok]) / sum(w), 100 * sum(w[q$exposed]) / sum(w)))
  f <- q$bbce & q$PURE_PA != 1 & !q$inc_ok
  cat("   income failures by group:", paste(sprintf("%s %.1f", names(groups), sapply(groups, function(e) { i <- q[, eval(e)]; 100 * sum(w[i & f]) / sum(w[i]) })), collapse = "; "), "\n") }
cat("2019 analysis, income: all 4.9; children 4.1; elderly 7.4; disabled 3.1; earnings 8.6; no children 5.5\n\n")

grid <- CJ(vgdef = c("g185", "g200", "g160", "g131", "noal"), vehdef = c("narrow", "wide"), ast = c(FALSE, TRUE), pct = c(FALSE, TRUE), cal = c("constant only", "constant + age2"), sorted = FALSE)
res <- rbindlist(lapply(seq_len(nrow(grid)), function(i) { s <- grid[i]
  f16 <- function(b2) { x <- lp(q16, s$vgdef, s$vehdef, s$ast, s$pct, b2); c0 <- solve_c(q16, x, 4.1); list(x = x, c0 = c0, v = summ(q16, x, c0)) }
  if (s$cal == "constant only") b2 <- log(1.001) else {
    lo <- log(1.0005); hi <- log(1.0015); e <- function(b) f16(b)$v[["elderly"]] - 5.8
    b2 <- if (e(lo) * e(hi) < 0) uniroot(e, c(lo, hi), tol = 1e-8)$root else if (abs(e(lo)) < abs(e(hi))) lo else hi }
  r <- f16(b2); v23 <- summ(q23, lp(q23, s$vgdef, s$vehdef, s$ast, s$pct, b2), r$c0)
  wi <- q16[, 100 * sum(FYWGT[STATE == 55] * ifelse(exposed, plogis(r$c0 + r$x), 0)[STATE == 55]) / sum(FYWGT[STATE == 55])]
  chk <- setdiff(names(T16), if (s$cal == "constant only") "hh" else c("hh", "elderly"))
  data.table(s, const = round(r$c0, 2), age2 = round(b2, 5), t(round(r$v[1:8], 1)), wi16 = round(wi, 1), err16 = round(mean(abs(r$v[chk] - T16[chk])), 2),
             setnames(as.data.table(t(round(v23, 1))), paste0(names(v23), "_23"))) }))
options(width = 250)
cat("FY2016 fit for every reading of the undefined terms (2019 analysis: households 4.1, people 3.8, benefits 3.9, children 3.4, elderly 5.8, disabled 1.3, earnings 3.9, no children 4.6; Wisconsin 5.3)\n")
cat("vgdef: which BBCE states are 'very generous' (gross limit >= 185, = 200, >= 160, > 130, or no asset limit). vehdef: which vehicle rules count as excluding 'most' vehicles.\n")
cat("ast: other unearned income stands in for asset income. pct: logs of percent of poverty instead of the ratio. err16: mean absolute error on the figures not used to set parameters.\n\n")
print(res[order(err16)], nrows = 200)
best <- res[order(err16)][1:10]
cat("\nFY2023 households over the limit under the 2019 equation: all readings, range", paste(range(res$hh_23), collapse = " to "), "; median", median(res$hh_23), "\n")
cat("  ten best-fitting readings on FY2016: range", paste(range(best$hh_23), collapse = " to "), "\n")
b <- res[order(err16)][1]
cat(sprintf("\nBest-fitting reading: very generous = %s, most vehicles = %s, asset income stand-in = %s, percent logs = %s, %s; constant %.2f, age squared %.5f\n", b$vgdef, b$vehdef, b$ast, b$pct, b$cal, b$const, b$age2))
x16 <- lp(q16, b$vgdef, b$vehdef, b$ast, b$pct, b$age2); x23 <- lp(q23, b$vgdef, b$vehdef, b$ast, b$pct, b$age2)
out <- rbind("FY2016, 2019 analysis" = c(T16, avg_ben = NA), "FY2016, this script" = summ(q16, x16, b$const), "FY2023, 2019 equation" = summ(q23, x23, b$const), "FY2023, 2026 analysis" = c(T26, avg_ben = 411))
print(round(out, 1))
cat("\nOther constants, best-fitting reading. Each row sets the constant so FY2016 households come out at the stated figure, then applies it to FY2023:\n")
for (t in c(3.0, 3.5, 4.1, 4.7, 5.5, 7.0, 11.5)) { c0 <- solve_c(q16, x16, t); v <- summ(q23, x23, c0)
  cat(sprintf("  FY2016 households %.1f%% (constant %.2f): FY2023 households %.1f%%, people %.1f%%, elderly %.1f%%, children %.1f%%\n", t, c0, v[["hh"]], v[["pers"]], v[["elderly"]], v[["children"]])) }
c0 <- solve_c(q23, x23, 11.5); v <- summ(q23, x23, c0)
cat(sprintf("\nConstant needed for FY2023 households to reach 11.5%%: %.2f (against %.2f). With it: people %.1f, benefits %.1f, children %.1f, elderly %.1f, disabled %.1f, earnings %.1f, no children %.1f\n",
            c0, b$const, v[["pers"]], v[["ben"]], v[["children"]], v[["elderly"]], v[["disabled"]], v[["earnings"]], v[["nochild"]]))
cat("\nWhy FY2023 differs from FY2016 under the same equation (shares of households):\n")
for (nm in c("q16", "q23")) { q <- get(nm); w <- q$FYWGT
  cat(sprintf("  %s: in the equation's universe %.1f%%; elderly %.1f%%; with earnings %.1f%%; with SSI %.1f%%; with children %.1f%%; mean age of head %.1f; in 200%% states %.1f%%\n", nm, 100 * sum(w[q$exposed]) / sum(w),
              100 * sum(w[q$FSNELDER > 0]) / sum(w), 100 * sum(w[q$FSEARN > 0]) / sum(w), 100 * sum(w[q$FSSSI > 0]) / sum(w), 100 * sum(w[q$FSNKID > 0]) / sum(w), weighted.mean(q$hage, w), 100 * sum(w[(q$glim >= 200) %in% TRUE]) / sum(w))) }
