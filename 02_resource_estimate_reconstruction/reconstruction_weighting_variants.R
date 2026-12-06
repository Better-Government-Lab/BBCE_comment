# Which fitting samples reproduce the Department's weighted figures with nothing tuned? Runs the shared code of
# state_estimates_check.R and fits the equation on samples that use the official SIPP weights (times the rebuilt selection
# probability where the model selects) or no weights. The 58 and 65 percent samples are shown for reference. Gives the
# 55 percent end of the 55 to 66 percent range (Tables C3 and C4).
# Usage: cd 02_resource_estimate_reconstruction; Rscript reconstruction_weighting_variants.R <same eight arguments as
#   rebuild_usda_model_dec2019.R>
# Reads: as rebuild_usda_model_dec2019.R, and state_estimates_check.R (run as text).
# Writes: prints to the console; saved as outputs/reconstruction_weighting_variants_output.txt.
suppressPackageStartupMessages(library(data.table))
ARGS <- commandArgs(TRUE)
src <- readLines("state_estimates_check.R"); stop_at <- grep("^wcor <- function", src)
invisible(capture.output(eval(parse(text = src[6:stop_at]))))
a <- ARGS; options(width = 250)
Q[, lim23 := fifelse(eod, 4250, 2750)]
qa <- fread(a[4], showProgress = FALSE, select = c("YRMONTH", qcols))[YRMONTH <= 202002 & STATE <= 56]
qa[, k := fifelse(STATE == 2L, 3L, fifelse(STATE == 15L, 5L, 1L))]; qa[, pov := ceiling((FP[k] + FP[k + 1L] * (FSUSIZE - 1)) / 12)]
qa[, `:=`(eod = FSNELDER > 0 | FSNDIS > 0, gp = 100 * FSGRINC / pov, np = 100 * fcoalesce(as.numeric(FSNETINC), 0) / pov)]; qa[, wq := FYWGT * 18631929 / sum(FYWGT)]
QCU <- qa[!(STATE %in% NONB) & PURE_PA != 1 & fifelse(eod, np <= 100, gp <= 130 & np <= 100), sum(wq)]
fity <- function(d, wt, y) { X <- d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)]; set(X, j = "y", value = as.numeric(y)); set(X, j = "w", value = wt / mean(wt))
  mdl <- suppressWarnings(glm(FORM0, data = X[w > 0], weights = w, family = quasibinomial())); pp <- numeric(nrow(q)); pp[q$exposed] <- predict(mdl, newdata = FQ[q$exposed], type = "response"); pp }
mk <- function(lab, wt, A, L) { v <- summ(fity(Q, wt, A > L)); o <- A > L & wt > 0
  data.table(sample = lab, nonrep = round(100 * sum(wt[!Q$rpt]) / sum(wt), 1), hh = round(v[["hh"]], 1), pers = round(v[["pers"]], 1), ben = round(v[["ben"]], 1), children = round(v[["children"]], 1),
             elderly = round(v[["elderly"]], 1), disabled = round(v[["disabled"]], 1), earnings = round(v[["earnings"]], 1), nochild = round(v[["nochild"]], 1), avg_ben = round(v[["avg_ben"]]),
             gap8 = round(mean(abs(v[1:8] - TGT)), 2), maxgap = round(max(abs(v[1:8] - TGT)), 1), under5k = round(100 * weighted.mean(A[o] < 5000, wt[o]))) }
fill <- mixr(1 - Q[rpt == TRUE, sum(w)] / QCU)                       # every eligible reporter at survey weight; non-reporters fill the rest of QC's count
cat("USDA: hh 11.5, pers 12.9, ben 14.3, children 13.3, elderly 10.7, disabled 3.7, earnings 14.0, nochild 10.6, avg_ben 411; under $5,000 among over-limit households 25%.\n")
cat("gap8 = mean absolute gap from the eight figures (points); maxgap = largest; under5k = % of over-limit units in the sample holding under $5,000.\n")
cat(sprintf("Equation sample: eligible reporters %.2fM (survey weight); non-reporters %.2fM (survey weight), %.2fM selected by the rebuilt model; reporters selected %.2fM. Unweighted: %d reporters, %d non-reporters.\n",
    Q[rpt == TRUE, sum(w)] / 1e6, Q[rpt == FALSE, sum(w)] / 1e6, Q[rpt == FALSE, sum(ws)] / 1e6, Q[rpt == TRUE, sum(ws)] / 1e6, Q[rpt == TRUE, .N], Q[rpt == FALSE, .N]))
for (yr in c("December 2019 limits ($2,250/$3,500)", "FY2023 limits ($2,750/$4,250)")) {
  A <- Q$fin + Q$veh_c; L <- if (grepl("2019", yr)) Q$lim else Q$lim23
  R <- rbind(
    mk("A1 reporters only, survey weights", fifelse(Q$rpt, Q$w, 0), A, L),
    mk("A2 reporters only, unweighted", fifelse(Q$rpt, 1, 0), A, L),
    mk("B1 all eligible units, survey weights", Q$w, A, L),
    mk("B2 all eligible units, unweighted", rep(1, nrow(Q)), A, L),
    mk("C1 model as documented: survey weight x selection probability", Q$ws, A, L),
    mk("C2 model as documented, no survey weights: selection probability", Q$p, A, L),
    mk("D1 every eligible reporter (survey weight) + non-reporters the model selects (survey weight x probability)", fifelse(Q$rpt, Q$w, Q$ws), A, L),
    mk("D2 same, no survey weights", fifelse(Q$rpt, 1, Q$p), A, L),
    mk("E1 every eligible reporter + non-reporters scaled so the sample equals QC's count", fill, A, L),
    mk("tuned: 57.7% non-reporters (reporters kept)", mixr(0.577), A, L),
    mk("tuned: 65.2% non-reporters (reporters kept)", mixr(0.652), A, L))
  cat(sprintf("\n================ %s ================\n", yr)); print(R) }
