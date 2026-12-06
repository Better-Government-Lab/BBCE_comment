# Splits the step for the newer survey (+5.0 points at 52 percent non-reporters) into the change in non-reporters' measured
# assets (+4.7) and the change in reporters' (+0.3): part of the decomposition of the rise from 4.1 to 11.5 percent (Part 2).
# Usage: cd 02_resource_estimate_reconstruction; Rscript decompose_rise_4.1_to_11.5.R <same eight arguments as
#   rebuild_usda_model_dec2019.R>. Run rebuild_usda_model_aug2009.R (broad asset list) first.
# Reads: state_estimates_check.R (run as text, for the December 2019 sample) and data/rebuild_2009.rds (from
#   rebuild_usda_model_aug2009.R).
# Writes: prints to the console; saved as outputs/decompose_rise_4.1_to_11.5_output.txt.
# Note: the equation is fit on pooled samples, reporters from one survey and non-reporters (weighted as the model picks them)
#   from the other, at 48 and 52 percent of the weight, and applied to FY2023 QC; over-limit status uses each survey's own limit.
suppressPackageStartupMessages(library(data.table)); ARGS <- commandArgs(TRUE)
src <- readLines("state_estimates_check.R"); stop_at <- grep("^wcor <- function", src)
invisible(capture.output(eval(parse(text = src[6:stop_at]))))
Q19 <- Q; Q09 <- readRDS("data/rebuild_2009.rds")$Q
part <- function(d, rep) { x <- d[rpt == rep]; x[, `:=`(y = as.numeric(fin + veh_c > lim), wt = if (rep) w else ws)]; x[, wt := wt / sum(wt)]
  x[, .(n, has_child, eld, dis, earn, ss, ssi, tanf, gross_pct, y, wt)] }
fitpool <- function(R, N, m = 0.52) { R <- copy(R)[, wt := wt * (1 - m)]; N <- copy(N)[, wt := wt * m]; d <- rbind(R, N)
  X <- d[, feat(n, has_child, eld, dis & !eld, earn > 0, ss, ssi, tanf, gross_pct)]; X[, `:=`(y = d$y, w = d$wt / mean(d$wt))]
  mdl <- suppressWarnings(glm(FORM0, data = X, weights = w, family = quasibinomial()))
  pp <- numeric(nrow(q)); pp[q$exposed] <- predict(mdl, newdata = FQ[q$exposed], type = "response")
  c(in_sample = 100 * sum(d$y * d$wt) / sum(d$wt), fy2023_hh = summ(pp)[["hh"]]) }
R09 <- part(Q09, TRUE); N09 <- part(Q09, FALSE); R19 <- part(Q19, TRUE); N19 <- part(Q19, FALSE)
res <- rbind("2009 reporters + 2009 non-reporters" = fitpool(R09, N09), "2009 reporters + 2019 non-reporters" = fitpool(R09, N19),
             "2019 reporters + 2009 non-reporters" = fitpool(R19, N09), "2019 reporters + 2019 non-reporters" = fitpool(R19, N19))
print(round(res, 1))
b <- res[, "fy2023_hh"]
cat(sprintf("\nNewer-survey step at 52%% non-reporters: %+.1f points. Non-reporters' change alone: %+.1f (with 2009 reporters) or %+.1f (with 2019 reporters); reporters' change alone: %+.1f (with 2009 non-reporters) or %+.1f (with 2019 non-reporters).\n",
  b[4] - b[1], b[2] - b[1], b[4] - b[3], b[3] - b[1], b[4] - b[2]))
cat(sprintf("Averaging the two orders: non-reporters %+.1f, reporters %+.1f.\n", ((b[2] - b[1]) + (b[4] - b[3])) / 2, ((b[3] - b[1]) + (b[4] - b[2])) / 2))
