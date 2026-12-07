# How many states would move to a higher cost share if BBCE ended: Table C2 and the 10,000 simulations in Part 1 and Appendix A.
# Each simulation draws each state's payment error rate (in one version from its own FY2022-2025 rates, in the other from a
# model of state rates), the rule's caseload effects (from 1_resample_caseload_effects.R), and the errors of a newly applied
# asset test (from the nine states that applied the federal test in FY2022 and FY2023, weighted by benefits), then compares each
# state's cost share with and without the rule. State policy as it stands now: Idaho and Indiana have ended BBCE, and Louisiana
# applies the federal asset limit (no asset-test errors added). One version uses FY2023-24 policy instead, for comparison.
# Usage (from the repository root): Rscript 01_error_rates_and_cost_shares/cost_share_simulation/2_simulate_cost_share.R
#   01_error_rates_and_cost_shares/cost_share_simulation
# Reads: in this folder, caseload_draws.rds, caseload_point_estimates.csv, state_inputs.csv and fns_benefits_fy2025.csv; in the
#   folder above, removal_by_year_states.csv and removal_pooled_fy2023_2024_current_policy.csv (from
#   caseload_effects_by_year_states.R); snap_policy/analyses/bbce_asset_errors/results/tab_non_bbce_states_recent_years.csv and
#   inputs/benefits_by_state_fy2024.csv; 00_qc_analysis_file/additional_data/fns_payment_error_rates_fy2017.csv to _fy2025.csv.
# Writes: simulation_results.csv, simulation_results_own_rates.csv, simulation_by_state.csv, simulation_by_state_own_rates.csv
#   and simulation_main_draws.csv in this folder; prints a summary, saved as 2_output.txt. Its first line checks Table C2.
# Note: thresholds are 6, 8 and 10 percent; each step is 5 percentage points of benefit costs (section 10105, Public Law 119-21).
suppressMessages(library(data.table)); options(width = 220)
OUT <- normalizePath(commandArgs(trailingOnly = TRUE)[1]); SE <- dirname(OUT); N <- 10000; SEED <- 20261130
H <- paste0(file.path(SE, "snap_policy", "analyses", "bbce_asset_errors"), "/")       # tables written by bbce_asset_errors.R
QC <- paste0(file.path(dirname(SE), "00_qc_analysis_file", "additional_data"), "/")     # FNS official payment error rates by state

# ---- inputs
rd <- function(y, f = sprintf("%sfns_payment_error_rates_fy%d.csv", QC, y)) { x <- fread(f); x <- x[, c(1, ncol(x)), with = FALSE]; setnames(x, c("state", "r")); x[, `:=`(y = y, r = as.numeric(r))][] }
R <- rbindlist(c(lapply(c(2017:2019, 2022:2024), rd), list(rd(2025))))
ben <- fread(file.path(OUT, "fns_benefits_fy2025.csv"))[!state %in% c("NERO", "MARO", "SERO", "MWRO", "SWRO", "MPRO", "WRO")][, benefits := as.numeric(benefits_fy2025)]
stopifnot(nrow(ben) == 53, sum(ben$benefits) == 95757193976)
pt <- fread(file.path(OUT, "caseload_point_estimates.csv")); D <- readRDS(file.path(OUT, "caseload_draws.rds"))$draws
inp <- fread(file.path(OUT, "state_inputs.csv"))      # by state: policy, own asset limit, resource share of error dollars, asset-test errors used in Table C2
by_year <- fread(file.path(SE, "removal_by_year_states.csv"))
cur <- fread(file.path(SE, "removal_pooled_fy2023_2024_current_policy.csv"))
nine <- fread(paste0(H, "results/tab_non_bbce_states_recent_years.csv"))[fiscal_year >= 2022]
w9 <- fread(paste0(H, "inputs/benefits_by_state_fy2024.csv"))[, .(state, w = as.numeric(benefits))]
nine <- merge(nine, w9, by = "state"); nine[, `:=`(s = resource_share_all / 100, p = resource_pp_all)]
stopifnot(uniqueN(nine$state) == 9, nrow(nine) == 18)

# The 40 BBCE states of FY2023-24 in the QC file, less Indiana. Idaho, which has also ended BBCE, is kept in x and dropped by policy = "current" (its
# effect is set to 0), leaving 39 jurisdictions. Alaska, Hawaii, Guam and the Virgin Islands are not in the file.
x <- merge(inp[bbce == TRUE & state != "Indiana"], pt[, .(state, cl = effect, lost = benefits_lost)], by = "state")
x <- merge(x, ben[, .(state, benefits)], by = "state"); x <- merge(x, dcast(R, state ~ y, value.var = "r"), by = "state"); k <- nrow(x); stopifnot(k == 40)
share <- function(r) { r <- round(r, 2); 5 * ((r >= 6) + (r >= 8) + (r >= 10)) }

# check: Table C2, on current policy (Idaho out; Louisiana's caseload effect at the federal limit, no asset-test errors)
lz <- cur[match("Louisiana", state)]
e_c2 <- x$cl + x$q_c2; e_c2[x$state == "Idaho"] <- 0; e_c2[x$state == "Louisiana"] <- lz$leave_on_income + lz$leave_on_assets + lz$cliff
st <- share(x$`2025` + e_c2) - share(x$`2025`)
cat("Table C2 check: states up", sum(st > 0), "(10 in Table C2); cost $", round(sum(st / 100 * x$benefits) / 1e6), "million (830 in Table C2)\n"); cat(paste(x$state[st > 0], collapse = ", "), "\n")
st24 <- share(x$`2024` + e_c2) - share(x$`2024`); cat("On FY2024 official rates: up", sum(st24 > 0), " cost $", round(sum(st24 / 100 * x$benefits) / 1e6), "million:", paste(x$state[st24 > 0], collapse = ", "), "\n")

i39 <- x$state != "Idaho"; cat("Table C2 effect, benefit-weighted over the 39 jurisdictions:", round(sum(e_c2[i39] * x$benefits[i39]) / sum(x$benefits[i39]), 3), "
")
# ---- caseload effects: sampling noise, shrinkage, shared uncertainty
d40 <- D[state %in% x$state]
noise <- d40[, .(v_qc = var(effect_qc_only), v_sipp = var(effect_sipp_only), v_all = var(effect), lost = mean(benefits_lost)), by = state]
noise <- noise[match(x$state, state)]
grp <- x$cl; mu0 <- mean(x$cl); tau2 <- max(0, var(x$cl) - mean(noise$v_qc)); rel <- tau2 / (tau2 + noise$v_qc)
shr <- mu0 + rel * (x$cl - mu0)
Dm <- dcast(d40, draw ~ state, value.var = "effect"); Dm <- as.matrix(Dm[, x$state, with = FALSE]); shared_dev <- rowMeans(Dm) - mean(rowMeans(Dm))
yr <- by_year[state %in% x$state, .(e = mean(leave_on_income + leave_on_assets + cliff)), by = fiscal_year]; yr_dev <- yr$e - mean(yr$e)
cat("\nCaseload effect (Steps 1-3): mean of states", round(mu0, 3), " SD across states", round(sd(x$cl), 3), " median sampling SE", round(median(sqrt(noise$v_qc)), 3),
    "\n  part of the differences between states that is real: SD", round(sqrt(tau2), 3), " reliability", round(mean(rel), 2), " shared uncertainty SD", round(sd(shared_dev), 3), " by year:", paste(yr$fiscal_year, round(yr$e, 2)), "\n")
ns <- D[state == "All states"]; cat("  national, all states: 95% range", round(quantile(ns$effect, c(.025, .975)), 3), " survey factor", round(quantile(ns$nf, c(.025, .5, .975)), 2), "\n")
wt <- x$benefits / sum(x$benefits)

# ---- state rates
rate_model <- function(ys, log_scale, cap) {
  M <- as.matrix(x[, as.character(ys), with = FALSE]); M[M > cap] <- NA; if (log_scale) M <- log(M)
  mu <- rowMeans(M, na.rm = TRUE); ye <- colMeans(M - mu, na.rm = TRUE); E <- sweep(M - mu, 2, ye); n <- rowSums(is.finite(M))
  list(mu = mu, ye = ye, e = as.vector(E[is.finite(E) & n[row(E)] >= 3]) * sqrt(length(ys) / (length(ys) - 1)), n = n, log = log_scale)
}

sim <- function(label, ys = 2022:2025, log_scale = TRUE, cap = 20, center = "mean", shift = 0, asset = "separate", donors = NULL, method = "mean", scale_asset = 1,
                rates = NULL, policy = "current", keep = FALSE) {
  set.seed(SEED)
  MM <- as.matrix(x[, as.character(ys), with = FALSE]); o <- rate_model(ys, log_scale, cap); dn <- if (is.null(donors)) copy(nine) else nine[!state %in% donors]
  X <- x; cl <- shr; own <- X$own_limit > 0 & X$own_limit < 10000; noq <- rep(FALSE, k); drop <- rep(FALSE, k)
  if (policy == "current") { drop <- X$state == "Idaho"; noq <- X$state == "Louisiana"; z <- cur[match("Louisiana", state)]; j <- which(noq); cl[j] <- mu0 + rel[j] * (z$leave_on_income + z$leave_on_assets + z$cliff - mu0) }
  ds <- split(dn, dn$state); nm <- names(ds)
  # The draws are centered on the estimates in the comment: the pooled share of error dollars (as odds) and the benefit-weighted points. Without this,
  # weighting states by benefits gives a higher mean share than the pooled one, and resampling nine states adds a small upward bias.
  dn[, o := s / (1 - s)]; ds <- split(dn, dn$state); ps <- sum(dn$w * dn$p) / sum(dn$w * dn$payment_error_rate); tgt <- c(o = ps / (1 - ps), p = sum(dn$w * dn$p) / sum(dn$w))
  bm <- rowMeans(replicate(4000, { Z <- rbindlist(ds[sample(nm, length(nm), TRUE)]); if (asset == "shared") { a <- sum(Z$w * Z$p) / sum(Z$w * Z$payment_error_rate); c(a / (1 - a), sum(Z$w * Z$p) / sum(Z$w)) } else c(sum(Z$w * Z$o), sum(Z$w * Z$p)) / sum(Z$w) }))
  fo <- tgt[["o"]] / bm[1]; fp <- tgt[["p"]] / bm[2]
  set.seed(SEED)
  UP <- DN <- MV <- matrix(0, N, k); Q <- EFF <- matrix(0, N, k)
  for (j in seq_len(N)) {
    # year and state rates
    if (center == "own") b <- MM[cbind(seq_len(k), sample.int(length(ys), k, TRUE))]          # one of the state's own official rates, drawn separately for each state
    else if (center == "year") b <- MM[, sample.int(length(ys), 1)]                            # one year, with every state's rate in that year
    else if (!is.null(rates)) b <- X[[rates]] else {
      if (center == "mean") { z <- o$mu + sample(o$ye, 1) + sample(o$e, k, TRUE) * sqrt(1 + 1 / o$n); b <- if (o$log) exp(z) else z }
      else { z <- sample(o$e, k, TRUE) * sqrt(2); b <- if (o$log) X$`2025` * exp(z) else X$`2025` + z } }
    b <- pmin(pmax(b + shift, 1), 60)
    # asset-test errors: resample the nine states, then each BBCE state draws one (benefits as weights) and one of its two years
    set <- sample(nm, length(nm), TRUE); Z <- rbindlist(ds[set])
    if (asset == "shared") { a <- sum(Z$w * Z$p) / sum(Z$w * Z$payment_error_rate); od <- rep(a / (1 - a), k); p <- rep(sum(Z$w * Z$p) / sum(Z$w), k) }
    else { g <- sample.int(nrow(Z), k, TRUE, prob = Z$w); od <- Z$o[g]; p <- Z$p[g] }
    od <- od * fo; p <- p * fp
    now <- X$res_share / 100 * b
    qa <- pmax(0, (b - now) * od - now); qb <- pmax(0, p - now)
    q <- switch(method, mean = (qa + qb) / 2, A = qa, B = qb) * scale_asset
    q[own] <- 0.06; q[noq] <- 0
    # caseload effects: shrunken state estimate, shared uncertainty (SIPP model and QC sample), a year's deviation, remaining uncertainty of the state's own effect
    c <- cl + sample(shared_dev, 1) + sample(yr_dev, 1) + rnorm(k, 0, sqrt(tau2 * (1 - rel)))
    e <- c + q; e[drop] <- 0
    m <- share(b + e) - share(b); MV[j, ] <- m; EFF[j, ] <- e; Q[j, ] <- q
  }
  UP <- MV > 0; DN <- MV < 0; u <- rowSums(UP)
  gross <- as.vector((MV * UP) %*% X$benefits) / 1e8; net <- as.vector(MV %*% X$benefits) / 1e8
  smaller <- as.vector((MV * UP) %*% (X$benefits * (1 - noise$lost))) / 1e8
  row <- data.table(version = label, mean = mean(u), median = median(u), p5 = quantile(u, .05), p1 = quantile(u, .01), p95 = quantile(u, .95), min = min(u),
                    ge1 = mean(u >= 1), ge2 = mean(u >= 2), ge3 = mean(u >= 3), ge4 = mean(u >= 4), ge5 = mean(u >= 5), down = mean(rowSums(DN)), up_minus_down_ge3 = mean(u - rowSums(DN) >= 3),
                    effect = mean(EFF %*% wt), eff5 = quantile(EFF %*% wt, .05), eff95 = quantile(EFF %*% wt, .95),
                    cost_gross = mean(gross), gross5 = quantile(gross, .05), gross95 = quantile(gross, .95), cost_net_of_down = mean(net), net5 = quantile(net, .05), net95 = quantile(net, .95),
                    cost_smaller_benefits = mean(smaller), max_state = max(colMeans(UP)), n_states_ever10 = sum(colMeans(UP) >= .10), states3up = mean(u >= 3 & gross >= 100))
  if (keep) list(row = row, u = u, p = data.table(state = X$state, rate_fy2025 = X$`2025`, mean_2022_25 = if (o$log) exp(o$mu) else o$mu, prob_up = colMeans(UP), prob_down = colMeans(DN), mean_effect = colMeans(EFF), benefits = X$benefits), gross = gross, net = net)
  else row
}

main <- sim("Main: FY2022-25, proportional, separate donors (current policy)", keep = TRUE)
tab <- rbindlist(list(main$row,
  sim("Asset-test errors shared by all states", asset = "shared"),
  sim("Additive deviations", log_scale = FALSE),
  sim("Including state-years over 20 percent", cap = 100),
  sim("FY2017-19 and FY2022-25", ys = c(2017:2019, 2022:2025)),
  sim("Centered on FY2025 rates", center = "fy25"),
  sim("Each state's rate resampled from its own FY2022-25 rates", center = "own"),
  sim("Whole years resampled, FY2022-25", center = "year"),
  sim("FY2025 rates fixed, effect varies", rates = "2025"),
  sim("FY2024 rates fixed, effect varies", rates = "2024"),
  sim("All rates 2 points lower", shift = -2), sim("All rates 4 points lower", shift = -4), sim("All rates 2 points higher", shift = 2),
  sim("Asset-test errors: without Wyoming and Kansas", donors = c("Wyoming", "Kansas")),
  sim("Asset-test errors: without Alaska", donors = "Alaska"),
  sim("Method A only", method = "A"), sim("Method B only", method = "B"),
  sim("Asset-test errors halved", scale_asset = .5),
  sim("No asset-test errors", scale_asset = 0),
  sim("FY2023-24 policy (Idaho in; Louisiana without an asset test)", policy = "fy2324")))
pr <- copy(tab); num <- names(pr)[sapply(pr, is.numeric)]; pr[, (num) := lapply(.SD, round, 3), .SDcols = num]
cat("\n"); print(pr[, .(version, mean, median, p5, p1, p95, min, ge1, ge2, ge3, ge4, ge5, down, up_minus_down_ge3)]); print(pr[, .(version, effect, eff5, eff95, cost_gross, gross5, gross95, cost_net_of_down, net5, net95, cost_smaller_benefits, max_state, n_states_ever10)])
cat("\nMain version, number of states moving up (percent of replays):\n"); print(round(100 * table(main$u) / N, 1))
setorder(main$p, -prob_up); print(main$p[, .(state, rate_fy2025, mean_2022_25 = round(mean_2022_25, 2), prob_up = round(prob_up, 3), prob_down = round(prob_down, 3), mean_effect = round(mean_effect, 2))])
cat("cost over $100 million (gross):", mean(main$gross >= 100), "\n")
own <- sim("own", center = "own", keep = TRUE); own_half <- sim("own, half", center = "own", scale_asset = .5); cat("
Own-rate resampling, asset-test errors halved: mean", own_half$mean, "p5", own_half$p5, "ge1", own_half$ge1, "ge2", own_half$ge2, "ge3", own_half$ge3, "ge5", own_half$ge5, "
")
cat("own-rate resampling: states never in position to move (prob under 1 percent):", sum(own$p$prob_up < .01), " 10 percent or more:", sum(own$p$prob_up >= .1), " highest:
"); print(own$p[order(-prob_up)][1:8, .(state, prob_up)])
# The version reported in the comment (own rates resampled), with its checks
S <- function(l, ...) sim(l, center = "own", ...)
tab_own <- rbindlist(list(own$row, S("separate/half", scale_asset = .5), S("shared asset-test errors", asset = "shared"), S("Approach A only", method = "A"), S("Approach B only", method = "B"),
  S("rates 2 points lower", shift = -2), S("rates 2 points higher", shift = 2), S("without Wyoming and Kansas", donors = c("Wyoming", "Kansas")), S("FY2023-24 policy", policy = "fy2324")))
cat("
Own-rate resampling, checks:
"); po <- copy(tab_own); nu <- names(po)[sapply(po, is.numeric)]; po[, (nu) := lapply(.SD, round, 3), .SDcols = nu]
print(po[, .(version, mean, median, p5, p95, ge1, ge2, ge3, ge5, effect, cost_gross, gross5, gross95, cost_smaller_benefits)]); fwrite(tab_own, file.path(OUT, "simulation_results_own_rates.csv")); fwrite(own$p, file.path(OUT, "simulation_by_state_own_rates.csv"))
fwrite(tab, file.path(OUT, "simulation_results.csv")); fwrite(main$p, file.path(OUT, "simulation_by_state.csv")); fwrite(data.table(states_up = main$u, cost_gross = main$gross, cost_net = main$net), file.path(OUT, "simulation_main_draws.csv"))

# ---- leave one year out: predict each year's count from the other three, with the Table C2 effect
cat("\nLeave-one-year-out check (Table C2 effect):\n")
for (y in 2022:2025) { o <- rate_model(setdiff(2022:2025, y), TRUE, 20); set.seed(SEED); e <- e_c2
  mu <- ifelse(is.finite(o$mu), o$mu, log(20)); nn <- pmax(o$n, 1)
  u <- replicate(4000, { b <- exp(mu + sample(o$ye, 1) + sample(o$e, k, TRUE) * sqrt(1 + 1 / nn)); sum(share(b + e) > share(b)) })
  b <- x[[as.character(y)]]; cat(" ", y, "actual", sum(share(b + e) > share(b)), " predicted 5th, 50th, 95th:", quantile(u, c(.05, .5, .95)), "\n") }
