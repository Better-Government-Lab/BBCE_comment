# Uncertainty in the caseload effects of the rule (Appendix A, Steps 1-3), by state, FY2023 and FY2024 QC cases pooled, for the
# simulations in Part 1. Each draw resamples SIPP households and refits the asset model, resamples QC cases within state and
# year, and recomputes the caseload steps for every state. A second set of draws holds the SIPP model fixed.
# Usage: cd 00_qc_analysis_file; Rscript ../01_error_rates_and_cost_shares/cost_share_simulation/1_resample_caseload_effects.R
#   ../01_error_rates_and_cost_shares/caseload_effects_by_year_states.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R
#   sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares/cost_share_simulation 1000
# Reads: caseload_effects_by_year_states.R and bbce_rule_analysis.R (run as text); the SIPP caches; reg_model_data.rds.
# Writes: caseload_draws.rds and caseload_point_estimates.csv in the output folder.
# Note: 1,000 draws take several hours. caseload_draws.rds is included, so 2_simulate_cost_share.R runs without this step.
A <- commandArgs(trailingOnly = TRUE); OUT <- A[5]; M <- as.integer(A[6])
args <- c(A[2], A[3], A[4], tempdir())
src0 <- readLines(A[1], warn = FALSE)
i0 <- grep("^args <- commandArgs", src0); i1 <- grep("^POOL_COLS <- ", src0); i2 <- grep("stopifnot(chk$k == 1", src0, fixed = TRUE)
stopifnot(length(i0) == 1, length(i2) == 1)
eval(parse(text = src0[(i0 + 1):i2]), envir = globalenv())   # the estimate's own code, through the pooled cases
pool <- as.data.table(pool)
setnames(pool, "w", "w0")
cat("\npooled cases", nrow(pool), "\n")

# features of every QC case, by year, in the order of `pool`
feat <- rbindlist(lapply(c(2023, 2024), function(y) { hh <- FPL[FPL$fy == y]
  d <- pool[fiscal_year == y]; rg <- fcase(d$state_name == "Alaska", "alaska", d$state_name == "Hawaii", "hawaii", default = "us48")
  g <- hh[match(rg, hh$region_fpl)]; lim <- ceiling((g$fpl_base + (d$fs_size - 1) * g$fpl_add) * 1 / 12)
  as.data.table(asset_features(size = d$fs_size, kids = d$fsnkid > 0, eod = d$elderly_disabled_i, earn = d$fsearn > 0, ss = d$fssocsec > 0, ssi = d$fsssi > 0,
    tanf = d$fstanf > 0, gross_pct = 100 * d$fs_gross_full / lim, shelter = d$fssltexp, gl_grp = d$gl_grp,
    yr = as.character(min(max(y, min(SIPP_YEARS)), max(SIPP_YEARS))))) }))
stopifnot(pool$fiscal_year == sort(pool$fiscal_year), nrow(feat) == nrow(pool))
XQ <- model.matrix(update(ASSET_FORMULA, NULL ~ .), model.frame(update(ASSET_FORMULA, NULL ~ .), as.data.frame(feat), na.action = na.pass))
XS <- model.matrix(update(ASSET_FORMULA, NULL ~ .), model.frame(update(ASSET_FORMULA, NULL ~ .), feat_sipp(expose), na.action = na.pass))

sipp_fit <- function(mult) {            # mult: copies of each row of `expose`
  e <- copy(expose); e[, k := mult]; e[, ww := w_hh * k]
  wm <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)])
  nb <- e[state_rule == "No BBCE" & inc_fail == FALSE, wm(above, ww)]; bb <- e[state_rule == "BBCE, no asset test" & inc_fail == FALSE, wm(above, ww)]
  nf <- max(0, 1 - nb / bb)
  s <- which(e$state_rule == "BBCE, no asset test" & e$k > 0 & complete.cases(XS))
  wn <- e$ww[s] / (sum(e$ww[s]) / sum(e$k[s]))
  f <- suppressWarnings(glm.fit(XS[s, ], e$above[s], weights = wn, family = quasibinomial(), control = list(maxit = 50)))
  b <- f$coefficients; b[is.na(b)] <- 0
  st <- data.table(state_name = e$state_name[s], wn = wn, k = e$k[s], y = e$above[s], p = plogis(as.vector(XS[s, ] %*% b)))
  a <- st[, .(n = sum(k), O = sum(wn * y), E = sum(wn * p), n_eff = sum(wn)^2 / sum(wn^2 / k)), by = state_name]
  a[, `:=`(ratio = O / E, E_eff = E * n_eff / n)]; tau2 <- max(0, a[E > 0, mean((ratio - 1)^2) - mean(1 / E_eff)])
  a[, adj := 1 + fifelse(E > 0, tau2 / (tau2 + 1 / E_eff), 0) * (ratio - 1)]
  nt <- e[state_rule == "BBCE, no asset test" & inc_fail == FALSE]
  bd <- rbindlist(lapply(LIMS, function(L) nt[, .(state_limit = L, over = wm(above, ww),
      rate = sum(ww * (above == 1 & countable <= L)) / sum(ww * !(above == 1 & countable > L))), by = eod_hh]))
  list(b = b, nf = nf, adj = setNames(a$adj, a$state_name), band = bd)
}
QST <- pool$state_name; TESTED <- pool$state_test; LOW <- TESTED & pool$state_limit < 10000
EL <- pool$bbce_state_i & !pool$pure_pa_i & pool$sim_keep
asset_prob <- function(f) {
  p <- plogis(as.vector(XQ %*% f$b)); ad <- f$adj[QST]; ad[is.na(ad)] <- 1
  q <- pmin(1, p * ad)
  if (any(TESTED)) { j <- which(TESTED); m <- f$band[match(paste(pool$state_limit[j], pool$elderly_disabled_i[j]), paste(f$band$state_limit, f$band$eod_hh))]
    q[j] <- ifelse(LOW[j], m$rate, pmin(1, p[j]) * m$rate / m$over) }
  ifelse(EL, f$nf * fcoalesce(as.numeric(q), 0), 0)
}
G <- pool$state_name; KEEP <- pool$sim_keep; CL <- pool$sim_inelig_i
caseload <- function(w, q) {
  wk <- w * KEEP; wa <- wk * (1 - q)
  t <- data.table(G, w, B0 = w * pool$ben, E0 = w * pool$err_now, Bk = wk * pool$ben, Ek = wk * pool$err_now, Ba = wa * pool$ben, Ea = wa * pool$err_now, C = wa * (pool$ben - pool$err_now) * CL)[
    , lapply(.SD, sum), by = G, .SDcols = c("B0", "E0", "Bk", "Ek", "Ba", "Ea", "C")]
  tt <- rbind(t, cbind(G = "All states", t[, lapply(.SD, sum), .SDcols = -1]), use.names = TRUE)
  tt[, .(state = G, effect = 100 * (Ea / Ba - E0 / B0 + C / Ba), benefits_lost = 1 - Ba / B0)]
}
f0 <- sipp_fit(rep(1L, nrow(expose))); q0 <- asset_prob(f0)
cat("survey factor here", f0$nf, "script", NF[["main"]], " max |q difference|", max(abs(q0 - pool$ast_imp)), "\n")
base <- caseload(pool$w0, q0); print(base[state == "All states"])

set.seed(20261130)
ss <- unique(expose$ssuid); ix <- match(expose$ssuid, ss)
grp <- split(seq_len(nrow(pool)), paste(pool$state_name, pool$fiscal_year))
qc_mult <- function() { k <- integer(nrow(pool)); for (g in grp) k[g] <- tabulate(sample.int(length(g), replace = TRUE), length(g)); k }
res <- vector("list", M)
for (m in seq_len(M)) {
  f <- sipp_fit(tabulate(sample.int(length(ss), replace = TRUE), length(ss))[ix]); q <- asset_prob(f); w <- pool$w0 * qc_mult()
  a <- caseload(w, q); b <- caseload(w, q0); s <- caseload(pool$w0, q)
  res[[m]] <- data.table(draw = m, state = a$state, effect = a$effect, benefits_lost = a$benefits_lost, effect_qc_only = b$effect, effect_sipp_only = s$effect, nf = f$nf)
  if (m %% 50 == 0) cat("draw", m, format(Sys.time(), "%H:%M:%S"), "\n")
}
res <- rbindlist(res)
saveRDS(list(base = base, draws = res), file.path(OUT, "caseload_draws.rds"))
fwrite(base, file.path(OUT, "caseload_point_estimates.csv"))
