# =============================================================================
# bbce_rule_analysis.R
#
# Who loses SNAP if BBCE is removed (FR 2026-22936), and what it does to the
# payment error rate, following USDA's Regulatory Impact Analysis (docket
# FNA-2026-0661-0002) on newer data.
#
# USDA's RIA method:
#   Income:  share of BBCE-state households over the federal gross (130%)
#            and/or net (100%) limits, from QC (FY2019).
#   Assets:  a model fit on SIPP (December 2019) predicts the probability that
#            each income-eligible QC household (FY2023) is over the federal
#            resource limit.
#   Both:    households failing both tests are counted under income.
#   USDA does not estimate the effect on payment error rates.
#
# This script runs two versions side by side on FY2024 QC and SIPP 2023-2025
# (December 2022-2024):
#   USDA-style:  the RIA's structure as published. Income on QC-verified
#                income; asset probability taken at face value; no special
#                treatment of states that already have an asset test.
#   Improved:    income on the income the agency actually used (what decides
#                eligibility); asset probability times a survey-error factor
#                (SIPP also shows households "over the limit" in states where
#                the asset test already applies); states with their own asset
#                test lose only households between $3,000 and that limit;
#                a state adjustment from each state's own SIPP data.
# Both use the same countable-resource rules (7 CFR 273.8) and each state's
# vehicle policy.
#
# Outputs (output/rule_analysis/, under the working directory):
#   rule_analysis_output.txt   everything printed
#   state_results.csv          by state, both versions next to USDA's Appendix C
#   loss_comparison.csv        % losing SNAP by state: USDA Appendix C vs this analysis
#   loss_comparison_unadjusted.csv   the same, estimates without adjustments 1-3
#   loss_comparison_usda_style.csv   the same, USDA's RIA method on newer data
#   error_rates.csv            payment error rate now and without BBCE, by state and group
#
# Inputs: SIPP files and caches in sipp_assets/ (pu<year>.sas7bdat,
# data/sipp_dec_<year>.rds), state_vehicle_rules.csv there; all_years.rds and
# final.rds at the repo root; additional_data/ (bbce_asset.csv, bbce_income.csv,
# standard_deductions.csv, year_data.csv, fns_payment_error_rates_fy2024.csv).
# =============================================================================

suppressPackageStartupMessages({
  library(here)
  library(data.table)
  library(dplyr)
})

# ---- 0. Settings -------------------------------------------------------------
SIPP_YEARS    <- 2023:2025     # SIPP file years (assets as of December of the year before)
PREDICT_YEAR  <- "2024"        # SIPP 2024 = December 2023, inside FY2024 (the QC year)
QC_FY         <- 2024
ASSET_ERR_PP  <- 0.010         # assumed asset-test error, +1 pp (CBPP), states with no asset test today
SPEND_DOWN_AT <- 5000          # spend-down scenario: households over the limit with resources below this keep SNAP
VEH_FMV_EXCL  <- 4650

ASSET_DIR <- here("sipp_assets")
OUT_DIR   <- here("output", "rule_analysis")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
pu_file    <- function(y) file.path(ASSET_DIR, sprintf("pu%d.sas7bdat", y))
cache_file <- function(y) file.path(ASSET_DIR, "data", sprintf("sipp_dec_%d.rds", y - 1L))

while (sink.number() > 0) sink()   # clear a sink left open by an earlier failed run
sink(file.path(OUT_DIR, "rule_analysis_output.txt"), split = TRUE)
cat("BBCE removal analysis,", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")

# SNAP resource limits (base / 60+ or disabled) and poverty guidelines by FY
LIMITS <- data.table(fy   = 2020:2027,
                     base = c(2250, 2250, 2500, 2750, 2750, 3000, 3000, 3000),
                     eod  = c(3500, 3500, 3750, 4250, 4250, 4500, 4500, 4750))
FPL <- data.table(   # annual guideline, 1 person + each additional (calendar year before the FY)
  fy         = rep(2023:2025, each = 3),
  region_fpl = rep(c("us48", "alaska", "hawaii"), 3),
  fpl_base   = c(13590, 16990, 15630,  14580, 18210, 16770,  15060, 18810, 17310),
  fpl_add    = c( 4720,  5900,  5430,   5140,  6430,  5910,   5380,  6730,  6190))

read_state_csv <- function(f) {
  x <- fread(here("additional_data", f), colClasses = "character", header = TRUE)
  setnames(x, 1, "state_name")
  x
}
asset_csv  <- read_state_csv("bbce_asset.csv")    # blank = no BBCE; 0 = BBCE, no asset test; >0 = state limit
income_csv <- read_state_csv("bbce_income.csv")   # BBCE gross limit, % of poverty line
STD_DED <- fread(here("additional_data", "standard_deductions.csv"), header = TRUE); setnames(STD_DED, 1, "fy")
SHELTER <- fread(here("additional_data", "year_data.csv"), header = TRUE);            setnames(SHELTER, 1, "fy")
veh_rules <- fread(file.path(ASSET_DIR, "state_vehicle_rules.csv"), header = TRUE)
veh_rules[, adult_cap := fcoalesce(as.numeric(adult_cap), Inf)]

state_status <- function(fy) {   # BBCE asset status and gross limit for a fiscal year
  col <- as.character(fy)
  stopifnot(col %in% names(asset_csv), col %in% names(income_csv))
  st <- merge(asset_csv[,  .(state_name, state_limit = suppressWarnings(as.numeric(get(col))))],
              income_csv[, .(state_name, bbce_gross  = suppressWarnings(as.numeric(get(col))))],
              by = "state_name")
  st[, state_rule := fcase(is.na(state_limit), "No BBCE",
                           state_limit == 0,   "BBCE, no asset test",
                           default =           "BBCE, state asset test")]
  st[, gl_grp := fcase(is.na(bbce_gross), NA_character_, bbce_gross <= 130, "130",
                       bbce_gross < 200, "131-199", default = "200")]
  st[]
}

# Model features: only things both SIPP and QC record
BANDS <- list(inc_breaks  = c(-Inf, 0, 50, 100, 130, 165, 200, Inf),
              inc_labels  = c("0", "1-50", "51-100", "101-130", "131-165", "166-200", "200+"),
              shel_breaks = c(-Inf, 0, 500, 1000, 1500, Inf),
              shel_labels = c("0", "1-500", "501-1000", "1001-1500", "1500+"))
asset_features <- function(size, kids, eod, earn, ss, ssi, tanf, gross_pct, shelter, gl_grp, yr) {
  data.frame(
    size_b = factor(pmin(size, 4), levels = 1:4, labels = c("1", "2", "3", "4+")),
    kids   = kids %in% TRUE, eod = eod %in% TRUE, earn = earn %in% TRUE,
    ss     = ss %in% TRUE, ssi = ssi %in% TRUE, tanf = tanf %in% TRUE,
    inc_b  = cut(gross_pct, BANDS$inc_breaks, labels = BANDS$inc_labels),
    shel_b = cut(fcoalesce(as.numeric(shelter), 0), BANDS$shel_breaks, labels = BANDS$shel_labels),
    gl_grp = factor(gl_grp, levels = c("130", "131-199", "200")),
    yr     = factor(yr, levels = as.character(SIPP_YEARS)))
}
ASSET_FORMULA <- y ~ size_b + kids + eod + earn + ss + ssi + tanf + inc_b + shel_b + gl_grp + yr

# =============================================================================
# PART A. SIPP: SNAP households' countable resources
# =============================================================================
V <- c(ssuid = "SSUID", pnum = "PNUM", month = "MONTHCODE", hh_id = "ERESIDENCEID",
       inuniv = "RIN_UNIV", wt = "WPFINWGT", state = "TEHC_ST", age = "TAGE_EHC",
       snap = "RSNAP_MNYN", snap_own = "ESNAP_OWN", snap_cnt = "ESNAP_CNT",
       snap_amt = "TSNAP_AMT", snap_cfl = "RSNAP_CFLG", tanf = "RTANF_MNYN",
       ssi = "RSSI_MNYN", ss_dis = "ESSRSN2YN", emp = "RMESR", enroll = "RENROLL",
       inc = "TPTOTINC", earn = "TPEARN", rmu = "THVAL_RMU",
       ss_self = "TSSSAMT", ss_child = "TSSCAMT")
P_ASSETS <- c("TVAL_BANK", "TVAL_STMF", "TVAL_BOND", "TOINVVAL", "TANNVAL", "TEQ_RE")
VEH_VARS <- c("THVAL_VEH", "TVEH_NUM", "TVEH1VAL", "TVEH2VAL", "TVEH3VAL",
              "TVEH1DEBTVAL", "TVEH2DEBTVAL", "TVEH3DEBTVAL", "EVEH1USE", "EVEH2USE", "EVEH3USE",
              sprintf("EVEH%dOWNER%d", rep(1:3, each = 3), rep(1:3, 3)))
NEED <- c(V, P_ASSETS, VEH_VARS)

read_dec <- function(year) {   # December person records (cached after the first read)
  x <- if (file.exists(cache_file(year))) readRDS(cache_file(year)) else NULL
  if (!is.null(x) && !all(NEED %in% names(x))) x <- NULL
  if (is.null(x)) {
    hdr <- names(haven::read_sas(pu_file(year), n_max = 0))
    miss <- setdiff(NEED, hdr)
    if (length(miss)) stop("Not in ", basename(pu_file(year)), ": ", paste(miss, collapse = ", "))
    x <- setDT(haven::zap_labels(haven::read_sas(pu_file(year), col_select = tidyselect::all_of(NEED))))
    x <- x[get(V[["month"]]) == 12]
    dir.create(dirname(cache_file(year)), showWarnings = FALSE)
    saveRDS(x, cache_file(year))
  }
  x <- x[, NEED, with = FALSE]
  setnames(x, unname(V), names(V))
  x[inuniv %in% 1 & wt > 0]
}

state_veh <- function(rule, val, debt, rank, n_excl, n_emp) {   # countable vehicle value, state rule
  switch(rule,
    all_excluded = 0,
    excess_each  = sum(pmax(0, val - VEH_FMV_EXCL)),
    one_hh = , per_adult = , per_driver = ,
    per_parent   = sum(pmax(0, val - VEH_FMV_EXCL)[rank > n_excl]),
    ar_emp       = max(0, sum(val[rank > n_excl]) - VEH_FMV_EXCL * n_emp),
    or_equity    = max(0, sum(pmax(0, val - debt)) - 10000),
    tx           = sum(pmax(0, val - fifelse(rank == 1, 22500, 8700))),
    stop("Unknown vehicle rule: ", rule))
}

build_units <- function(year) {
  fy_ <- year                              # SIPP year Y = December Y-1 = FY Y
  p <- read_dec(year)
  p[, `:=`(pnum = as.integer(pnum), covered = snap %in% 1,
           pa_i  = tanf %in% 1 | ssi %in% 1,
           eod_i = (age >= 60) %in% TRUE | ssi %in% 1 | ss_dis %in% 1,
           adult = (age >= 18) %in% TRUE, age16 = (age >= 16) %in% TRUE, child = (age < 18) %in% TRUE)]
  p[, emp_or_student := emp %in% 1:5 | (enroll %in% 1 & age16)]
  # Countable resources (7 CFR 273.8): bank, stocks/funds, bonds, other investments,
  # annuities, equity in other real estate. Not counted: home, retirement, education
  # accounts, business, rental property, life insurance, trusts. Members on SSI or
  # TANF: resources excluded ((e)(17)).
  p[, assets_i := rowSums(pmax(as.matrix(.SD), 0), na.rm = TRUE), .SDcols = P_ASSETS]
  p[pa_i == TRUE, assets_i := 0]

  # SNAP household = people covered by a benefit, grouped by the benefit's owner
  cov <- p[covered == TRUE]
  cov[, owner := fcoalesce(as.integer(snap_own), pnum)]
  cov[, unit := paste(year, ssuid, owner)]
  u <- cov[order(unit, pnum), .(
    ssuid = ssuid[1], owner = owner[1], n_cov = .N, w_people = sum(wt), w_first = wt[1],
    state_1 = state[1], pa_all = all(pa_i), eod_hh = any(eod_i), fin = sum(assets_i),
    n_adult = sum(adult), n_16plus = sum(age16), has_child = any(child), n_emp_stu = sum(emp_or_student),
    gross = max(0, sum(fcoalesce(as.numeric(inc), 0))),
    earned = sum(pmax(0, fcoalesce(as.numeric(earn), 0))),
    rmu = as.numeric(rmu[1]),
    ss_amt = sum(fcoalesce(as.numeric(ss_self), 0) + fcoalesce(as.numeric(ss_child), 0)),
    ssi_any = any(ssi %in% 1), tanf_any = any(tanf %in% 1)), by = unit]
  own <- p[, .(ssuid, owner = pnum, w_owner = wt, state_own = state)]
  u <- merge(u, own, by = c("ssuid", "owner"), all.x = TRUE)
  u[, `:=`(w_hh = fcoalesce(w_owner, w_first),       # weight: the benefit owner's
           state = fcoalesce(as.integer(state_own), as.integer(state_1)))]

  lim <- LIMITS[LIMITS$fy == fy_]
  u[, limit := fifelse(eod_hh, lim$eod, lim$base)]
  st_map <- as.data.table(suppressWarnings(usmap::fips_info(unique(sprintf("%02d", u$state)))))
  u[, state_fips := sprintf("%02d", state)]
  u <- merge(u, st_map[, .(state_fips = fips, state_name = full)], by = "state_fips", all.x = TRUE)
  u <- merge(u, state_status(fy_), by = "state_name", all.x = TRUE)
  u <- merge(u, veh_rules[, .(state_name, veh_rule, adult_cap)], by = "state_name", all.x = TRUE)
  u[is.na(veh_rule), veh_rule := "excess_each"]

  # Vehicles owned by a covered member, valued under the state's vehicle rule
  vrep <- cov[cov[order(unit, pnum), .I[1L], by = unit]$V1, c("unit", VEH_VARS), with = FALSE]
  memb <- cov[, paste(unit, pnum)]
  veh <- rbindlist(lapply(1:3, function(i) vrep[, .(
    unit,
    val   = as.numeric(get(sprintf("TVEH%dVAL", i))),
    debt  = as.numeric(get(sprintf("TVEH%dDEBTVAL", i))),
    inc   = get(sprintf("EVEH%dUSE", i)) %in% 1,       # business use / disabled transport: excluded
    owned = paste(unit, get(sprintf("EVEH%dOWNER1", i))) %chin% memb |
            paste(unit, get(sprintf("EVEH%dOWNER2", i))) %chin% memb |
            paste(unit, get(sprintf("EVEH%dOWNER3", i))) %chin% memb)]))
  owns_any <- veh[owned == TRUE & !is.na(val) & val > 0, unique(unit)]
  rest <- vrep[fcoalesce(as.numeric(TVEH_NUM), 0) > 3 & unit %chin% owns_any, .(   # 4th+ vehicles as one
    unit, val = pmax(0, as.numeric(THVAL_VEH) - rowSums(cbind(as.numeric(TVEH1VAL), as.numeric(TVEH2VAL),
                                                              as.numeric(TVEH3VAL)), na.rm = TRUE)),
    debt = 0, inc = FALSE, owned = TRUE)]
  veh <- rbind(veh, rest)[owned == TRUE & inc == FALSE & !is.na(val) & val > 0]
  veh[, debt := fcoalesce(debt, 0)]
  setorder(veh, unit, -val)
  veh[, rank := seq_len(.N), by = unit]
  veh <- merge(veh, u[, .(unit, veh_rule, adult_cap, n_adult, n_16plus, has_child, n_emp_stu)], by = "unit")
  veh[, n_excl := fcase(veh_rule %in% c("one_hh", "ar_emp"), 1,
                        veh_rule == "per_adult",  pmin(n_adult, adult_cap),
                        veh_rule == "per_driver", as.numeric(n_16plus),
                        veh_rule == "per_parent", fifelse(has_child, pmin(n_adult, 2), 0),
                        default = 0)]
  veh_hh <- veh[, .(veh_c = state_veh(veh_rule[1], val, debt, rank, n_excl[1], n_emp_stu[1])), by = unit]
  u <- merge(u, veh_hh, by = "unit", all.x = TRUE)
  u[, countable := fin + fcoalesce(veh_c, 0)]
  u[, above := as.numeric(countable > limit)]

  # Federal income tests on SIPP December income (approximate net: 20% earned
  # income deduction, standard deduction, excess shelter)
  fpl <- FPL[FPL$fy == fy_]
  std <- as.numeric(unlist(STD_DED[STD_DED$fy == fy_][1, as.character(1:20), with = FALSE]))
  cap <- SHELTER[SHELTER$fy == fy_]$max_shelter_deduction
  u[, region_fpl := fcase(state == 2L, "alaska", state == 15L, "hawaii", default = "us48")]
  u <- merge(u, fpl[, .(region_fpl, fpl_base, fpl_add)], by = "region_fpl")
  u[, `:=`(gross_lim = ceiling((fpl_base + fpl_add * (n_cov - 1)) * 1.30 / 12),
           net_lim   = ceiling((fpl_base + fpl_add * (n_cov - 1)) / 12),
           std_ded   = std[pmin(n_cov, 20)])]
  u[, gross_pct := 100 * gross / net_lim]
  u[, adj := pmax(0, gross - 0.2 * earned - std_ded)]
  u[, excess := pmax(0, fcoalesce(rmu, 0) - 0.5 * adj)]
  u[eod_hh == FALSE, excess := pmin(excess, cap)]
  u[, net := pmax(0, adj - excess)]
  u[, inc_fail := fifelse(eod_hh, net > net_lim, gross > gross_lim | net > net_lim)]
  u[, `:=`(bbce_i = state_rule %in% c("BBCE, no asset test", "BBCE, state asset test"),
           sipp_year = year)]
  cat(sprintf("  SIPP %d (December %d, FY%d limits $%s / $%s): %s SNAP households\n",
              year, year - 1L, fy_, format(lim$base, big.mark = ","), format(lim$eod, big.mark = ","),
              format(nrow(u), big.mark = ",")))
  u
}

cat("\n== PART A. SIPP ==\n")
years <- SIPP_YEARS[file.exists(pu_file(SIPP_YEARS)) | file.exists(cache_file(SIPP_YEARS))]
if (!length(years)) stop("No SIPP files or caches in ", ASSET_DIR)
pool <- rbindlist(lapply(years, build_units), fill = TRUE)
pool[, `:=`(w_hh = w_hh / length(years), w_people = w_people / length(years))]   # average of the years
expose <- pool[pa_all == FALSE & !is.na(state_rule)]                            # can be affected by the asset test

feat_sipp <- function(dt) asset_features(
  size = dt$n_cov, kids = dt$has_child, eod = dt$eod_hh, earn = dt$earned > 0, ss = dt$ss_amt > 0,
  ssi = dt$ssi_any, tanf = dt$tanf_any, gross_pct = dt$gross_pct, shelter = dt$rmu,
  gl_grp = dt$gl_grp, yr = as.character(dt$sipp_year))
fit_model <- function(dt) {
  df <- cbind(feat_sipp(dt), y = dt$above, wn = dt$w_hh / mean(dt$w_hh))
  glm(ASSET_FORMULA, family = quasibinomial(), weights = wn, data = df)
}
wmean <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

# Survey-error factor: share "over the limit" where the test already applies
# (non-BBCE states) vs BBCE states, with a range from the non-BBCE sample size
nb <- expose[state_rule == "No BBCE"]
nb_rate <- nb[, wmean(above, w_hh)]
bb_rate <- expose[bbce_i == TRUE, wmean(above, w_hh)]
n_eff   <- nb[, sum(w_hh)^2 / sum(w_hh^2)]
nb_se   <- sqrt(nb_rate * (1 - nb_rate) / n_eff)
NF <- c(main = 1 - nb_rate / bb_rate,
        low  = max(0, 1 - (nb_rate + 1.96 * nb_se) / bb_rate),
        high = 1 - max(0, nb_rate - 1.96 * nb_se) / bb_rate)
cat(sprintf("Over the asset limit: %.1f%% of exposed SNAP households in BBCE states, %.1f%% in non-BBCE states (test already applies; effective n %.0f)\n",
            100 * bb_rate, 100 * nb_rate, n_eff))
cat(sprintf("Survey-error factor %.2f (range %.2f-%.2f)\n", NF["main"], NF["low"], NF["high"]))

# Improved model: BBCE states with no asset test (savings not capped by a test), all incomes
fit_imp_dt <- expose[state_rule == "BBCE, no asset test"]
fit_imp    <- fit_model(fit_imp_dt)
fit_imp_dt[, p_hat := predict(fit_imp, newdata = feat_sipp(fit_imp_dt), type = "response")]
# USDA-style model: all BBCE states, households income-eligible on SIPP income
fit_usda_dt <- expose[bbce_i == TRUE & inc_fail == FALSE]
fit_usda    <- fit_model(fit_usda_dt)

co <- summary(fit_imp)$coefficients
cat(sprintf("\nImproved asset model: %d SIPP households, %.1f%% over the limit. Odds ratios:\n",
            nrow(fit_imp_dt), 100 * fit_imp_dt[, wmean(above, w_hh)]))
print(data.table(term = rownames(co), odds_ratio = round(exp(co[, 1]), 2), p = signif(co[, 4], 2)))
fit_imp_dt[, dec := cut(p_hat, unique(quantile(p_hat, 0:10 / 10)), include.lowest = TRUE, labels = FALSE)]
cat("Observed vs predicted by tenth of predicted risk (%):\n")
print(fit_imp_dt[, .(n = .N, observed = round(100 * wmean(above, w_hh), 1),
                     predicted = round(100 * wmean(p_hat, w_hh), 1)), keyby = dec])
cat(sprintf("USDA-style model: %d SIPP households (all BBCE states, SIPP income-eligible), %.1f%% over the limit\n",
            nrow(fit_usda_dt), 100 * fit_usda_dt[, wmean(above, w_hh)]))

# State adjustment (empirical Bayes): each state's observed / predicted ratio,
# pulled toward 1 by how noisy it is (effective sample size)
fit_imp_dt[, wn := w_hh / mean(w_hh)]
st_adj <- fit_imp_dt[, .(n = .N, O = sum(wn * above), E = sum(wn * p_hat),
                         n_eff = sum(wn)^2 / sum(wn^2)), by = state_name]
st_adj[, `:=`(ratio = O / E, E_eff = E * n_eff / n)]
tau2 <- max(0, st_adj[E > 0, mean((ratio - 1)^2) - mean(1 / E_eff)])
st_adj[, weight := fifelse(E > 0, tau2 / (tau2 + 1 / E_eff), 0)]
st_adj[, adj := 1 + weight * (ratio - 1)]
setorder(st_adj, -n)
cat("\nState adjustment (largest samples):\n")
print(head(st_adj[, .(state = state_name, n, ratio = round(ratio, 2), weight = round(weight, 2),
                      adj = round(adj, 2))], 15))

# States that keep their own asset test: income-eligible households between the
# federal limit and the state limit (one rate; too few for a model)
st_test <- expose[state_rule == "BBCE, state asset test" & inc_fail == FALSE]
p_state_test <- st_test[, wmean(above == 1 & countable <= state_limit, w_hh)]
# Spend-down: share of over-the-limit households with resources below $5,000
spend_down_share <- fit_imp_dt[above == 1, wmean(countable < SPEND_DOWN_AT, w_hh)]
cat(sprintf("\nStates with their own asset test: %.1f%% between the federal and state limit (n = %d)\n",
            100 * p_state_test, nrow(st_test)))
cat(sprintf("Over-the-limit households with resources under $%s (spend-down scenario): %.0f%% (USDA: 25%%)\n",
            format(SPEND_DOWN_AT, big.mark = ","), 100 * spend_down_share))

# =============================================================================
# PART B. QC FY2024: income tests and asset probabilities
# =============================================================================
cat("\n== PART B. QC FY", QC_FY, " ==\n", sep = "")
if (!exists("all_years")) all_years <- readRDS(here("all_years.rds"))
if (!exists("final"))     final     <- readRDS(here("final.rds"))

# Reconstructed as-budgeted (agency) amounts from final.rds: on the public file
# RAWGROSS / RAWNET mostly copy the QC-verified values
recon <- final %>%
  filter(fiscal_year == QC_FY) %>%
  transmute(HHLDNO = as.numeric(HHLDNO), recon_fs_net = as.numeric(fsnet_allow_negative),
            recon_raw_net = as.numeric(rawnet_allow_negative), recon_raw_gross = as.numeric(rawgrinc),
            recon_raw_csded = as.numeric(rawcsded), recon_raw_size = as.numeric(rawusize))
stopifnot(!anyDuplicated(recon$HHLDNO))

hhs <- FPL[fy == QC_FY]
fpl_monthly <- function(state_name, hh_size, pct) {
  region <- case_when(state_name == "Alaska" ~ "alaska", state_name == "Hawaii" ~ "hawaii", TRUE ~ "us48")
  g <- hhs[match(region, hhs$region_fpl)]
  ceiling((g$fpl_base + (hh_size - 1) * g$fpl_add) * pct / 12)
}
st_qc <- as_tibble(state_status(QC_FY))

d <- all_years %>%
  filter(fiscal_year == QC_FY) %>%
  mutate(HHLDNO = as.numeric(HHLDNO)) %>%
  left_join(recon, by = "HHLDNO") %>%
  mutate(in_final_rds  = HHLDNO %in% recon$HHLDNO,
         cs_excl       = coalesce(as.numeric(EXCL_FSCSDED), 0),   # child support excluded from gross
         cs_excluded_i = cs_excl > 0,
         fs_gross_full = coalesce(as.numeric(FSEARN) + as.numeric(FSUNEARN), as.numeric(FSGRINC)),
         fs_size       = as.numeric(FSUSIZE),
         fs_gross      = fs_gross_full - cs_excl,
         fs_net        = coalesce(recon_fs_net, as.numeric(FSNETINC)),
         elderly_disabled_i = FSNELDER + FSNDIS > 0) %>%
  # QC-verified (FS) federal tests
  mutate(gi_test = if_else(fs_gross <= fpl_monthly(state_name, fs_size, 1.30), "pass", "fail"),
         ni_test = if_else(fs_net   <= fpl_monthly(state_name, fs_size, 1.00), "pass", "fail"),
         FED_EL  = (gi_test == "pass" & ni_test == "pass") | (elderly_disabled_i & ni_test == "pass")) %>%
  # BBCE state: share of the state's cases categorically eligible >= 0.5
  group_by(state_name) %>%
  mutate(bbce_state_i = mean(as.numeric(CAT_ELIG) >= 1, na.rm = TRUE) >= 0.5) %>%
  ungroup() %>%
  mutate(pure_pa_i = as.numeric(PURE_PA) %in% 1) %>%   # everyone on TANF cash / SSI / GA: keeps SNAP
  # Agency (RAW) tests on the reconstructed as-budgeted amounts; cases not in
  # final.rds fall back to the FS result
  mutate(raw_size  = recon_raw_size,
         raw_gross = if_else(cs_excluded_i, recon_raw_gross - coalesce(recon_raw_csded, 0), recon_raw_gross),
         raw_el    = (raw_gross <= fpl_monthly(state_name, raw_size, 1.30) & recon_raw_net <= fpl_monthly(state_name, raw_size, 1.00)) |
                     (elderly_disabled_i & recon_raw_net <= fpl_monthly(state_name, raw_size, 1.00)),
         raw_el    = if_else(in_final_rds, raw_el, FED_EL),
         sim_keep  = !bbce_state_i | pure_pa_i | !(raw_el %in% FALSE),
         sim_inelig_i = sim_keep & bbce_state_i & !pure_pa_i & FED_EL %in% FALSE,   # kept, but QC finds ineligible
         err_now   = as.numeric(AMTERR) * (over_threshold == "1"),
         ben       = as.numeric(RAWBEN),
         w         = as.numeric(FYWGT),
         w_people  = w * coalesce(raw_size, fs_size)) %>%
  left_join(st_qc %>% select(state_name, state_limit, state_rule, bbce_gross, gl_grp), by = "state_name") %>%
  mutate(gl_grp     = coalesce(gl_grp, "200"),
         state_test = coalesce(state_limit, 0) > 0)
cat(sprintf("%s QC households (%.2fM a month); BBCE states by QC: %d\n",
            format(nrow(d), big.mark = ","), sum(d$w) / 1e6, n_distinct(d$state_name[d$bbce_state_i])))

# Income losses
d <- d %>% mutate(
  inc_imp  = as.numeric(bbce_state_i & !sim_keep),                         # agency's income
  inc_usda = as.numeric(bbce_state_i & !pure_pa_i & FED_EL %in% FALSE))     # QC-verified income

# Asset probabilities (predictors on QC-verified amounts)
qa_feat <- asset_features(
  size = d$fs_size, kids = as.numeric(d$FSNKID) > 0, eod = d$elderly_disabled_i,
  earn = as.numeric(d$FSEARN) > 0, ss = as.numeric(d$FSSOCSEC) > 0, ssi = as.numeric(d$FSSSI) > 0,
  tanf = as.numeric(d$FSTANF) > 0, gross_pct = 100 * d$fs_gross_full / fpl_monthly(d$state_name, d$fs_size, 1),
  shelter = d$FSSLTEXP, gl_grp = d$gl_grp, yr = PREDICT_YEAR)
d <- d %>%
  left_join(st_adj %>% as_tibble() %>% select(state_name, state_adj = adj), by = "state_name") %>%
  mutate(
    p_imp_model = as.numeric(predict(fit_imp,  newdata = qa_feat, type = "response")),
    p_usda      = as.numeric(predict(fit_usda, newdata = qa_feat, type = "response")),
    p_imp       = if_else(state_test, p_state_test, pmin(1, p_imp_model * coalesce(state_adj, 1))),
    # USDA-style: income-eligible on QC-verified income, probability at face value, every BBCE state
    ast_usda    = if_else(bbce_state_i & !pure_pa_i & FED_EL %in% TRUE, coalesce(p_usda, 0), 0),
    # Improved: kept on the agency's income, x survey-error factor
    exp_imp     = bbce_state_i & !pure_pa_i & sim_keep,
    ast_imp     = if_else(exp_imp, NF[["main"]] * coalesce(p_imp, 0), 0),
    ast_imp_lo  = if_else(exp_imp, NF[["low"]]  * coalesce(p_imp, 0), 0),
    ast_imp_hi  = if_else(exp_imp, NF[["high"]] * coalesce(p_imp, 0), 0),
    ast_imp_sd  = ast_imp * (1 - spend_down_share))
cat(sprintf("Missing asset predictions: %d (counted as 0)\n", sum(is.na(d$p_usda) | (d$exp_imp & is.na(d$p_imp)))))

# =============================================================================
# PART C. Who loses SNAP: national, then by state
# =============================================================================
tot_hh <- sum(d$w); tot_ppl <- sum(d$w_people); tot_ben <- sum(d$w * d$ben, na.rm = TRUE)
summ <- function(label, inc, ast) tibble(
  version = label,
  hh_income = sum(d$w * inc),          hh_assets = sum(d$w * ast),
  ppl_income = sum(d$w_people * inc),  ppl_assets = sum(d$w_people * ast),
  ben_income = 12 * sum(d$w * d$ben * inc, na.rm = TRUE), ben_assets = 12 * sum(d$w * d$ben * ast, na.rm = TRUE))
ria <- tibble(version = "USDA RIA (published shares)",   # RIA Table 7 (FY2023 shares)
              hh_income = .054 * tot_hh, hh_assets = .115 * tot_hh,
              ppl_income = .047 * tot_ppl, ppl_assets = .129 * tot_ppl,
              ben_income = .012 * 12 * tot_ben, ben_assets = .143 * 12 * tot_ben)
headline <- bind_rows(
  ria,
  summ("USDA-style, newer data",       d$inc_usda, d$ast_usda),
  summ("Improved (main)",              d$inc_imp,  d$ast_imp),
  summ("Improved, low survey factor",  d$inc_imp,  d$ast_imp_lo),
  summ("Improved, high survey factor", d$inc_imp,  d$ast_imp_hi),
  summ("Improved, spend-down",         d$inc_imp,  d$ast_imp_sd)) %>%
  mutate(hh_total = hh_income + hh_assets, ppl_total = ppl_income + ppl_assets, ben_total = ben_income + ben_assets)

cat("\n== PART C. LOSING SNAP WITHOUT BBCE (FY2024 caseload; average month; benefits a year) ==\n")
cat("USDA's published shares are applied to the same FY2024 caseload so the rows compare directly.\n\n")
cat(sprintf("%-31s %21s %21s %21s %18s\n", "", "% households", "% people", "% benefits", "Total"))
cat(sprintf("%-31s %6s %6s %6s  %6s %6s %6s  %6s %6s %6s  %5s %5s %6s\n", "", "inc", "asset", "all",
            "inc", "asset", "all", "inc", "asset", "all", "hh M", "ppl M", "$B"))
for (i in seq_len(nrow(headline))) with(headline[i, ], cat(sprintf(
  "%-31s %6.1f %6.1f %6.1f  %6.1f %6.1f %6.1f  %6.1f %6.1f %6.1f  %5.2f %5.2f %6.2f\n", version,
  100 * hh_income / tot_hh, 100 * hh_assets / tot_hh, 100 * hh_total / tot_hh,
  100 * ppl_income / tot_ppl, 100 * ppl_assets / tot_ppl, 100 * ppl_total / tot_ppl,
  100 * ben_income / (12 * tot_ben), 100 * ben_assets / (12 * tot_ben), 100 * ben_total / (12 * tot_ben),
  hh_total / 1e6, ppl_total / 1e6, ben_total / 1e9)))
cat(sprintf("Denominators: %.2fM households, %.2fM people, $%.1fB benefits a year (all states, FY2024 QC).\n",
            tot_hh / 1e6, tot_ppl / 1e6, 12 * tot_ben / 1e9))
mb <- function(inc, ast) c(income = sum(d$w * d$ben * inc, na.rm = TRUE) / sum(d$w * inc),
                           assets = sum(d$w * d$ben * ast, na.rm = TRUE) / sum(d$w * ast))
cat(sprintf("Average monthly benefit of households losing SNAP: income $%.0f, assets $%.0f (USDA RIA: $110, $411)\n",
            mb(d$inc_imp, d$ast_imp)[1], mb(d$inc_imp, d$ast_imp)[2]))

# USDA Appendix C: % of households, participants and benefits losing SNAP (FY2019/2023)
ria_states <- tibble::tribble(
  ~state, ~ria_hh, ~ria_ppl, ~ria_ben,
  "Alabama", 9.7, 11.1, 10.7,       "Alaska", 0, 0, 0,                "Arizona", 21.4, 22.7, 20.9,
  "Arkansas", 0, 0, 0,              "California", 20.4, 20.5, 18.8,   "Colorado", 20.8, 23.5, 23.2,
  "Connecticut", 16.5, 17.4, 12.3,  "Delaware", 27.9, 29.3, 25.8,     "District of Columbia", 13.1, 12, 10.1,
  "Florida", 18.3, 19.3, 15.4,      "Georgia", 14.1, 14.9, 14.7,      "Guam", 8.5, 9.7, 3.6,
  "Hawaii", 15.6, 17.7, 16.9,       "Idaho", 19.2, 23.6, 24.9,        "Illinois", 15.2, 15.7, 14.3,
  "Indiana", 12.4, 14.8, 15.2,      "Iowa", 22.0, 24.7, 20.9,         "Kansas", 0, 0, 0,
  "Kentucky", 15.6, 15.4, 15.2,     "Louisiana", 8.7, 9.8, 10.8,      "Maine", 18.6, 21.4, 14.9,
  "Maryland", 18.3, 19.3, 14.7,     "Massachusetts", 20.3, 23.1, 17.2, "Michigan", 15.6, 16.6, 12.7,
  "Minnesota", 15.6, 17.3, 13.4,    "Mississippi", 1.1, 0.7, 0.1,     "Missouri", 1.0, 1.4, 0.7,
  "Montana", 21.6, 24.4, 20.4,      "Nebraska", 16, 18.9, 19.5,       "Nevada", 26.6, 26.8, 23.4,
  "New Hampshire", 14.3, 18.5, 13.9, "New Jersey", 15.6, 17, 14.8,    "New Mexico", 17.1, 19.7, 18.5,
  "New York", 17.8, 20.6, 16.2,     "North Carolina", 18.2, 18.1, 15.3, "North Dakota", 29.2, 32.9, 31.7,
  "Ohio", 12.4, 13.2, 11.9,         "Oklahoma", 10.5, 12.4, 12.9,     "Oregon", 22.9, 24.7, 23.2,
  "Pennsylvania", 17.2, 18.6, 16.4, "Rhode Island", 17.7, 19.3, 14.6, "South Carolina", 14.9, 16.1, 16.4,
  "South Dakota", 0.2, 0.4, 0,      "Tennessee", 0, 0, 0,             "Texas", 22.7, 21, 18.5,
  "Utah", 0.2, 0.2, 0.1,            "Vermont", 18.5, 22, 15.3,        "Virgin Islands", 6.0, 2.6, 0.5,
  "Virginia", 11.3, 13.1, 15.4,     "Washington", 27.7, 31.2, 28.5,   "West Virginia", 17.8, 18.8, 13.9,
  "Wisconsin", 19.7, 19.4, 14.3,    "Wyoming", 0, 0, 0)

state_results <- d %>%
  group_by(state = state_name) %>%
  summarise(n = n(), asset_rule = first(coalesce(state_rule, "No BBCE")), bbce_gross = first(bbce_gross),
            households = sum(w), participants = sum(w_people), benefits = 12 * sum(w * ben, na.rm = TRUE),
            usda_ppl_inc = sum(w_people * inc_usda), usda_ppl_ast = sum(w_people * ast_usda),
            imp_hh_inc  = sum(w * inc_imp),         imp_hh_ast  = sum(w * ast_imp),
            imp_ppl_inc = sum(w_people * inc_imp),  imp_ppl_ast = sum(w_people * ast_imp),
            imp_ben_inc = 12 * sum(w * ben * inc_imp, na.rm = TRUE),
            imp_ben_ast = 12 * sum(w * ben * ast_imp, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(usda_style_ppl_pct = 100 * (usda_ppl_inc + usda_ppl_ast) / participants,
         improved_ppl_pct   = 100 * (imp_ppl_inc + imp_ppl_ast) / participants,
         improved_hh        = imp_hh_inc + imp_hh_ast,
         improved_ppl       = imp_ppl_inc + imp_ppl_ast,
         improved_ben       = imp_ben_inc + imp_ben_ast,
         improved_ben_pct   = 100 * improved_ben / benefits) %>%
  left_join(ria_states, by = "state") %>%
  arrange(desc(improved_ben))
fwrite(state_results, file.path(OUT_DIR, "state_results.csv"))

cat("\n== By state: % of participants losing SNAP (USDA RIA Appendix C vs this analysis) ==\n")
print(state_results %>%
        transmute(state, asset_rule, n,
                  usda_ria = ria_ppl, usda_style = round(usda_style_ppl_pct, 1),
                  improved = round(improved_ppl_pct, 1),
                  improved_people_k = round(improved_ppl / 1e3, 1),
                  improved_ben_m = round(improved_ben / 1e6, 1)),
      n = Inf, width = Inf)

# =============================================================================
# PART D. Payment error rate (USDA does not estimate this)
# =============================================================================
# Steps (points of the error rate; they add up exactly):
#   1. Income drop: households the agency drops on income leave errors and benefits
#   2. Asset drop: each kept household weighted by (1 - asset probability)
#   3. Kept households QC finds ineligible on verified income: full benefit is error
#   4. Asset-test errors: assumed +1 pp in states with no asset test today,
#      weighted by their share of remaining benefits
# Baseline = QC public file (excludes cases QC found ineligible), so rates sit
# below the official ones; the CHANGES are the result.
impact <- function(bb, q) {
  B0 <- sum(bb$w * bb$ben, na.rm = TRUE);  E0 <- sum(bb$w * bb$err_now, na.rm = TRUE)
  wk <- bb$w * bb$sim_keep;                wa <- wk * (1 - q)
  Bk <- sum(wk * bb$ben, na.rm = TRUE);    Ek <- sum(wk * bb$err_now, na.rm = TRUE)
  Ba <- sum(wa * bb$ben, na.rm = TRUE);    Ea <- sum(wa * bb$err_now, na.rm = TRUE)
  extra <- if_else(bb$sim_inelig_i, bb$ben - coalesce(bb$err_now, 0), 0)
  ni <- bb$ni_test %in% "fail"; gi <- bb$gi_test %in% "fail"; eod <- bb$elderly_disabled_i %in% TRUE
  both <- ni & gi & !eod; net <- ni & !both; gross <- gi & !ni
  pp <- function(m) 100 * sum((wa * extra)[m & bb$sim_inelig_i], na.rm = TRUE) / Ba
  no_test <- sum((wa * bb$ben)[!bb$state_test], na.rm = TRUE) / Ba
  c(now = 100 * E0 / B0, income_drop = 100 * (Ek / Bk - E0 / B0), asset_drop = 100 * (Ea / Ba - Ek / Bk),
    gross_and_net = pp(both), gross_only = pp(gross), net_only = pp(net),
    asset_errors = 100 * ASSET_ERR_PP * no_test)
}
with_total <- function(x) c(x, without_bbce = sum(x))

bb <- d %>% filter(bbce_state_i) %>% mutate(limit_group = if_else(coalesce(bbce_gross, 200) < 165, "130-164%", "165-200%"))
per_tab <- cbind(
  "BBCE states" = with_total(impact(bb, bb$ast_imp)),
  "130-164%"    = with_total(impact(filter(bb, limit_group == "130-164%"), filter(bb, limit_group == "130-164%")$ast_imp)),
  "165-200%"    = with_total(impact(filter(bb, limit_group == "165-200%"), filter(bb, limit_group == "165-200%")$ast_imp)))
rownames(per_tab) <- c("Error rate now (with BBCE)", "Higher-income households not initially eligible",
                       "Higher-asset households not initially eligible", "Failing gross and net income test",
                       "Failing gross income test (only)", "Failing net income test (only)",
                       "Failing asset test (assumed)", "Error rate without BBCE")
cat("\n== PART D. PAYMENT ERROR RATE, BBCE STATES (first and last rows are rates in %; others are points) ==\n")
print(round(per_tab, 2))

cat("\nSensitivity (BBCE states):\n")
sens <- tibble(scenario = c("Main", "Low survey factor", "High survey factor", "Spend-down", "No asset-test errors"),
               q = list(bb$ast_imp, bb$ast_imp_lo, bb$ast_imp_hi, bb$ast_imp_sd, bb$ast_imp))
for (i in seq_len(nrow(sens))) {
  x <- impact(bb, sens$q[[i]])
  if (sens$scenario[i] == "No asset-test errors") x["asset_errors"] <- 0
  cat(sprintf("  %-22s %.2f%% -> %.2f%%  (%+.2f points)\n", sens$scenario[i], x["now"], sum(x), sum(x) - x["now"]))
}

# =============================================================================
# Comparison file: USDA (RIA Appendix C) vs this analysis (improved, main)
# =============================================================================
# Percent of each state's SNAP households, participants and benefits losing
# SNAP without BBCE (income + asset). USDA publishes only percentages by state,
# so both sides are percentages.
imp_main <- headline %>% filter(version == "Improved (main)")
comparison <- bind_rows(
  tibble(State = "All States",
         `Federal Households` = 16.9, `Federal Participants` = 17.6, `Federal Benefits` = 15.5,
         `Estimate Households`   = 100 * imp_main$hh_total  / tot_hh,
         `Estimate Participants` = 100 * imp_main$ppl_total / tot_ppl,
         `Estimate Benefits`     = 100 * imp_main$ben_total / (12 * tot_ben)),
  state_results %>%
    transmute(State = state,
              `Federal Households` = ria_hh, `Federal Participants` = ria_ppl, `Federal Benefits` = ria_ben,
              `Estimate Households`   = 100 * improved_hh / households,
              `Estimate Participants` = improved_ppl_pct,
              `Estimate Benefits`     = improved_ben_pct) %>%
    arrange(State)
) %>% mutate(across(-State, ~ round(.x, 1)))
fwrite(comparison, file.path(OUT_DIR, "loss_comparison.csv"))
cat("\nSaved loss_comparison.csv: % of households, participants and benefits losing SNAP, USDA vs this analysis\n")

# =============================================================================
# Same analysis WITHOUT adjustments
# =============================================================================
# Income on the agency's income (as in the main estimate); asset probability
# straight from the SIPP model: no survey-error factor (1), no state adjustment
# (2), and states that already test assets treated like every other state (3).
# Vehicles still follow each state's policy (part of how resources are counted).
cat("\n== WITHOUT ADJUSTMENTS (agency income + SIPP model at face value) ==\n")
d <- d %>% mutate(ast_raw = if_else(exp_imp, coalesce(p_imp_model, 0), 0))
raw <- summ("Unadjusted", d$inc_imp, d$ast_raw) %>%
  mutate(hh_total = hh_income + hh_assets, ppl_total = ppl_income + ppl_assets, ben_total = ben_income + ben_assets)
for (r in list(c("USDA RIA (published shares)", "ria"), c("Improved (main)", "imp"), c("Unadjusted", "raw"))) {
  x <- if (r[2] == "raw") raw else filter(headline, version == r[1])
  cat(sprintf("  %-28s households %5.1f%% (income %.1f + assets %.1f) | people %5.1f%% | benefits %5.1f%% | %.2fM households, %.2fM people, $%.2fB\n",
              r[1], 100 * x$hh_total / tot_hh, 100 * x$hh_income / tot_hh, 100 * x$hh_assets / tot_hh,
              100 * x$ppl_total / tot_ppl, 100 * x$ben_total / (12 * tot_ben),
              x$hh_total / 1e6, x$ppl_total / 1e6, x$ben_total / 1e9))
}

bb_raw <- d %>% filter(bbce_state_i)
x_raw  <- impact(bb_raw, bb_raw$ast_raw)
cat(sprintf("Error rate, BBCE states: %.2f%% -> %.2f%% (%+.2f points); without the assumed asset-test errors %+.2f points\n",
            x_raw[["now"]], sum(x_raw), sum(x_raw) - x_raw[["now"]], sum(x_raw) - x_raw[["now"]] - x_raw[["asset_errors"]]))
cat(sprintf("  of which: higher-asset households not initially eligible %+.2f points (main estimate: %+.2f)\n",
            x_raw[["asset_drop"]], per_tab["Higher-asset households not initially eligible", "BBCE states"]))

comparison_raw <- bind_rows(
  tibble(State = "All States",
         `Federal Households` = 16.9, `Federal Participants` = 17.6, `Federal Benefits` = 15.5,
         `Estimate Households`   = 100 * raw$hh_total  / tot_hh,
         `Estimate Participants` = 100 * raw$ppl_total / tot_ppl,
         `Estimate Benefits`     = 100 * raw$ben_total / (12 * tot_ben)),
  d %>%
    group_by(State = state_name) %>%
    summarise(`Estimate Households`   = 100 * sum(w * (inc_imp + ast_raw)) / sum(w),
              `Estimate Participants` = 100 * sum(w_people * (inc_imp + ast_raw)) / sum(w_people),
              `Estimate Benefits`     = 100 * sum(w * ben * (inc_imp + ast_raw), na.rm = TRUE) / sum(w * ben, na.rm = TRUE),
              .groups = "drop") %>%
    left_join(ria_states %>% transmute(State = state, `Federal Households` = ria_hh,
                                       `Federal Participants` = ria_ppl, `Federal Benefits` = ria_ben), by = "State") %>%
    select(State, `Federal Households`, `Federal Participants`, `Federal Benefits`,
           `Estimate Households`, `Estimate Participants`, `Estimate Benefits`) %>%
    arrange(State)
) %>% mutate(across(-State, ~ round(.x, 1)))
fwrite(comparison_raw, file.path(OUT_DIR, "loss_comparison_unadjusted.csv"))
cat("Saved loss_comparison_unadjusted.csv (same columns as loss_comparison.csv, estimates without adjustments)\n")
print(comparison_raw, n = Inf, width = Inf)

# =============================================================================
# USDA-style comparison file
# =============================================================================
# The RIA's method on newer data: QC-verified income tests; asset probability
# from the model fit on all BBCE states (SIPP income-eligible households), at
# face value, in every BBCE state; households failing both counted under income.
usda_row <- filter(headline, version == "USDA-style, newer data")
comparison_usda <- bind_rows(
  tibble(State = "All States",
         `Federal Households` = 16.9, `Federal Participants` = 17.6, `Federal Benefits` = 15.5,
         `Estimate Households`   = 100 * usda_row$hh_total  / tot_hh,
         `Estimate Participants` = 100 * usda_row$ppl_total / tot_ppl,
         `Estimate Benefits`     = 100 * usda_row$ben_total / (12 * tot_ben)),
  d %>%
    group_by(State = state_name) %>%
    summarise(`Estimate Households`   = 100 * sum(w * (inc_usda + ast_usda)) / sum(w),
              `Estimate Participants` = 100 * sum(w_people * (inc_usda + ast_usda)) / sum(w_people),
              `Estimate Benefits`     = 100 * sum(w * ben * (inc_usda + ast_usda), na.rm = TRUE) / sum(w * ben, na.rm = TRUE),
              .groups = "drop") %>%
    left_join(ria_states %>% transmute(State = state, `Federal Households` = ria_hh,
                                       `Federal Participants` = ria_ppl, `Federal Benefits` = ria_ben), by = "State") %>%
    select(State, `Federal Households`, `Federal Participants`, `Federal Benefits`,
           `Estimate Households`, `Estimate Participants`, `Estimate Benefits`) %>%
    arrange(State)
) %>% mutate(across(-State, ~ round(.x, 1)))
fwrite(comparison_usda, file.path(OUT_DIR, "loss_comparison_usda_style.csv"))
cat("\n== USDA-STYLE (RIA method, newer data) ==\n")
cat("Saved loss_comparison_usda_style.csv (same columns as loss_comparison.csv)\n")
print(comparison_usda, n = Inf, width = Inf)

# =============================================================================
# Error rate file
# =============================================================================
# Payment error rate now and without BBCE (main estimate), with each step, for
# every state and for BBCE-state groups. "QC" rates are from the QC public
# file (it excludes cases QC found ineligible, so they sit below the official
# rates); "Official + change" adds the simulated change to FNA's official FY2024
# rate. State changes rest on QC state samples, so treat them as approximate.
step_cols <- function(x) tibble(
  `Error Rate Now (QC)`                       = x[["now"]],
  `Higher-Income Households Dropped`          = x[["income_drop"]],
  `Higher-Asset Households Dropped`           = x[["asset_drop"]],
  `Failing Gross and Net Income Test`         = x[["gross_and_net"]],
  `Failing Gross Income Test Only`            = x[["gross_only"]],
  `Failing Net Income Test Only`              = x[["net_only"]],
  `Failing Asset Test (Assumed)`              = x[["asset_errors"]],
  `Error Rate Without BBCE (QC)`              = sum(x),
  `Change`                                    = sum(x) - x[["now"]],
  `Change Without Assumed Asset-Test Errors`  = sum(x) - x[["now"]] - x[["asset_errors"]])
groups_per <- bind_rows(
  step_cols(impact(bb, bb$ast_imp)) %>% mutate(State = "All BBCE States", BBCE = "Yes"),
  bb %>% mutate(limit_group = if_else(coalesce(bbce_gross, 200) < 165, "130-164%", "165-200%")) %>%
    group_by(limit_group) %>% group_modify(~ step_cols(impact(.x, .x$ast_imp))) %>% ungroup() %>%
    mutate(State = paste0("BBCE States, ", limit_group, " FPL gross limit"), BBCE = "Yes") %>% select(-limit_group))
states_per <- bind_rows(
  bb %>% group_by(State = state_name) %>% group_modify(~ step_cols(impact(.x, .x$ast_imp))) %>% ungroup() %>%
    mutate(BBCE = "Yes"),
  d %>% filter(!bbce_state_i) %>% group_by(State = state_name) %>%
    summarise(`Error Rate Now (QC)` = 100 * sum(w * err_now, na.rm = TRUE) / sum(w * ben, na.rm = TRUE), .groups = "drop") %>%
    mutate(`Error Rate Without BBCE (QC)` = `Error Rate Now (QC)`, Change = 0,
           `Change Without Assumed Asset-Test Errors` = 0, BBCE = "No"))
official <- fread(here("additional_data", "fns_payment_error_rates_fy2024.csv"), header = TRUE)
setnames(official, 1, "State")
official <- as_tibble(official) %>% transmute(State, `Official Error Rate FY2024` = as.numeric(payment_error_rate))
error_rates <- bind_rows(groups_per, arrange(states_per, State)) %>%
  left_join(official, by = "State") %>%
  mutate(`Official + Change` = `Official Error Rate FY2024` + Change) %>%
  select(State, BBCE, everything()) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
fwrite(error_rates, file.path(OUT_DIR, "error_rates.csv"))
cat("\n== ERROR RATES (main estimate) ==\nSaved error_rates.csv\n")
print(error_rates %>% select(State, BBCE, `Error Rate Now (QC)`, `Error Rate Without BBCE (QC)`, Change,
                             `Change Without Assumed Asset-Test Errors`, `Official Error Rate FY2024`, `Official + Change`),
      n = Inf, width = Inf)

sink()
cat("Done. Output in", OUT_DIR, "\n")
