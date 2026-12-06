# caseload_effects_by_year_people.R, extended: it also writes, for each state, the shares of households, people, and benefits that leave on income and on assets.
# Writes to the folder given as the fourth argument.
# Also writes the FY2023 and FY2024 cases pooled: removal_pooled_fy2023_2024_states.csv (the steps by state), removal_pooled_fy2023_2024_breakout.csv
# (errors that leave with households against new and larger errors, by state), and removal_pooled_fy2023_2024_tests.csv (all states, by income test).
# It differs from the removal script in one rule: states with their own asset limit (Texas, Idaho, Indiana, Nebraska) get a rate
# measured on the households of the no-asset-test states, by elderly or disabled member, in place of the script's single rate (see "states with their own
# asset limit" below; state_limit_bands.csv holds the rates). It also writes removal_pooled_fy2023_2024_current_policy.csv: the pooled figures with Idaho
# and Indiana taken out of BBCE and Louisiana given an asset test at the federal limit (see "current policy" below).
# The caseload steps of ending BBCE on each year's QC cases: FY2019, FY2022,
# FY2023 and FY2024, from the snap_qc modelling frame (reg_model_data.rds).
# The FY2024 rows are the caseload pieces of the estimate.
#
# Writes, in inputs/:
#   removal_by_year.csv               the steps by year and group of states
#   removal_by_year_states.csv        the same by state, with BBCE status and benefits
#   removal_by_year_tests.csv         BBCE states: the change by income test and for assets
#   removal_by_year_cliff_nature.csv  BBCE states: the households over the limits that stay,
#                                     by nature, timing and element of their first error
#
# The frame holds, for each case, the amounts the agency budgeted (rebuilt from
# the allotment issued and the error findings) and the amounts QC verified.
# That is what the step for households over the limits needs: a household the
# agency has under the federal income limits that QC finds over them stays on
# the caseload without BBCE, and its whole allotment is then in error, in place
# of the error counted now.
#
# The rules are those of the BBCE removal script (bbce_rule_analysis.R, not in
# this repository), Parts B and D, applied to each year with that year's
# poverty guidelines, BBCE status and error threshold. Part A of that script
# (the SIPP model of households over the resource limit) is evaluated as it
# is, with the survey factor taken from households that pass the income tests
# (the two-line change in removal_script_additions.R).
#
# Needs, outside this repository:
#   - bbce_rule_analysis.R, its SIPP December caches (data/sipp_dec_2022.rds,
#     _2023, _2024) and state_vehicle_rules.csv, the last two in one folder
#     (00_qc_analysis_file/sipp_assets/ in this repository),
#   - 00_qc_analysis_file/ as the working directory, for the additional_data/
#     tables that script reads,
#   - the analysis file reg_model_data.rds, built from the public QC files by
#     00_qc_analysis_file/1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R
#     (237,557 cases, FY2017-2019 and FY2022-2024).
#
#   cd 00_qc_analysis_file
#   Rscript <this file> <bbce_rule_analysis.R> <folder with the caches> <reg_model_data.rds> <output folder>
#
# What the frame leaves out. It has the cases whose agency amounts could be
# rebuilt: 91 to 92 percent of the households on the public QC file in each
# year, and no cases from Alaska, Hawaii, Guam or the Virgin Islands. Every
# figure this script writes is measured on the frame's cases: the error rate
# now, the changes, and the shares of households and benefits.
# The removal script run on all FY2024 public-file cases (inputs/caseload_steps_*)
# gives the cases outside the frame the QC-verified result as the agency's, so
# none of them can be a household the agency has under the limits and QC finds
# over. Restricted to the frame's cases it gives the figures written here.
#
# The asset model is fit on SIPP December 2022-2024. For FY2019 and FY2022 it
# predicts with the earliest of those years.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4, file.exists(args[1]), dir.exists(args[2]), file.exists(args[3]), dir.exists(args[4]))
YEARS <- c(2019, 2022, 2023, 2024)

# ---- Part A of the removal script, with the survey factor from income-eligible households
src <- readLines(args[1], warn = FALSE)
end <- grep("^# PART B\\. QC", src); stopifnot(length(end) == 1)
src <- src[seq_len(end - 2)]
src <- sub("^ASSET_DIR <- .*", "ASSET_DIR <- args[2]", src)
src <- sub("^OUT_DIR   <- .*", "OUT_DIR   <- tempdir()", src)
src <- src[!startsWith(src, "sink(")]
swap <- function(old, new) { stopifnot(sum(src == old) == 1); src[src == old] <<- new }
swap('nb <- expose[state_rule == "No BBCE"]', 'nb <- expose[state_rule == "No BBCE" & inc_fail == FALSE]')
swap('bb_rate <- expose[bbce_i == TRUE, wmean(above, w_hh)]',
     'bb_rate <- expose[state_rule == "BBCE, no asset test" & inc_fail == FALSE, wmean(above, w_hh)]')
eval(parse(text = src))

# ---- states with their own asset limit. The removal script gives these states one rate
# (p_state_test): the share of survey households in them between the federal limit and the state's limit. In the
# SIPP years used that rate rests on six households, five in Texas and one in Indiana, none with an elderly or
# disabled member; Nebraska, whose limit is $25,000 on liquid assets, has three survey households in all. Here the
# rate is measured on the income-eligible households of the states with no asset test (2,659 survey households),
# separately for households with and without an elderly or disabled member (their federal limits differ):
#   band_rate    of the households holding no more than the state's limit, the share over the federal limit.
#                Used as the rate where the state's limit is under $10,000 (Texas, Idaho, Indiana: $5,000).
#   band_share   band_rate over the share of all the households that are over the federal limit. Where the state's
#                limit is $10,000 or more (Nebraska) the model's prediction is multiplied by it, because most
#                households over the federal limit are under a limit that high.
nt_band <- expose[state_rule == "BBCE, no asset test" & inc_fail == FALSE]
band_tab <- function(L, by = NULL) nt_band[, .(state_limit = L, households = .N, n_band = sum(above == 1 & countable <= L),
  over_federal = wmean(above, w_hh), over_state_limit = wmean(above == 1 & countable > L, w_hh),
  band_rate = sum(w_hh * (above == 1 & countable <= L)) / sum(w_hh * !(above == 1 & countable > L))), keyby = by]
LIMS <- sort(unique(unlist(lapply(YEARS, function(y) { v <- state_status(y)$state_limit; v[!is.na(v) & v > 0] }))))
BAND <- rbindlist(lapply(LIMS, band_tab, by = "eod_hh")); BAND[, band_share := band_rate / over_federal]
BAND_ALL <- rbindlist(lapply(LIMS, band_tab)); BAND_ALL[, band_share := band_rate / over_federal]
setnames(BAND, "eod_hh", "elderly_disabled_i")
cat(sprintf("\nStates with their own asset limit: the removal script's single rate is %.2f%% (%d survey households in those states)\n", 100 * p_state_test, nrow(st_test)))
cat("Rates measured on the no-asset-test states, by the state's limit and elderly or disabled member:\n"); print(BAND); print(BAND_ALL)

# Poverty guidelines of the calendar year before the fiscal year, for the two years the script does not carry
FPL <- rbind(FPL, data.table(fy = rep(c(2019, 2022), each = 3), region_fpl = rep(c("us48", "alaska", "hawaii"), 2),
                             fpl_base = c(12140, 15180, 13960, 12880, 16090, 14820),
                             fpl_add  = c( 4320,  5400,  4970,  4540,  5680,  5220)))

frame <- readRDS(args[3])
frame <- frame[frame$fiscal_year %in% YEARS, ]
NUMV <- c("excl_fscsded", "fsearn", "fsunearn", "fsgrinc", "fsusize", "fsnet_allow_negative", "fsnelder", "fsndis", "cat_elig", "pure_pa",
          "HH_size_n", "rawearn_nominal", "rawunearn_nominal", "rawcsded_nominal", "net_income_allow_neg", "total_error_amount",
          "rawben", "rawben_prorated", "fywgt", "fsnkid", "fssocsec", "fsssi", "fstanf", "fssltexp", "grosscrn", "netscrn",
          "nature1", "element1", "occdate1", "rcntactn", "status")
stopifnot(NUMV %in% names(frame), c("over_threshold", "proration_backed_out_i", "state_name") %in% names(frame))

# ---- the steps, in points of the error rate of the cases given (Part D of the removal script)
#   now                 error rate now: errors over the threshold, over benefits issued
#   leave_on_income     households over the federal income limits on the agency's amounts leave
#   leave_on_assets     households leave in proportion to their probability of being over the resource limit
#   cliff               households kept on the agency's amounts that QC finds over the limits:
#                       the whole allotment in place of the error counted now
#   eligible_after      errors of the households that stay eligible, over the benefits still issued
#   cliff_whole_allotment, cliff_error_now   the allotments of the cliff households and the errors
#                       counted on them now, over the benefits still issued; cliff is their difference
steps <- function(x) {
  q <- x$ast_imp
  B0 <- sum(x$w * x$ben);  E0 <- sum(x$w * x$err_now)
  wk <- x$w * x$sim_keep;  wa <- wk * (1 - q)
  Bk <- sum(wk * x$ben);   Ek <- sum(wk * x$err_now)
  Ba <- sum(wa * x$ben);   Ea <- sum(wa * x$err_now)
  cl <- x$sim_inelig_i
  pp <- function(m) 100 * sum((wa * (x$ben - x$err_now))[m & cl]) / Ba
  data.frame(
    cases = nrow(x), states = length(unique(x$state_name)), households_millions = sum(x$w) / 1e6, benefits_billions = 12 * B0 / 1e9,
    now = 100 * E0 / B0, leave_on_income = 100 * (Ek / Bk - E0 / B0), leave_on_assets = 100 * (Ea / Ba - Ek / Bk),
    cliff = pp(TRUE), cliff_gross_only = pp(x$cliff_grp %in% "gross only"), cliff_gross_and_net = pp(x$cliff_grp %in% "gross and net"),
    cliff_net_only = pp(x$cliff_grp %in% "net only"),
    eligible_after = 100 * sum((wa * x$err_now)[!cl]) / Ba, benefits_no_longer_issued_pct = 100 * (1 - Ba / B0),
    income_leavers_households_pct = 100 * sum(x$w[!x$sim_keep]) / sum(x$w), income_leavers_benefits_pct = 100 * (1 - Bk / B0),
    asset_leavers_households_pct = 100 * sum(wk * q) / sum(x$w), asset_leavers_benefits_pct = 100 * (Bk - Ba) / B0,
    people_millions = sum(x$w * x$fs_size) / 1e6,
    income_leavers_people_pct = 100 * sum((x$w * x$fs_size)[!x$sim_keep]) / sum(x$w * x$fs_size),
    asset_leavers_people_pct = 100 * sum(wk * q * x$fs_size) / sum(x$w * x$fs_size),
    cliff_cases = sum(cl), cliff_households_pct = 100 * sum(wa[cl]) / sum(wa),
    cliff_whole_allotment = 100 * sum((wa * x$ben)[cl]) / Ba, cliff_error_now = 100 * sum((wa * x$err_now)[cl]) / Ba,
    cliff_with_error_now_pct = 100 * sum(wa[cl & x$err_now > 0]) / sum(wa[cl]),
    cliff_mean_allotment = sum((wa * x$ben)[cl]) / sum(wa[cl]), cliff_mean_error_now = sum((wa * x$err_now)[cl]) / sum(wa[cl]))
}

# ---- the change by test. Two effects for each income test:
#   leave: households over the limit on the agency's amounts leave, with their benefits and errors.
#          For exclusive groups g the change is additive: (R0 x B_g - E_g) / B_kept, with R0 the error
#          rate now and B_g, E_g the group's benefits and errors.
#   cliff: households kept on the agency's amounts that QC finds over the limit: (B_g - E_g) / B_after.
# A household is put under the gross test, the net test, or both, by the tests it fails.
by_test <- function(bt) {
  B0 <- sum(bt$w * bt$ben); E0 <- sum(bt$w * bt$err_now); R0 <- E0 / B0; H0 <- sum(bt$w)
  Bk <- sum((bt$w * bt$ben)[bt$sim_keep])
  bt$wa <- bt$w * bt$sim_keep * (1 - bt$ast_imp); Ha <- sum(bt$wa); Ba <- sum(bt$wa * bt$ben)
  leave <- bt %>% filter(!sim_keep) %>% group_by(test = leave_grp) %>%
    summarise(effect = "leave", cases = n(), households_pct = 100 * sum(w) / H0, benefits_pct = 100 * sum(w * ben) / B0,
              mean_benefit = sum(w * ben) / sum(w), error_rate_of_group = 100 * sum(w * err_now) / sum(w * ben),
              points = 100 * (R0 * sum(w * ben) - sum(w * err_now)) / Bk, .groups = "drop")
  cliff <- bt %>% filter(sim_inelig_i) %>% group_by(test = cliff_grp) %>%
    summarise(effect = "cliff", cases = n(), households_pct = 100 * sum(wa) / Ha, benefits_pct = 100 * sum(wa * ben) / Ba,
              mean_benefit = sum(wa * ben) / sum(wa), error_rate_of_group = 100 * sum(wa * err_now) / sum(wa * ben),
              points = 100 * sum(wa * (ben - err_now)) / Ba, .groups = "drop")
  wq <- bt$w * bt$sim_keep * bt$ast_imp   # households that leave on the asset test, after the income leavers
  assets <- tibble(test = "assets", effect = "leave", cases = NA_integer_, households_pct = 100 * sum(wq) / H0, benefits_pct = 100 * sum(wq * bt$ben) / B0,
                   mean_benefit = sum(wq * bt$ben) / sum(wq), error_rate_of_group = 100 * sum(wq * bt$err_now) / sum(wq * bt$ben),
                   points = 100 * (sum(bt$wa * bt$err_now) / Ba - sum((bt$w * bt$err_now)[bt$sim_keep]) / Bk))
  allrow <- tibble(test = "all households now", effect = "", cases = nrow(bt), households_pct = 100, benefits_pct = 100, mean_benefit = B0 / H0,
                   error_rate_of_group = 100 * R0, points = NA_real_)
  bind_rows(leave, cliff, assets, allrow)
}

# ---- the households over the limits that stay: what their errors are. The whole error of a case is put
# on its first element. Responsibility is read from the nature code. Timing is the occurrence date of the
# first variance against the date of the most recent certification action, not the time-period code.
cliff_nature <- function(bt) {
  ym <- function(v) (v %/% 100) * 12 + v %% 100
  bt$wa <- bt$w * bt$sim_keep * (1 - bt$ast_imp); Ba <- sum(bt$wa * bt$ben)
  cl <- bt %>% filter(sim_inelig_i) %>% mutate(has_err = err_now > 0,
    kind = case_when(!has_err ~ "no error counted now", nature1 == 35 ~ "unreported source of income", nature1 == 39 ~ "went from unemployed to employed",
                     nature1 == 37 ~ "all income from the source known but not included", nature1 == 38 ~ "more income from a known source than budgeted", TRUE ~ "other natures"),
    side = case_when(kind %in% c("unreported source of income", "went from unemployed to employed") ~ "client", kind == "all income from the source known but not included" ~ "agency",
                     kind == "more income from a known source than budgeted" ~ "leans agency", kind == "other natures" ~ "other", TRUE ~ "none"))
  tot_b <- sum(cl$wa * cl$ben)
  kinds <- cl %>% group_by(side, kind) %>%
    summarise(cases = n(), benefits_pct_of_all = 100 * sum(wa * ben) / Ba, share_of_group_benefits = 100 * sum(wa * ben) / tot_b,
              already_error_pct = 100 * sum(wa * err_now) / sum(wa * ben), points = 100 * sum(wa * (ben - err_now)) / Ba, .groups = "drop") %>% mutate(table = "cliff by nature")
  z <- cl %>% filter(!has_err)
  noerr <- tibble(table = "no error now", kind = c("median recorded difference, dollars", "largest recorded difference, dollars", "median verified gross income, percent of poverty"),
                  points = c(median(z$total_error_amount, na.rm = TRUE), max(z$total_error_amount, na.rm = TRUE), median(z$fs_gross_pct, na.rm = TRUE)))
  fv <- bt %>% transmute(grp = case_when(sim_inelig_i ~ "cliff", !sim_keep ~ "leave on income", TRUE ~ "all other households"),
                         d = w * if_else(sim_keep, 1 - ast_imp, 1) * err_now, status, element = element1,
                         occ = ifelse(is.na(occdate1) | occdate1 >= 999999, NA, ym(occdate1)), act = ym(rcntactn %/% 100)) %>%
    filter(status == 2, d > 0, !is.na(element)) %>%
    mutate(when = case_when(is.na(occ) | is.na(act) ~ "date unknown", occ < act ~ "before the month of the most recent certification action", occ == act ~ "in that month", TRUE ~ "after it"),
           about = case_when(element %in% c(311, 312, 314) ~ "earned income", element %in% c(321, 323) | (element >= 361 & element <= 366) ~ "deductions",
                             element >= 300 & element < 500 ~ "unearned income", element < 200 ~ "non-financial rules", TRUE ~ "other"))
  sh <- function(v) fv %>% group_by(side = grp, kind = .data[[v]]) %>% summarise(cases = n(), dollars = sum(d), .groups = "drop") %>% group_by(side) %>%
    mutate(points = 100 * dollars / sum(dollars), table = v) %>% ungroup() %>% select(table, side, kind, cases, points)
  bind_rows(kinds, noerr, sh("when"), sh("about")) %>% select(table, side, kind, everything())
}

# ---- Part B of the removal script on one year of the frame, then the tables
run_year <- function(qc_fy) {
  hhs <- FPL[FPL$fy == qc_fy]; stopifnot(nrow(hhs) == 3)
  fplm <- function(state_name, hh_size, pct) {
    region <- case_when(state_name == "Alaska" ~ "alaska", state_name == "Hawaii" ~ "hawaii", TRUE ~ "us48")
    g <- hhs[match(region, hhs$region_fpl)]
    ceiling((g$fpl_base + (hh_size - 1) * g$fpl_add) * pct / 12)
  }
  st_qc <- as_tibble(state_status(qc_fy))
  d <- frame[frame$fiscal_year == qc_fy, ] %>%
    mutate(across(all_of(NUMV), ~ as.numeric(.x))) %>%
    mutate(cs_excl       = coalesce(excl_fscsded, 0),                    # child support excluded from gross
           cs_excluded_i = cs_excl > 0,
           fs_gross_full = coalesce(fsearn + fsunearn, fsgrinc),
           fs_size       = fsusize,
           fs_gross      = fs_gross_full - cs_excl,
           fs_net        = fsnet_allow_negative,
           fs_gross_pct  = 100 * fs_gross / fplm(state_name, fs_size, 1),
           elderly_disabled_i = fsnelder + fsndis > 0) %>%
    # federal tests on the QC-verified amounts
    mutate(gi_test = if_else(fs_gross <= fplm(state_name, fs_size, 1.30), "pass", "fail"),
           ni_test = if_else(fs_net   <= fplm(state_name, fs_size, 1.00), "pass", "fail"),
           FED_EL  = (gi_test == "pass" & ni_test == "pass") | (elderly_disabled_i & ni_test == "pass")) %>%
    group_by(state_name) %>%
    mutate(bbce_state_i = mean(cat_elig >= 1, na.rm = TRUE) >= 0.5) %>%  # BBCE state: half or more of its cases categorically eligible
    ungroup() %>%
    # federal tests on the amounts the agency budgeted
    mutate(pure_pa_i = pure_pa %in% 1,
           raw_size  = HH_size_n,
           raw_gross = rawearn_nominal + rawunearn_nominal - if_else(cs_excluded_i, coalesce(rawcsded_nominal, 0), 0),
           raw_net   = net_income_allow_neg,
           g_raw     = !elderly_disabled_i & raw_gross > fplm(state_name, raw_size, 1.30),
           n_raw     = raw_net > fplm(state_name, raw_size, 1.00),
           raw_el    = !g_raw & !n_raw,
           sim_keep  = !bbce_state_i | pure_pa_i | raw_el,
           sim_inelig_i = sim_keep & bbce_state_i & !pure_pa_i & !FED_EL,   # kept, and QC finds it over the limits
           g_fs = gi_test == "fail" & !elderly_disabled_i, n_fs = ni_test == "fail",
           leave_grp = case_when(sim_keep ~ NA_character_, g_raw & n_raw ~ "gross and net", g_raw ~ "gross only", n_raw ~ "net only"),
           cliff_grp = case_when(!sim_inelig_i ~ NA_character_, g_fs & n_fs ~ "gross and net", g_fs ~ "gross only", n_fs ~ "net only"),
           err_now   = coalesce(total_error_amount, 0) * (over_threshold == "1"),
           ben       = if_else(proration_backed_out_i %in% TRUE, rawben_prorated, rawben),   # the allotment issued
           w         = fywgt) %>%
    left_join(st_qc %>% select(state_name, state_limit, state_rule, bbce_gross, gl_grp), by = "state_name") %>%
    mutate(gl_grp = coalesce(gl_grp, "200"), state_test = coalesce(state_limit, 0) > 0)
  stopifnot(!anyNA(d[c("FED_EL", "raw_el", "ben", "w", "err_now", "bbce_state_i")]), !anyNA(d$leave_grp[!d$sim_keep]), !anyNA(d$cliff_grp[d$sim_inelig_i]))
  # the frame carries the gross and net screens of the QC file: they check the guidelines used here
  cat(sprintf("FY%d: %s cases; 130 percent limit equals the file's gross screen in %.2f%% of cases, the net limit in %.2f%%\n", qc_fy,
              format(nrow(d), big.mark = ","), 100 * mean(d$grosscrn == fplm(d$state_name, d$fs_size, 1.30), na.rm = TRUE),
              100 * mean(d$netscrn == fplm(d$state_name, d$fs_size, 1.00), na.rm = TRUE)))

  # households over the resource limit: the SIPP model of the removal script
  qa <- asset_features(size = d$fs_size, kids = d$fsnkid > 0, eod = d$elderly_disabled_i, earn = d$fsearn > 0, ss = d$fssocsec > 0,
                       ssi = d$fsssi > 0, tanf = d$fstanf > 0, gross_pct = 100 * d$fs_gross_full / fplm(d$state_name, d$fs_size, 1),
                       shelter = d$fssltexp, gl_grp = d$gl_grp, yr = as.character(min(max(qc_fy, min(SIPP_YEARS)), max(SIPP_YEARS))))
  d <- d %>%
    left_join(st_adj %>% as_tibble() %>% select(state_name, state_adj = adj), by = "state_name") %>%
    left_join(as_tibble(BAND)[c("state_limit", "elderly_disabled_i", "band_rate", "band_share")], by = c("state_limit", "elderly_disabled_i")) %>%
    mutate(p_imp_model = as.numeric(predict(fit_imp, newdata = qa, type = "response")),
           p_imp   = case_when(!state_test ~ pmin(1, p_imp_model * coalesce(state_adj, 1)),   # no asset test: the model, with the state adjustment
                               state_limit < 10000 ~ band_rate,                               # state limit under $10,000: the band's rate
                               TRUE ~ pmin(1, p_imp_model) * band_share),                     # higher state limit: the model, times the share under the limit
           ast_imp = if_else(bbce_state_i & !pure_pa_i & sim_keep, NF[["main"]] * coalesce(p_imp, 0), 0))

  by_state <- d %>% group_by(state = state_name) %>%
    group_modify(~ cbind(data.frame(asset_rule = coalesce(.x$state_rule[1], "No BBCE"), bbce_gross = .x$bbce_gross[1], bbce_by_qc = .x$bbce_state_i[1],
                                    benefits = 12 * sum(.x$w * .x$ben), state_limit = .x$state_limit[1]),
                         steps(.x)[c("cases", "households_millions", "people_millions", "now", "leave_on_income", "leave_on_assets", "cliff", "eligible_after", "cliff_whole_allotment", "cliff_error_now",
                                     "benefits_no_longer_issued_pct", "cliff_cases", "income_leavers_households_pct", "asset_leavers_households_pct",
                                     "income_leavers_people_pct", "asset_leavers_people_pct", "income_leavers_benefits_pct", "asset_leavers_benefits_pct")])) %>%
    ungroup() %>% mutate(fiscal_year = qc_fy) %>% select(fiscal_year, everything())
  bb <- d[d$bbce_state_i, ]
  cat("net-only households: share elderly or disabled, and share of one or two people
")
  print(as.data.frame(bb %>% filter(leave_grp %in% "net only" | cliff_grp %in% "net only") %>% group_by(grp = if_else(!sim_keep, "leave", "cliff")) %>%
          summarise(n = n(), eld_dis_pct = round(100 * weighted.mean(elderly_disabled_i, w), 1), size_1_2_pct = round(100 * weighted.mean(raw_size <= 2, w), 1))))
  rows <- rbind(cbind(fiscal_year = qc_fy, group = "BBCE states", steps(bb)),
                cbind(fiscal_year = qc_fy, group = "BBCE states, 130-164% gross limit", steps(bb[coalesce(bb$bbce_gross, 200) < 165, ])),
                cbind(fiscal_year = qc_fy, group = "BBCE states, 165-200% gross limit", steps(bb[coalesce(bb$bbce_gross, 200) >= 165, ])),
                cbind(fiscal_year = qc_fy, group = "All states", steps(d)))
  list(rows = rows, states = by_state, tests = cbind(fiscal_year = qc_fy, by_test(bb)), nature = cbind(fiscal_year = qc_fy, cliff_nature(bb)), d = d)
}

out <- lapply(YEARS, run_year)

# ---- FY2023 and FY2024 pooled: the cases of both years together. Each year's weights are halved, so households
# and benefits are two-year averages; shares and error-rate steps are those of the pooled cases.
POOL_COLS <- c("cases", "households_millions", "people_millions", "now", "leave_on_income", "leave_on_assets", "cliff", "eligible_after", "cliff_whole_allotment", "cliff_error_now",
               "benefits_no_longer_issued_pct", "cliff_cases", "income_leavers_households_pct", "asset_leavers_households_pct",
               "income_leavers_people_pct", "asset_leavers_people_pct", "income_leavers_benefits_pct", "asset_leavers_benefits_pct")
pool <- bind_rows(lapply(out[YEARS %in% c(2023, 2024)], `[[`, "d")) %>% mutate(w = w / 2)
stopifnot(setequal(unique(pool$fiscal_year), c(2023, 2024)))
chk <- pool %>% group_by(state_name) %>% summarise(k = n_distinct(bbce_state_i), r = n_distinct(coalesce(state_rule, "No BBCE")), y = n_distinct(fiscal_year))
stopifnot(chk$k == 1, chk$r == 1, chk$y == 2)   # every state in both years, with the same BBCE status and asset rule
pooled_states <- pool %>% group_by(state = state_name) %>%
  group_modify(~ cbind(data.frame(asset_rule = coalesce(.x$state_rule[1], "No BBCE"), bbce_gross = .x$bbce_gross[1], bbce_by_qc = .x$bbce_state_i[1],
                                  benefits = 12 * sum(.x$w * .x$ben), state_limit = .x$state_limit[1]), steps(.x)[POOL_COLS])) %>% ungroup() %>% as.data.frame()
pooled <- rbind(cbind(data.frame(state = "All states", asset_rule = "", bbce_gross = NA, bbce_by_qc = NA, benefits = 12 * sum(pool$w * pool$ben), state_limit = NA), steps(pool)[POOL_COLS]), pooled_states)
numc <- names(pooled)[sapply(pooled, is.double)]; pooled[numc] <- lapply(pooled[numc], round, 6); pooled$benefits <- round(pooled$benefits)
write.csv(pooled, file.path(args[4], "removal_pooled_fy2023_2024_states.csv"), row.names = FALSE, na = "")
bands <- rbind(cbind(group = "all households", as.data.frame(BAND_ALL)),
               cbind(group = ifelse(BAND$elderly_disabled_i, "elderly or disabled member", "no elderly or disabled member"), as.data.frame(BAND)[names(BAND_ALL)]))
bands[sapply(bands, is.double)] <- lapply(bands[sapply(bands, is.double)], round, 6)
write.csv(bands, file.path(args[4], "state_limit_bands.csv"), row.names = FALSE)

# ---- current policy: the pooled cases with the changes in state policy since fiscal year 2024, from our review of
# state BBCE policies (USDA's BBCE charts and state sources). Idaho and Indiana are taken to have
# ended BBCE, so the rule changes nothing there. Louisiana is taken to keep BBCE with an asset test at the federal
# limit, so no household there leaves on assets; its income figures are left as measured. Indiana's change is in the
# policy file (bbce_asset.csv); Idaho's and Louisiana's are not confirmed. Alaska and Arkansas adopted BBCE after
# these cases and cannot be measured on them.
CUR_NO_BBCE <- c("Idaho", "Indiana"); CUR_FEDERAL_ASSET_TEST <- c("Louisiana")
cur <- pool %>% mutate(off = state_name %in% CUR_NO_BBCE, sim_keep = sim_keep | off, sim_inelig_i = sim_inelig_i & !off,
                       ast_imp = if_else(off | state_name %in% CUR_FEDERAL_ASSET_TEST, 0, ast_imp))
cur_states <- cur %>% group_by(state = state_name) %>%
  group_modify(~ cbind(data.frame(benefits = 12 * sum(.x$w * .x$ben)), steps(.x)[POOL_COLS])) %>% ungroup() %>% as.data.frame()
cur_out <- rbind(cbind(data.frame(state = "All states", benefits = 12 * sum(cur$w * cur$ben)), steps(cur)[POOL_COLS]), cur_states)
numk <- names(cur_out)[sapply(cur_out, is.double)]; cur_out[numk] <- lapply(cur_out[numk], round, 6); cur_out$benefits <- round(cur_out$benefits)
write.csv(cur_out, file.path(args[4], "removal_pooled_fy2023_2024_current_policy.csv"), row.names = FALSE, na = "")
cat("\nCurrent policy, pooled, all states:\n"); print(cur_out[1, c("income_leavers_households_pct", "asset_leavers_households_pct", "leave_on_income", "cliff", "leave_on_assets")], row.names = FALSE)
cat("\nLouisiana, pooled, by income test (its net income test, if it now applies one, would remove the net-only rows):\n")
print(as.data.frame(by_test(pool[pool$state_name == "Louisiana", ])) %>% mutate(across(where(is.double), ~ round(.x, 3))), row.names = FALSE)

# ---- pooled breakout: the errors that leave with households, against new errors and larger errors.
#   income_leavers_*, asset_leavers_*   households that leave: their share of error dollars now and their own error rate
#   cliff_new_errors      households kept that QC finds over the limits and that have no error counted now:
#                         their whole allotment becomes an error (points of the error rate after)
#   cliff_larger_errors   the same households where an error is counted now: the whole allotment less that error
#   rate_after            error rate of the cases after the three steps, before any errors in applying an asset test
breakout <- function(x) {
  q <- x$ast_imp; w <- x$w; E0 <- sum(w * x$err_now)
  wk <- w * x$sim_keep; wa <- wk * (1 - q); wq <- wk * q; Ba <- sum(wa * x$ben); lv <- !x$sim_keep; cl <- x$sim_inelig_i
  r <- function(a, b) if (isTRUE(b > 0)) 100 * a / b else NA_real_
  s <- steps(x)
  cbind(s[c("cases", "households_millions", "now", "leave_on_income", "leave_on_assets", "cliff", "eligible_after",
            "income_leavers_households_pct", "income_leavers_benefits_pct", "asset_leavers_households_pct", "asset_leavers_benefits_pct",
            "cliff_cases", "cliff_households_pct", "cliff_with_error_now_pct", "cliff_whole_allotment", "cliff_error_now", "cliff_mean_allotment", "cliff_mean_error_now")],
        data.frame(
          income_leavers_cases = sum(lv),
          income_leavers_error_share_pct = r(sum((w * x$err_now)[lv]), E0), income_leavers_error_rate = r(sum((w * x$err_now)[lv]), sum((w * x$ben)[lv])),
          asset_leavers_error_share_pct = r(sum(wq * x$err_now), E0), asset_leavers_error_rate = r(sum(wq * x$err_now), sum(wq * x$ben)),
          cliff_no_error_cases = sum(cl & x$err_now == 0),
          cliff_new_errors = r(sum((wa * x$ben)[cl & x$err_now == 0]), Ba), cliff_larger_errors = r(sum((wa * (x$ben - x$err_now))[cl & x$err_now > 0]), Ba),
          rate_after = s$eligible_after + s$cliff_whole_allotment))
}
bo_states <- pool %>% group_by(state = state_name) %>% group_modify(~ breakout(.x)) %>% ungroup() %>% as.data.frame()
bo <- rbind(cbind(state = "All states", breakout(pool)), bo_states)
numb <- names(bo)[sapply(bo, is.double)]; bo[numb] <- lapply(bo[numb], round, 6)
stopifnot(abs(bo$cliff_new_errors + bo$cliff_larger_errors - bo$cliff) < 1e-5 | is.na(bo$cliff_new_errors),
          abs(bo$now + bo$leave_on_income + bo$leave_on_assets + bo$cliff - bo$rate_after) < 1e-5)
write.csv(bo, file.path(args[4], "removal_pooled_fy2023_2024_breakout.csv"), row.names = FALSE, na = "")
pt <- as.data.frame(by_test(pool)); nump <- names(pt)[sapply(pt, is.double)]; pt[nump] <- lapply(pt[nump], round, 6)
write.csv(pt, file.path(args[4], "removal_pooled_fy2023_2024_tests.csv"), row.names = FALSE, na = "")
cat("\nPooled breakout, all states:\n"); print(t(bo[1, -1])); cat("\nPooled, all states, by test:\n"); print(pt, row.names = FALSE)
cat("
FY2023 and FY2024 pooled, all states:
"); print(pooled[1, c("cases", "households_millions", "now", "leave_on_income", "cliff", "leave_on_assets", "cliff_cases", "income_leavers_households_pct", "asset_leavers_households_pct")], row.names = FALSE)
bind <- function(k, digits) { x <- as.data.frame(do.call(rbind, lapply(out, `[[`, k)))
  num <- names(x)[sapply(x, is.double)]; x[num] <- lapply(x[num], round, digits); x }
rows <- bind("rows", 6); rows$change <- round(rows$leave_on_income + rows$leave_on_assets + rows$cliff, 6)
states <- bind("states", 6); states$benefits <- round(states$benefits)
tests <- bind("tests", 6); nature <- bind("nature", 6)
write.csv(rows, file.path(args[4], "removal_by_year.csv"), row.names = FALSE)
write.csv(states, file.path(args[4], "removal_by_year_states.csv"), row.names = FALSE, na = "")
write.csv(tests, file.path(args[4], "removal_by_year_tests.csv"), row.names = FALSE, na = "")
write.csv(nature, file.path(args[4], "removal_by_year_cliff_nature.csv"), row.names = FALSE, na = "")
cat(sprintf("\nsurvey factor %.2f\n", NF[["main"]]))
print(rows[c("fiscal_year", "group", "cases", "states", "benefits_billions", "now", "leave_on_income", "leave_on_assets", "cliff", "change")], row.names = FALSE)
print(rows[c("fiscal_year", "group", "cliff_cases", "cliff_households_pct", "cliff_whole_allotment", "cliff_error_now", "cliff_gross_only", "cliff_gross_and_net",
             "cliff_net_only", "cliff_with_error_now_pct", "cliff_mean_allotment", "cliff_mean_error_now")], row.names = FALSE)
cat("\nby test, FY2024\n"); print(tests[tests$fiscal_year == 2024, ], row.names = FALSE)
cat("\ncliff by nature, FY2024\n"); print(nature[nature$fiscal_year == 2024, ], row.names = FALSE)
cat("\nstates whose BBCE status in the QC file differs from the state table\n")
print(as.data.frame(states[(states$asset_rule != "No BBCE") != states$bbce_by_qc, 1:6]), row.names = FALSE)

cat("
== people ==
"); print(rows[rows$group == "All states", c("fiscal_year", "households_millions", "people_millions", "benefits_billions", "income_leavers_households_pct", "asset_leavers_households_pct", "income_leavers_people_pct", "asset_leavers_people_pct", "income_leavers_benefits_pct", "asset_leavers_benefits_pct", "benefits_no_longer_issued_pct")], row.names = FALSE)

# ---- current policy, all rows: Idaho and Indiana with no BBCE, and Louisiana with an asset test at the federal limit
# (no households leaving on assets, no asset-test errors). This section makes those changes to the cases and reruns the
# steps, so that the All states rows and every column agree with the state rows. The files written above are unchanged:
# they hold policy as it was in fiscal years 2023 and 2024, and the cost share simulation reads them. Asset-test errors
# are not caseload steps; they are set in cost_share_simulation/state_inputs.csv.
#   removal_by_year_states_current_policy.csv            FY2023 and FY2024, by state, with All states and BBCE states rows
#   removal_pooled_fy2023_2024_states_current_policy.csv    the pooled steps, the same rows
#   removal_pooled_fy2023_2024_breakout_current_policy.csv  the pooled breakout, the same rows
#   removal_pooled_fy2023_2024_tests_current_policy.csv     by income test, All states and BBCE states
to_current <- function(x) x %>% mutate(off = state_name %in% CUR_NO_BBCE, fed = state_name %in% CUR_FEDERAL_ASSET_TEST,
  bbce_state_i = bbce_state_i & !off, sim_keep = sim_keep | off, sim_inelig_i = sim_inelig_i & !off, ast_imp = if_else(off | fed, 0, ast_imp),
  leave_grp = if_else(off, NA_character_, leave_grp), cliff_grp = if_else(off, NA_character_, cliff_grp),
  policy_now = case_when(off ~ "No BBCE", fed ~ "BBCE, federal asset test", TRUE ~ coalesce(state_rule, "No BBCE")),
  limit_now = if_else(off | fed, NA_real_, as.numeric(state_limit)))
rows_current <- function(x, fn, cols) {
  one <- function(y, label, rule, bb, lim) cbind(data.frame(state = label, asset_rule = rule, bbce_by_qc = bb, benefits = 12 * sum(y$w * y$ben), state_limit = lim), fn(y)[cols])
  s <- do.call(rbind, lapply(sort(unique(x$state_name)), function(n) { y <- x[x$state_name == n, ]; one(y, n, y$policy_now[1], y$bbce_state_i[1], y$limit_now[1]) }))
  z <- rbind(one(x, "All states", "", NA, NA), one(x[x$bbce_state_i, ], "BBCE states", "", NA, NA), s)
  k <- names(z)[sapply(z, is.double)]; z[k] <- lapply(z[k], round, 6); z$benefits <- round(z$benefits); z
}
pool_c <- to_current(pool)
yr_c <- do.call(rbind, lapply(c(2023, 2024), function(y) cbind(fiscal_year = y, rows_current(to_current(out[[which(YEARS == y)]]$d), steps, POOL_COLS))))
pooled_c <- rows_current(pool_c, steps, POOL_COLS)
bo_c <- rows_current(pool_c, breakout, names(breakout(pool_c)))
tests_c <- rbind(cbind(group = "All states", as.data.frame(by_test(pool_c))), cbind(group = "BBCE states", as.data.frame(by_test(pool_c[pool_c$bbce_state_i, ]))))
k <- names(tests_c)[sapply(tests_c, is.double)]; tests_c[k] <- lapply(tests_c[k], round, 6)
# checks: 39 states; states without a change are as above; Idaho and Indiana are zero; the pooled rows equal the current-policy file written above
same <- setdiff(pooled_states$state, c(CUR_NO_BBCE, CUR_FEDERAL_ASSET_TEST)); m <- function(z, s, v) z[match(s, z$state), v]
VC <- c("leave_on_income", "leave_on_assets", "cliff", "income_leavers_households_pct", "asset_leavers_households_pct")
stopifnot(length(unique(pool_c$state_name[pool_c$bbce_state_i])) == 39,
          all(abs(as.matrix(m(pooled_c, same, VC)) - as.matrix(m(pooled, same, VC))) < 1e-5), all(as.matrix(m(pooled_c, CUR_NO_BBCE, VC)) == 0),
          all(abs(as.matrix(m(pooled_c, cur_out$state, VC)) - as.matrix(cur_out[VC])) < 1e-5),
          abs(bo_c$now + bo_c$leave_on_income + bo_c$leave_on_assets + bo_c$cliff - bo_c$rate_after) < 1e-5)
wc <- function(z, f) write.csv(z, file.path(args[4], f), row.names = FALSE, na = "")
wc(yr_c, "removal_by_year_states_current_policy.csv"); wc(pooled_c, "removal_pooled_fy2023_2024_states_current_policy.csv")
wc(bo_c, "removal_pooled_fy2023_2024_breakout_current_policy.csv"); wc(tests_c, "removal_pooled_fy2023_2024_tests_current_policy.csv")
cat("\n== current policy ==\n"); print(pooled_c[pooled_c$state %in% c("All states", "BBCE states", "Idaho", "Indiana", "Louisiana"), c("state", "cases", "now", VC)], row.names = FALSE)
print(tests_c, row.names = FALSE)
