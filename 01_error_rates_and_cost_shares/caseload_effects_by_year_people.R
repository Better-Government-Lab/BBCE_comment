# caseload_effects_by_year.R with shares of people added to steps(). Writes to the folder given as the fourth argument.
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
    mutate(p_imp_model = as.numeric(predict(fit_imp, newdata = qa, type = "response")),
           p_imp   = if_else(state_test, p_state_test, pmin(1, p_imp_model * coalesce(state_adj, 1))),
           ast_imp = if_else(bbce_state_i & !pure_pa_i & sim_keep, NF[["main"]] * coalesce(p_imp, 0), 0))

  by_state <- d %>% group_by(state = state_name) %>%
    group_modify(~ cbind(data.frame(asset_rule = coalesce(.x$state_rule[1], "No BBCE"), bbce_gross = .x$bbce_gross[1], bbce_by_qc = .x$bbce_state_i[1],
                                    benefits = 12 * sum(.x$w * .x$ben)),
                         steps(.x)[c("cases", "now", "leave_on_income", "leave_on_assets", "cliff", "eligible_after", "cliff_whole_allotment", "cliff_error_now",
                                     "benefits_no_longer_issued_pct", "cliff_cases")])) %>%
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
  list(rows = rows, states = by_state, tests = cbind(fiscal_year = qc_fy, by_test(bb)), nature = cbind(fiscal_year = qc_fy, cliff_nature(bb)))
}

out <- lapply(YEARS, run_year)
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
