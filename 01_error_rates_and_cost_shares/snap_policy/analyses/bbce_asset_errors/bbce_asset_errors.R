# Resource (asset) errors and BBCE: what the QC annual reports and the public QC files show about errors where an asset test
# applies, and what adopting BBCE did to them. Produces Appendix A, Step 4 (7.7 percent of error dollars and 1.05 points in the
# nine asset-testing states) and the reasons for the midpoint, and the Part 1 footnote on overpayment rates (at adoption and by
# asset test).
# Usage: cd 01_error_rates_and_cost_shares/snap_policy; Rscript analyses/bbce_asset_errors/bbce_asset_errors.R
# Reads: methods/qc_annual_reports/tables/ (from build_resource_error_shares.R); methods/reconstruction_fy2003_2024/tables/
#   bbce_limits_by_state_month.csv; in analyses/bbce_asset_errors/inputs/: removal_by_year*.csv (from caseload_effects_by_year.R),
#   public_file_error_rates_by_state_fy.csv and public_file_overpayments_by_factor.csv (from public_file_error_rates.R),
#   benefits_by_state_fy2024.csv, and files from earlier runs of bbce_rule_analysis.R (caseload_steps_*.csv,
#   removal_split_by_state.csv), used only for comparison.
# Writes: analyses/bbce_asset_errors/results/tab_*.csv; prints a summary.
# Note: needs dplyr, tidyr and here. The regressions use base R (lm with state and year dummies, standard errors clustered by
#   state).
suppressMessages({library(dplyr); library(tidyr)})
HERE_DIR <- "analyses/bbce_asset_errors"
stopifnot(normalizePath(here::here()) == normalizePath(getwd()))
RES <- file.path(HERE_DIR, "results"); dir.create(RES, showWarnings = FALSE)
wr <- function(x, f) utils::write.csv(x, file.path(RES, f), row.names = FALSE, na = "")

d <- utils::read.csv("methods/qc_annual_reports/tables/resource_error_shares_by_state_fy.csv", na.strings = c("NA", ""))
# The 50 states and the District of Columbia. Guam and the Virgin Islands
# have a BBCE status by year only, without months, and are reported apart.
TERR <- c("Guam", "Virgin Islands")
s51 <- d %>% filter(!state %in% TERR)

# ---- 1. descriptive: resource errors by asset test ---------------------------
era_of <- function(fy) ifelse(fy <= 2014, "FY2002-2014", ifelse(fy == 2019, "FY2019", "FY2022-2023"))
desc <- function(x) x %>% summarise(
  state_years = n(),
  pct_with_no_resource_error = round(100 * mean(resource_share_all == 0), 1),
  mean_share = round(mean(resource_share_all), 2), median_share = round(median(resource_share_all), 2),
  mean_pp = round(mean(resource_pp_all), 3), median_pp = round(median(resource_pp_all), 3),
  max_pp = round(max(resource_pp_all), 3), mean_payment_error_rate = round(mean(payment_error_rate), 2), .groups = "drop")
have <- s51 %>% filter(!is.na(resource_share_all), !is.na(bbce_asset_test)) %>% mutate(era = era_of(fiscal_year))
wr(have %>% group_by(era, share_basis, bbce_asset_test) %>% desc(), "tab_resource_errors_by_asset_test.csv")
wr(d %>% filter(state %in% TERR, !is.na(resource_share_all), !is.na(bbce_asset_test)) %>% mutate(era = era_of(fiscal_year)) %>%
     group_by(era, bbce_asset_test) %>% desc(), "tab_resource_errors_by_asset_test_territories.csv")

# states without BBCE in the years with dollar-weighted shares, and FY2019
recent <- have %>% filter(fiscal_year >= 2019, bbce_months == 0)
wr(recent %>% select(fiscal_year, state, payment_error_rate, resource_share_all, resource_pp_all, share_basis) %>%
     arrange(fiscal_year, desc(resource_pp_all)), "tab_non_bbce_states_recent_years.csv")
wr(bind_rows(recent %>% mutate(years = as.character(fiscal_year)),
             recent %>% filter(fiscal_year >= 2022) %>% mutate(years = "2022-2023"),
             recent %>% filter(fiscal_year >= 2022, state != "Alaska") %>% mutate(years = "2022-2023 without Alaska")) %>%
     group_by(years) %>%
     summarise(state_years = n(), mean_pp = round(mean(resource_pp_all), 2), median_pp = round(median(resource_pp_all), 2),
               min_pp = round(min(resource_pp_all), 2), max_pp = round(max(resource_pp_all), 2),
               mean_share = round(mean(resource_share_all), 2), median_share = round(median(resource_share_all), 2),
               median_payment_error_rate = round(median(payment_error_rate), 2), .groups = "drop"),
   "tab_non_bbce_states_recent_years_summary.csv")

# ---- 2. difference in differences, FY2002-2014 --------------------------------
# One measure throughout: resource variances as a percent of all variances.
p <- s51 %>% filter(fiscal_year <= 2014) %>%
  mutate(no_test = bbce_no_asset_test_months / 12,                  # share of the year under BBCE without an asset test
         raised = (bbce_months - bbce_no_asset_test_months) / 12,   # share of the year under BBCE with a higher limit
         other_pp = payment_error_rate - resource_pp_all)
stopifnot(nrow(p) == 51 * 13, !anyNA(p[, c("resource_share_all", "payment_error_rate", "no_test", "raised")]))

# OLS with state and year dummies; coefficient table with state-clustered SEs
fe_ols <- function(dat, y, x, fe = c("factor(state)", "factor(fiscal_year)")) {
  m <- lm(reformulate(c(x, fe), y), data = dat)
  X <- model.matrix(m); u <- resid(m); bread <- solve(crossprod(X))
  S <- rowsum(X * u, dat$state); G <- nrow(S); n <- nrow(X); k <- ncol(X)
  V <- bread %*% crossprod(S) %*% bread * (G / (G - 1)) * ((n - 1) / (n - k))
  data.frame(outcome = y, term = x, estimate = unname(coef(m)[x]), se = unname(sqrt(diag(V))[x]), n = n, states = G)
}
OUT <- c(resource_share_all = "resource share of variances (percent)",
         resource_pp_all = "resource contribution to the payment error rate (points)",
         resource_pp_over = "resource contribution to the overpayment rate (points)",
         other_pp = "payment error rate less the resource contribution (points)",
         payment_error_rate = "payment error rate (percent)")
twfe <- bind_rows(lapply(names(OUT), function(y) fe_ols(p, y, c("no_test", "raised")))) %>%
  mutate(outcome_label = OUT[outcome], term = c(no_test = "BBCE, no asset test", raised = "BBCE, raised asset limit")[term],
         estimate = round(estimate, 3), se = round(se, 3), t = round(estimate / se, 2)) %>%
  select(outcome, outcome_label, term, estimate, se, t, n, states)
wr(twfe, "tab_twfe.csv")

# adoption: the first fiscal year with BBCE in any month
adopt <- p %>% group_by(state) %>%
  summarise(first_fy = if (any(bbce_months > 0)) min(fiscal_year[bbce_months > 0]) else NA_integer_,
            always = all(bbce_months == 12), never = all(bbce_months == 0), .groups = "drop") %>%
  mutate(group = ifelse(never, "never adopted", ifelse(always, "BBCE in every year", "adopted FY2002-2014")))
wr(adopt %>% arrange(group, first_fy, state), "tab_adoption_by_state.csv")
wr(adopt %>% count(group, first_fy, name = "states"), "tab_adoption_cohorts.csv")

# (a) event study by two-way fixed effects: adopters and never-adopters,
# event time relative to the first BBCE year, binned at -5 and +4
es <- p %>% inner_join(adopt, by = "state") %>% filter(!always) %>% mutate(rel = fiscal_year - first_fy)
ev <- c(-5:-2, 0:4)
for (k in ev) es[[paste0("ev", ifelse(k < 0, "m", "p"), abs(k))]] <- as.numeric(!is.na(es$rel) & pmin(pmax(es$rel, -5), 4) == k)
evn <- paste0("ev", ifelse(ev < 0, "m", "p"), abs(ev))
es_twfe <- bind_rows(lapply(c("resource_share_all", "resource_pp_all"), function(y) cbind(fe_ols(es, y, evn), event_time = ev))) %>%
  transmute(outcome, event_time, estimate = round(estimate, 3), se = round(se, 3), n, states)
wr(es_twfe, "tab_event_study_twfe.csv")

# (b) the same comparison without using already-treated states as controls.
# For each adoption cohort g and event time e: the change from the year
# before adoption (g-1) to year g+e among the cohort, less the same change
# among the states that never adopted. Cohorts are averaged with weights
# equal to their number of states. Standard errors: 999 bootstrap draws of
# states. This is the Callaway-Sant'Anna estimator with never-treated
# controls and no covariates.
never <- adopt$state[adopt$never]; coh <- adopt %>% filter(group == "adopted FY2002-2014")
wide <- function(dat, y) { w <- dat %>% select(state, fiscal_year, all_of(y)) %>% pivot_wider(names_from = fiscal_year, values_from = all_of(y))
  m <- as.matrix(w[, -1]); rownames(m) <- w$state; m }
E <- -4:4
att <- function(M, ids, g_of, never_ids) {
  yrs <- as.integer(colnames(M)); num <- den <- setNames(numeric(length(E)), E)
  for (g in sort(unique(g_of))) {
    tr <- ids[g_of == g]; if (!(g - 1) %in% yrs || !length(tr)) next
    for (e in E) { t <- g + e; if (!t %in% yrs) next
      dd <- mean(M[tr, as.character(t)] - M[tr, as.character(g - 1)]) - mean(M[never_ids, as.character(t)] - M[never_ids, as.character(g - 1)])
      num[as.character(e)] <- num[as.character(e)] + dd * length(tr); den[as.character(e)] <- den[as.character(e)] + length(tr) }
  }
  out <- num / den; c(out, post_1_to_3 = mean(out[c("1", "2", "3")]), pre_m4_to_m2 = mean(out[c("-4", "-3", "-2")]))
}
set.seed(20261114)
# The two resource outcomes come first, so their bootstrap draws do not depend
# on the two outcomes added after them, which section 4 uses.
cs <- bind_rows(lapply(c("resource_share_all", "resource_pp_all", "payment_error_rate", "other_pp"), function(y) {
  M <- wide(p, y); est <- att(M, coh$state, coh$first_fy, never)
  B <- replicate(999, { tr_i <- sample(nrow(coh), replace = TRUE); nv <- sample(never, replace = TRUE)
    # a state drawn twice is two rows: index rows by position, not by name
    Mb <- rbind(M[coh$state[tr_i], , drop = FALSE], M[nv, , drop = FALSE]); rownames(Mb) <- seq_len(nrow(Mb))
    att(Mb, as.character(seq_along(tr_i)), coh$first_fy[tr_i], as.character(length(tr_i) + seq_along(nv))) })
  data.frame(outcome = y, event_time = names(est), estimate = round(est, 3), se = round(apply(B, 1, sd), 3),
             ci_low = round(apply(B, 1, quantile, 0.025), 3), ci_high = round(apply(B, 1, quantile, 0.975), 3))
}))
ncoh <- sapply(E, function(e) sum(sapply(seq_len(nrow(coh)), function(i) (coh$first_fy[i] - 1) >= 2002 && (coh$first_fy[i] + e) %in% 2002:2014)))
cs$states_in_estimate <- c(ncoh, NA, NA)[match(cs$event_time, c(E, "post_1_to_3", "pre_m4_to_m2"))]
wr(cs, "tab_event_study_never_treated_controls.csv")

# levels behind the estimates: adopters before and after, never-adopters in the same years
lv <- es %>% mutate(window = case_when(!never & rel %in% -3:-1 ~ "adopters, 3 years before", !never & rel %in% 1:3 ~ "adopters, years 1-3 after",
                                      never & fiscal_year %in% 2006:2008 ~ "never adopted, FY2006-2008",
                                      never & fiscal_year %in% 2010:2013 ~ "never adopted, FY2010-2013")) %>% filter(!is.na(window))
wr(lv %>% group_by(window) %>% desc() %>% select(-max_pp), "tab_levels_before_after.csv")

# yearly means for a figure: never-adopters against the FY2009 and FY2010 cohorts
wr(p %>% inner_join(adopt, by = "state") %>%
     mutate(series = case_when(never ~ "never adopted (10 states)", first_fy %in% 2009:2010 & !always ~ "adopted in FY2009 or FY2010 (22 states)")) %>%
     filter(!is.na(series)) %>% group_by(series, fiscal_year) %>%
     summarise(states = n(), mean_share = round(mean(resource_share_all), 3), mean_pp = round(mean(resource_pp_all), 4),
               pct_with_no_resource_error = round(100 * mean(resource_share_all == 0), 1), .groups = "drop"), "tab_yearly_means_by_group.csv")

# ---- 3. states that put an asset test back --------------------------------------
# BBCE dropped, or a limit added to BBCE that had none (monthly BBCE table).
bb <- utils::read.csv("methods/reconstruction_fy2003_2024/tables/bbce_limits_by_state_month.csv") %>%
  mutate(rule = ifelse(bbce == 0, "federal", ifelse(bbce_asset == 1, "none", paste0("raised to $", format(1000 * bbce_a_amt, big.mark = ",", trim = TRUE))))) %>%
  arrange(state_name, yearmonth) %>% group_by(state_name) %>% mutate(prev = lag(rule)) %>% ungroup()
back <- bb %>% filter(!is.na(prev), prev != rule, prev == "none" | (grepl("^raised", prev) & rule == "federal")) %>%
  transmute(state = state_name, month_of_change = yearmonth, from = prev, to = rule)
wr(back, "tab_asset_test_reinstated_changes.csv")
wr(d %>% filter(state %in% back$state, !is.na(resource_share_all), fiscal_year >= 2007) %>%
     select(state, fiscal_year, payment_error_rate, resource_share_all, resource_pp_all, share_basis, bbce_months, bbce_asset_test, bbce_asset_limit) %>%
     arrange(state, fiscal_year), "tab_asset_test_reinstated_state_years.csv")

cat("two-way fixed effects\n"); print(twfe[, c("outcome", "term", "estimate", "se", "t")], row.names = FALSE)
cat("\nnever-treated controls\n"); print(cs, row.names = FALSE)
cat("\nasset test put back\n"); print(as.data.frame(back), row.names = FALSE)

# ---- 4. what removing BBCE would do to error rates ------------------------------
# The header lists where each file in inputs/ comes from.
INP <- file.path(HERE_DIR, "inputs")
ben <- utils::read.csv(file.path(INP, "benefits_by_state_fy2024.csv"))
stopifnot(nrow(ben) == 53, setequal(ben$state, unique(d$state)))

# (a) Resource errors where the federal asset test applies all year, in the
# years whose shares are in dollars (FY2022, FY2023) and in FY2019. States are
# weighted by FY2024 benefits. The pooled share weights each state-year by its
# error dollars (benefits x error rate). Ranges: 2,000 draws of states.
tst <- s51 %>% filter(fiscal_year %in% c(2019, 2022, 2023), bbce_months == 0, !is.na(resource_share_all)) %>%
  inner_join(ben %>% select(state, benefits), by = "state") %>% mutate(other_pp = payment_error_rate - resource_pp_all)
lev <- function(x) c(mean_pp = mean(x$resource_pp_all), median_pp = median(x$resource_pp_all),
                     weighted_pp = weighted.mean(x$resource_pp_all, x$benefits),
                     mean_share = mean(x$resource_share_all), median_share = median(x$resource_share_all),
                     pooled_share = 100 * sum(x$benefits * x$resource_pp_all) / sum(x$benefits * x$payment_error_rate),
                     weighted_error_rate = weighted.mean(x$payment_error_rate, x$benefits))
sets <- list("FY2022-2023" = tst %>% filter(fiscal_year >= 2022),
             "FY2022-2023 without Alaska" = tst %>% filter(fiscal_year >= 2022, state != "Alaska"),
             "FY2022" = tst %>% filter(fiscal_year == 2022), "FY2023" = tst %>% filter(fiscal_year == 2023),
             "FY2019 (weighting undetermined)" = tst %>% filter(fiscal_year == 2019))
set.seed(20261122)
testing <- bind_rows(lapply(names(sets), function(k) {
  x <- sets[[k]]; idx <- split(seq_len(nrow(x)), x$state)
  B <- replicate(2000, lev(x[unlist(idx[sample(names(idx), replace = TRUE)]), ]))
  q <- function(v, pr) unname(round(quantile(B[v, ], pr), 2))
  data.frame(set = k, state_years = nrow(x), states = length(idx), t(round(lev(x), 2)),
             weighted_pp_low = q("weighted_pp", .025), weighted_pp_high = q("weighted_pp", .975),
             pooled_share_low = q("pooled_share", .025), pooled_share_high = q("pooled_share", .975)) }))
wr(testing, "tab_removal_asset_testing_states.csv")

# (b) Do resource errors rise with the rest of a state's error rate, or are
# they a flat amount? Slope of resource points on the other points, with year
# effects and standard errors clustered by state. If resource errors are a
# constant share of errors the slope equals the ratio of the two means; if
# they are a flat amount it is zero. The elasticity uses state-years with a
# resource error (1 = proportional, 0 = flat).
scale_row <- function(x, lab) {
  yfe <- if (length(unique(x$fiscal_year)) > 1) "factor(fiscal_year)" else character(0)
  a <- fe_ols(x, "resource_pp_all", "other_pp", yfe)
  pos <- x %>% filter(resource_pp_all > 0) %>% mutate(lr = log(resource_pp_all), lo = log(other_pp))
  b <- fe_ols(pos, "lr", "lo", yfe)
  data.frame(sample = lab, state_years = a$n, states = a$states, slope = round(a$estimate, 4), slope_se = round(a$se, 4),
             slope_if_proportional = round(mean(x$resource_pp_all) / mean(x$other_pp), 4),
             elasticity = round(b$estimate, 2), elasticity_se = round(b$se, 2), state_years_with_resource_error = b$n)
}
scaling <- bind_rows(scale_row(p %>% filter(bbce_asset_test == "federal"), "FY2002-2014, share of variances"),
                     scale_row(tst, "FY2019, FY2022, FY2023"),
                     scale_row(tst %>% filter(state != "Alaska"), "FY2019, FY2022, FY2023 without Alaska"))
wr(scaling, "tab_removal_scaling_test.csv")

# (c) Asset-test errors for each state on its official FY2024 rate.
#   resource errors now: the mean resource share of the state in FY2022-2023 x its FY2024 rate
#   constant share:      the resource share of error dollars in the asset-testing states, s,
#                        applied to the other errors of the state: other x s / (1 - s), less
#                        the resource errors it already has. Low and high: the range of s.
#   flat amount:         the benefit-weighted level in the asset-testing states, less the same
#   asset_errors:        the midpoint of the two, which the estimate in (f) uses
#   Mississippi:         s from the one state that returned to the federal limit
t1 <- testing[testing$set == "FY2022-2023", ]
S <- t1$pooled_share / 100; S_LO <- t1$pooled_share_low / 100; S_HI <- t1$pooled_share_high / 100; FLAT <- t1$weighted_pp
ms <- tst %>% filter(state == "Mississippi", fiscal_year >= 2022)
S_MS <- sum(ms$resource_pp_all) / sum(ms$payment_error_rate)
add <- function(per, now, s) pmax(0, (per - now) * s / (1 - s) - now)
proj <- d %>% filter(fiscal_year == 2024) %>% select(state, error_rate_fy2024 = payment_error_rate, overpayment_rate_fy2024 = overpayment_rate) %>%
  inner_join(d %>% filter(fiscal_year == 2025) %>% select(state, error_rate_fy2025 = payment_error_rate), by = "state") %>%
  inner_join(d %>% filter(fiscal_year %in% 2022:2023) %>% group_by(state) %>%
               summarise(resource_share_now = mean(resource_share_all), .groups = "drop"), by = "state") %>%
  inner_join(ben %>% select(state, asset_rule, benefits), by = "state") %>%
  mutate(bbce = asset_rule != "No BBCE", resource_now = resource_share_now * error_rate_fy2024 / 100,
         asset_errors_constant_share = ifelse(bbce, add(error_rate_fy2024, resource_now, S), 0),
         asset_errors_flat = ifelse(bbce, pmax(0, FLAT - resource_now), 0),
         asset_errors = (asset_errors_constant_share + asset_errors_flat) / 2,
         asset_errors_low = ifelse(bbce, add(error_rate_fy2024, resource_now, S_LO), 0),
         asset_errors_high = ifelse(bbce, add(error_rate_fy2024, resource_now, S_HI), 0),
         asset_errors_mississippi = ifelse(bbce, add(error_rate_fy2024, resource_now, S_MS), 0))
stopifnot(nrow(proj) == 53, !anyNA(proj))
share_of <- function(r) c(0, 5, 10, 15)[findInterval(r, c(6, 8, 10)) + 1]   # state share of benefit costs, 7 U.S.C. 2013(a)(2)

# (e) The same question in dollars, from a second source. The public QC case
# files leave out households found ineligible, whose whole allotment is an
# overpayment. So the official overpayment rate splits into two parts
# (inputs/public_file_error_rates.R):
#   eligible_over   overpayments to eligible households: the overpayment rate on the public file
#   ineligible_over benefits issued to households found ineligible, as a percent of all
#                   benefits: (official - public) / (100 - public) x 100
# under_gap is the official underpayment rate less the one on the public
# file. Ineligible households have no underpayments, so it should be near
# zero; it measures how far the federal adjustment and the tolerance rules
# separate the two sources.
pf <- utils::read.csv(file.path(INP, "public_file_error_rates_by_state_fy.csv"))
dol <- s51 %>% inner_join(pf %>% select(fiscal_year, state, benefits_millions, eligible_over = public_over, public_under), by = c("fiscal_year", "state")) %>%
  filter(!is.na(overpayment_rate), !is.na(bbce_asset_test)) %>%
  mutate(ineligible_over = 100 * (overpayment_rate - eligible_over) / (100 - eligible_over), under_gap = underpayment_rate - public_under)
era2 <- function(fy) ifelse(fy <= 2008, "FY2003-2008", ifelse(fy <= 2014, "FY2009-2014", ifelse(fy <= 2019, "FY2017-2019", "FY2022-2024")))
# benefit-weighted, except the median; the names on the left are new so that no
# line reads a column an earlier line has already replaced. Here the eligible
# part is the official rate less the ineligible part, so the two add up.
dsum <- function(x) x %>% summarise(state_years = n(), official_over = weighted.mean(overpayment_rate, benefits_millions),
  ineligible = weighted.mean(ineligible_over, benefits_millions), eligible = weighted.mean(overpayment_rate - ineligible_over, benefits_millions),
  ineligible_share_of_overpayments = 100 * sum(benefits_millions * ineligible_over) / sum(benefits_millions * overpayment_rate),
  median_ineligible = median(ineligible_over), under_gap_weighted = weighted.mean(under_gap, benefits_millions), .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 2)))
# FY2015 has rates for 11 states and FY2016 for none: both are left out of the era table
de <- dol %>% filter(fiscal_year != 2015, bbce_asset_test != "mixed") %>% mutate(era = era2(fiscal_year))
wr(bind_rows(de %>% group_by(era, bbce_asset_test) %>% dsum(),
             de %>% filter(era == "FY2022-2024", state != "Alaska", bbce_asset_test == "federal") %>%
               group_by(era = "FY2022-2024 without Alaska", bbce_asset_test) %>% dsum()) %>% arrange(era, bbce_asset_test),
   "tab_removal_ineligible_by_asset_test.csv")
wr(dol %>% filter(fiscal_year != 2015) %>% group_by(fiscal_year) %>% dsum(), "tab_removal_ineligible_by_year.csv")

# Whole-allotment overpayments by cause, FY2022 and FY2023, the years in which the annual
# reports' program-factor shares are shares of dollars. For each state-year and factor:
#   all   the official overpayment rate x the annual report's share for the factor (all error cases)
#   part  the public file's overpayment dollars under the factor, put on the base of all benefits
#   whole all - part
# Deductions are a check: a deduction error does not cost a household its whole allotment,
# so `whole` for deductions should be near zero. Alaska is left out of the group figures.
FAC <- c("nonfinancial", "resources", "income", "deductions", "other")
shr <- utils::read.csv("methods/qc_annual_reports/tables/program_factor_shares_by_state_fy.csv") %>%
  filter(error_type == "over", fiscal_year %in% 2022:2023) %>% select(fiscal_year, state, all_of(FAC))
pff <- utils::read.csv(file.path(INP, "public_file_overpayments_by_factor.csv"))
names(pff)[match(FAC, names(pff))] <- paste0("pub_", FAC)
cause <- dol %>% filter(fiscal_year %in% 2022:2023) %>% inner_join(shr, by = c("fiscal_year", "state")) %>%
  inner_join(pff %>% select(fiscal_year, state, starts_with("pub_")), by = c("fiscal_year", "state"))
stopifnot(nrow(cause) == 102, !anyNA(cause[, FAC]))
for (f in FAC) {
  cause[[paste0("all_", f)]] <- cause$overpayment_rate * cause[[f]] / 100
  cause[[paste0("part_", f)]] <- cause[[paste0("pub_", f)]] * (100 - cause$ineligible_over) / 100
  cause[[paste0("whole_", f)]] <- cause[[paste0("all_", f)]] - cause[[paste0("part_", f)]]
}
wr(cause %>% transmute(fiscal_year, state, bbce_asset_test, overpayment_rate, whole_allotment = round(ineligible_over, 2),
                       across(starts_with("whole_"), ~ round(.x, 2)), across(starts_with("part_"), ~ round(.x, 2))) %>% arrange(state, fiscal_year),
   "tab_removal_whole_allotment_by_cause_by_state.csv")
cg <- cause %>% filter(state != "Alaska", bbce_asset_test %in% c("federal", "none"))
wr(bind_rows(lapply(FAC, function(f) cg %>% group_by(bbce_asset_test) %>%
     summarise(cause = f, state_years = n(), whole = weighted.mean(.data[[paste0("whole_", f)]], benefits_millions),
               part = weighted.mean(.data[[paste0("part_", f)]], benefits_millions), .groups = "drop"))) %>%
     group_by(bbce_asset_test) %>% mutate(whole_share = round(100 * whole / sum(whole)), whole = round(whole, 2), part = round(part, 2)) %>% ungroup() %>%
     arrange(bbce_asset_test, match(cause, FAC)), "tab_removal_whole_allotment_by_cause.csv")
# asset-testing states less BBCE states with no asset test; standard errors from 2,000 draws of states
cg <- cg %>% mutate(fed = bbce_asset_test == "federal", rule_income_resources = whole_resources + whole_income + part_income,
                    rule_all_financial = whole_resources + whole_income + part_income + part_deductions)
CV <- c(whole_resources = "Whole allotment, resources", whole_income = "Whole allotment, income", part_income = "Part of the allotment, income",
        part_deductions = "Part of the allotment, deductions", whole_deductions = "Check: whole allotment, deductions",
        whole_nonfinancial = "Whole allotment, non-financial rules", whole_other = "Whole allotment, procedure and other",
        rule_income_resources = "Resources and income together", rule_all_financial = "Resources, income and deductions together",
        overpayment_rate = "Official overpayment rate")
cdif <- function(z) sapply(names(CV), function(v) weighted.mean(z[[v]][z$fed], z$benefits_millions[z$fed]) - weighted.mean(z[[v]][!z$fed], z$benefits_millions[!z$fed]))
set.seed(20261124)
ix <- split(seq_len(nrow(cg)), cg$state); fs <- names(ix)[sapply(ix, function(i) cg$fed[i[1]])]; ns <- setdiff(names(ix), fs)
CB <- replicate(2000, cdif(cg[unlist(c(ix[sample(fs, replace = TRUE)], ix[sample(ns, replace = TRUE)])), ]))
wr(data.frame(measure = names(CV), label = unname(CV), difference = round(cdif(cg), 2), se = round(apply(CB, 1, sd), 2),
              low = round(apply(CB, 1, quantile, .025), 2), high = round(apply(CB, 1, quantile, .975), 2)), "tab_removal_whole_allotment_by_cause_difference.csv")

# The asset test apart from the income limit. Some BBCE states dropped the
# asset test and kept the gross income limit at 130 percent of poverty, so
# they differ from the asset-testing states in the asset test alone; others
# raised the income limit as well. The limit is bbce_inclmt in the monthly
# BBCE table; a state-year is used when one limit held all year. Alaska in
# FY2022-2024 is left out: nearly all of its overpayments went to households
# found ineligible, on error rates of 25 to 60 percent.
gl <- bb %>% filter(bbce == 1) %>% mutate(fiscal_year = yearmonth %/% 100 + (yearmonth %% 100 >= 10)) %>%
  group_by(state = state_name, fiscal_year) %>% summarise(lim_lo = min(bbce_inclmt), lim_hi = max(bbce_inclmt), .groups = "drop")
GL <- c("Federal asset test, income limit 130 percent", "BBCE, no asset test, income limit 130 percent", "BBCE, no asset test, income limit 160 to 200 percent")
dg <- dol %>% filter(fiscal_year != 2015, !(state == "Alaska" & fiscal_year >= 2022)) %>% left_join(gl, by = c("state", "fiscal_year")) %>%
  mutate(one_limit = !is.na(lim_lo) & lim_lo == lim_hi,
         group = case_when(bbce_asset_test == "federal" ~ GL[1], bbce_asset_test == "none" & one_limit & lim_hi == 130 ~ GL[2],
                           bbce_asset_test == "none" & one_limit & lim_hi > 130 ~ GL[3]),
         ineligible_share = 100 * ineligible_over / overpayment_rate, kept_130 = as.numeric(group == GL[2]), raised_limit = as.numeric(group == GL[3]),
         era = era2(fiscal_year)) %>% filter(!is.na(group))
wr(dg %>% group_by(era, group) %>%
     summarise(state_years = n(), states = n_distinct(state), official_over = round(weighted.mean(overpayment_rate, benefits_millions), 2),
               ineligible = round(weighted.mean(ineligible_over, benefits_millions), 2),
               ineligible_share_of_overpayments = round(100 * sum(benefits_millions * ineligible_over) / sum(benefits_millions * overpayment_rate), 1), .groups = "drop") %>%
     mutate(group = factor(group, GL)) %>% arrange(era, group), "tab_removal_income_limit_groups.csv")
# difference from the asset-testing states over all years, with year effects, clustered by state
GLO <- c(ineligible_share = "households found ineligible, percent of overpayment dollars", ineligible_over = "benefits issued to households found ineligible (points)",
         eligible_over = "overpayments to eligible households (points)", overpayment_rate = "official overpayment rate (percent)")
wr(bind_rows(lapply(names(GLO), function(y) fe_ols(dg, y, c("kept_130", "raised_limit"), "factor(fiscal_year)"))) %>%
     mutate(outcome_label = GLO[outcome], term = c(kept_130 = GL[2], raised_limit = GL[3])[term], estimate = round(estimate, 2), se = round(se, 2)) %>%
     select(outcome, outcome_label, term, estimate, se, n, states), "tab_removal_income_limit_groups_pooled.csv")

# What adoption did to each part, FY2003-2014: the estimators of section 2 on
# the dollar measures. Twelve years, since the public files begin in FY2003;
# the one cohort that adopted in FY2003 has no earlier year and drops out.
p2 <- p %>% inner_join(dol %>% select(fiscal_year, state, eligible_over, ineligible_over, under_gap), by = c("fiscal_year", "state"))
stopifnot(nrow(p2) == 51 * 12, !anyNA(p2[, c("eligible_over", "ineligible_over", "under_gap")]))
DOL <- c(ineligible_over = "benefits issued to households found ineligible (points)",
         eligible_over = "overpayments to eligible households (points)",
         overpayment_rate = "official overpayment rate (percent)",
         under_gap = "check: official less public-file underpayment rate (points)")
wr(bind_rows(lapply(names(DOL), function(y) fe_ols(p2, y, c("no_test", "raised")))) %>%
     mutate(outcome_label = DOL[outcome], term = c(no_test = "BBCE, no asset test", raised = "BBCE, raised asset limit")[term],
            estimate = round(estimate, 3), se = round(se, 3)) %>% select(outcome, outcome_label, term, estimate, se, n, states),
   "tab_removal_adoption_dollars_twfe.csv")
set.seed(20261123)
cs2 <- bind_rows(lapply(names(DOL), function(y) {
  M <- wide(p2, y); est <- att(M, coh$state, coh$first_fy, never)
  B <- replicate(999, { tr_i <- sample(nrow(coh), replace = TRUE); nv <- sample(never, replace = TRUE)
    Mb <- rbind(M[coh$state[tr_i], , drop = FALSE], M[nv, , drop = FALSE]); rownames(Mb) <- seq_len(nrow(Mb))
    att(Mb, as.character(seq_along(tr_i)), coh$first_fy[tr_i], as.character(length(tr_i) + seq_along(nv))) })
  data.frame(outcome = y, outcome_label = DOL[[y]], event_time = names(est), estimate = round(est, 3), se = round(apply(B, 1, sd), 3),
             ci_low = round(apply(B, 1, quantile, 0.025), 3), ci_high = round(apply(B, 1, quantile, 0.975), 3))
}))
wr(cs2, "tab_removal_adoption_dollars.csv")
lv2 <- es %>% inner_join(dol %>% select(fiscal_year, state, eligible_over, ineligible_over), by = c("fiscal_year", "state")) %>%
  mutate(window = case_when(!never & rel %in% -3:-1 ~ "adopters, 3 years before", !never & rel %in% 1:3 ~ "adopters, years 1-3 after",
                            never & fiscal_year %in% 2006:2008 ~ "never adopted, FY2006-2008",
                            never & fiscal_year %in% 2010:2013 ~ "never adopted, FY2010-2013")) %>% filter(!is.na(window))
wr(lv2 %>% group_by(window) %>% summarise(state_years = n(), overpayment_rate = round(mean(overpayment_rate), 2),
                                          ineligible_over = round(mean(ineligible_over), 2), eligible_over = round(mean(eligible_over), 2), .groups = "drop"),
   "tab_removal_adoption_dollars_levels.csv")

# (f) The estimate, measured on the snap_qc modelling frame ("the file").
# caseload_effects_by_year.R (in 01_error_rates_and_cost_shares/) applies the rule to the QC cases in the frame (reg_model_data.rds), which
# holds the amounts the agency budgeted beside the amounts QC verified. For the BBCE states of a
# year together, and for each state, it gives in points of the benefits of the frame's cases:
#   now             the error rate now
#   eligible_after  the errors of households that stay eligible, over the benefits still issued
#   B               the allotments of one group, over the benefits still issued: households the agency
#                   has under the federal income limits that QC finds over them. Under BBCE their error
#                   is part of an allotment. Without BBCE they fail the income tests, and since the
#                   agency has them under the limits nothing in the rule takes them off the caseload:
#                   the whole allotment is in error. The estimate keeps all of them.
#   change from the caseload = (eligible_after + phi x B) / (1 - (1 - phi) x B / 100) - now
# with phi, the share of the group that stays, equal to 1. The same formula at lower phi gives the
# alternative that is reported and not used (below).
#
# Every level and change of the estimate is measured on the frame's cases. The error rate now is the
# frame's, not the official rate, and states are weighted by the benefits of their cases in the frame.
# The frame leaves out about 8 percent of the households on the public QC file: cases whose agency
# amounts could not be rebuilt, and every case from Alaska, Hawaii, Guam and the Virgin Islands.
# One piece cannot be measured on the frame. Under an asset test, resource errors are errors of a
# whole allotment, which the public file leaves out. Asset-test errors are measured on official
# rates, section (c), and are taken for the frame's states with the frame's weights.
YR <- utils::read.csv(file.path(INP, "removal_by_year.csv")) %>% rename(newly_ineligible_benefits = cliff_whole_allotment)
YS <- utils::read.csv(file.path(INP, "removal_by_year_states.csv")) %>% rename(newly_ineligible_benefits = cliff_whole_allotment)
stopifnot(is.logical(YS$bbce_by_qc), nrow(YS) == 4 * 49)
caseload_at <- function(x, phi) (x$eligible_after + phi * x$newly_ineligible_benefits) / (1 - (1 - phi) * x$newly_ineligible_benefits / 100) - x$now
ALLB <- YR %>% filter(fiscal_year == 2024, group == "BBCE states")
sp <- YS %>% filter(fiscal_year == 2024)
stopifnot(nrow(ALLB) == 1, abs(caseload_at(ALLB, 1) - ALLB$change) < 0.001,
          max(abs(caseload_at(sp, 1) - (sp$leave_on_income + sp$leave_on_assets + sp$cliff))) < 0.001)
# the frame's states: the official figures of section (c) beside the frame's
fr24 <- proj %>% inner_join(sp %>% select(state, file_cases = cases, file_benefits = benefits, bbce_by_qc, now, eligible_after, newly_ineligible_benefits), by = "state")
stopifnot(nrow(fr24) == 49, fr24$bbce == fr24$bbce_by_qc)
bbf <- fr24 %>% filter(bbce)
wb <- function(v) weighted.mean(bbf[[v]], bbf$file_benefits)
ASSET <- wb("asset_errors"); OVER24 <- wb("overpayment_rate_fy2024"); OFFICIAL24 <- wb("error_rate_fy2024"); FILE24 <- ALLB$now; B <- ALLB$newly_ineligible_benefits
LEAVE_INC <- ALLB$leave_on_income; LEAVE_AST <- ALLB$leave_on_assets
est_row <- function(lab, phi, asset = ASSET, leave_ast = LEAVE_AST) { ch <- caseload_at(ALLB, phi) - LEAVE_AST + leave_ast + asset
  data.frame(case = lab, share_staying = round(phi, 2), asset_test_errors = round(asset, 2), leave_on_income = round(LEAVE_INC, 2), leave_on_assets = round(leave_ast, 2),
             over_income_group = round(caseload_at(ALLB, phi) - LEAVE_INC - LEAVE_AST, 2), change = round(ch, 2),
             file_error_rate_now = round(FILE24, 2), file_error_rate_after = round(FILE24 + ch, 2), change_pct_of_file_rate = round(100 * ch / FILE24, 1),
             official_error_rate = round(OFFICIAL24, 2), official_overpayment_rate = round(OVER24, 2), change_pct_of_overpayment_rate = round(100 * ch / OVER24, 1),
             whole_allotment_pct = round(100 * (asset + phi * B) / OVER24, 1), part_allotment_pct = round(100 * (ALLB$eligible_after - ALLB$now) / OVER24, 1)) }
estimate <- bind_rows(est_row("Estimate", 1),
                      est_row("Asset-test errors at the low end of the share of error dollars", 1, wb("asset_errors_low")),
                      est_row("Asset-test errors at the high end of the share of error dollars", 1, wb("asset_errors_high")),
                      est_row("Asset-test errors as a constant share", 1, wb("asset_errors_constant_share")),
                      est_row("Asset-test errors as a flat amount", 1, wb("asset_errors_flat")),
                      est_row("Asset-test errors at the share Mississippi has shown", 1, wb("asset_errors_mississippi")),
                      est_row("Households that leave on assets have average errors", 1, leave_ast = 0),
                      est_row("Nine-tenths of the over-income group stays", 0.9),
                      est_row("None of the over-income group stays", 0))
wr(estimate, "tab_removal_estimate.csv")

# What the frame leaves out, against all cases on the public file (inputs/public_file_error_rates_by_state_fy.csv).
# The error rate of the cases left out follows from the two rates and the two totals of benefits.
cov_row <- function(lab, yr, pub, fil) { pb <- sum(pub$benefits_millions); pe <- sum(pub$benefits_millions * pub$public_error_rate) / pb
  fb <- sum(fil$benefits) / 1e6; fe <- sum(fil$benefits * fil$now) / sum(fil$benefits)
  data.frame(fiscal_year = yr, group = lab, public_file_states = nrow(pub), file_states = nrow(fil), public_file_cases = sum(pub$cases), file_cases = sum(fil$cases),
             cases_left_out_pct = round(100 * (1 - sum(fil$cases) / sum(pub$cases)), 1), benefits_left_out_pct = round(100 * (1 - fb / pb), 1),
             public_file_error_rate = round(pe, 2), file_error_rate = round(fe, 2), left_out_error_rate = round((pe * pb - fe * fb) / (pb - fb), 2)) }
bb_names <- ben$state[ben$asset_rule != "No BBCE"]
coverage <- bind_rows(c(lapply(c(2019, 2022, 2023, 2024), function(y) cov_row("All states", y, pf %>% filter(fiscal_year == y), YS %>% filter(fiscal_year == y))),
                        list(cov_row("BBCE states", 2024, pf %>% filter(fiscal_year == 2024, state %in% bb_names), sp %>% filter(bbce_by_qc)))))
wr(coverage, "tab_removal_file_coverage.csv")

# Not used: the same calculation on every FY2024 case of the public file (an earlier run of bbce_rule_analysis.R,
# inputs/caseload_steps_*.csv and removal_split_by_state.csv). For the cases outside the frame it takes
# QC's amounts as the agency's, so those QC finds over the limits all leave and none stays.
old_sp <- utils::read.csv(file.path(INP, "removal_split_by_state.csv")); old_sp <- old_sp[old_sp$state == "All BBCE States", ]
old_sim <- utils::read.csv(file.path(INP, "caseload_steps_by_state_income_eligible_factor.csv"), check.names = FALSE); old_sim <- old_sim[old_sim$State == "All BBCE States", ]
bb44 <- proj %>% filter(bbce); old_asset <- weighted.mean(bb44$asset_errors, bb44$benefits)
public_file_run <- data.frame(case = "Every FY2024 case of the public file", states = nrow(bb44), asset_test_errors = round(old_asset, 2),
  leave_on_income = old_sim[["Higher-Income Households Dropped"]], leave_on_assets = old_sim[["Higher-Asset Households Dropped"]],
  over_income_group = round(caseload_at(old_sp, 1) - old_sim[["Higher-Income Households Dropped"]] - old_sim[["Higher-Asset Households Dropped"]], 2),
  change = round(caseload_at(old_sp, 1) + old_asset, 2), error_rate_now = round(old_sp$now, 2), error_rate_after = round(old_sp$now + caseload_at(old_sp, 1) + old_asset, 2),
  official_error_rate = round(weighted.mean(bb44$error_rate_fy2024, bb44$benefits), 2))
wr(public_file_run, "tab_removal_estimate_public_file.csv")

# Not used: readings of a smaller group where the 130 percent limit already applies. They
# compare whole-allotment overpayments (section (e)) between groups of states and credit the
# difference to the income limit. That measure covers every cause of a whole-allotment
# overpayment, of which income over the limit is one, and nothing in the rule would take
# the group off the caseload. The readings are kept for reference.
r24 <- dol %>% filter(fiscal_year >= 2022, state != "Alaska")
wi <- function(x) weighted.mean(x$ineligible_over, x$benefits_millions)
gap24 <- wi(r24 %>% filter(bbce_asset_test == "federal")) - wi(r24 %>% filter(bbce_asset_test == "none"))
nt <- s51 %>% filter(fiscal_year %in% 2022:2023, bbce_asset_test == "none") %>% inner_join(ben %>% select(state, benefits), by = "state")
inc1 <- gap24 - (testing$weighted_pp[testing$set == "FY2022-2023 without Alaska"] - weighted.mean(nt$resource_pp_all, nt$benefits))
glp <- utils::read.csv(file.path(RES, "tab_removal_income_limit_groups_pooled.csv")) %>% filter(outcome == "ineligible_share")
inc2 <- (glp$estimate[grepl("130 percent", glp$term)] - glp$estimate[grepl("160 to 200", glp$term)]) / 100 * OVER24
staying <- data.frame(
  reading = c("FY2022-2024: asset-testing states against BBCE states with no asset test, less resource errors",
              "All years: BBCE states that raised the income limit against those that kept 130 percent", "Midpoint of the two"),
  whole_allotment_gap_points = round(c(inc1, inc2, (inc1 + inc2) / 2), 2), share_staying = round(c(inc1, inc2, (inc1 + inc2) / 2) / B, 2),
  change_in_error_rate = round(caseload_at(ALLB, c(inc1, inc2, (inc1 + inc2) / 2) / B) + ASSET, 2))
wr(staying, "tab_removal_share_staying.csv")

# By state, and by group of states: the frame's 49 states, weighted by the benefits of their cases in the frame
fr24 <- fr24 %>% mutate(caseload = ifelse(bbce, caseload_at(fr24, 1), 0), change = caseload + asset_errors,
                        change_low = caseload + asset_errors_low, change_high = caseload + asset_errors_high,
                        file_error_rate_now = now, file_error_rate_after = now + change, file_share_of_benefits = 100 * file_benefits / benefits) %>%
  select(-now, -eligible_after, -newly_ineligible_benefits, -bbce_by_qc)
stopifnot(!anyNA(fr24))
num <- setdiff(names(fr24)[sapply(fr24, is.numeric)], c("benefits", "file_benefits", "file_cases"))
wr(fr24 %>% mutate(across(all_of(num), ~ round(.x, 2)), file_benefits_millions = round(file_benefits / 1e6)) %>% select(-benefits, -file_benefits, -bbce) %>% arrange(state),
   "tab_removal_projection_by_state.csv")
grp <- function(x, lab) x %>% summarise(group = lab, states = n(), file_cases = sum(file_cases), file_benefits_billions = round(sum(file_benefits) / 1e9, 1),
                                        across(all_of(num), ~ round(weighted.mean(.x, file_benefits), 2)))
proj_sum <- bind_rows(grp(fr24 %>% filter(bbce), "All BBCE states"), grp(fr24 %>% filter(asset_rule == "BBCE, no asset test"), "BBCE, no asset test"),
                      grp(fr24 %>% filter(asset_rule == "BBCE, state asset test"), "BBCE, state asset limit"),
                      grp(fr24 %>% filter(!bbce), "No BBCE"), grp(fr24, "All states"))
wr(proj_sum, "tab_removal_projection_summary.csv")

# Not used as an estimate: the state share of benefit costs (7 U.S.C. 2013(a)(2), from fiscal year 2028):
# none below 6 percent, 5 percent from 6, 10 percent from 8, 15 percent from 10. The brackets are set on
# official rates, so this table adds a change measured on the frame to the official FY2025 rate, the
# latest published. The two are different measures, so the table is an illustration only.
br <- fr24 %>% mutate(with_estimate = error_rate_fy2025 + change, state_share_now = share_of(error_rate_fy2025), state_share_estimate = share_of(with_estimate),
                      added_cost_millions = round(benefits / 1e6 * (state_share_estimate - state_share_now) / 100))
wr(br %>% transmute(state, asset_rule, error_rate_fy2025, with_estimate = round(with_estimate, 2), state_share_now, state_share_estimate,
                    benefits_millions = round(benefits / 1e6), added_cost_millions) %>% arrange(state), "tab_removal_state_share_by_state.csv")

# (g) The same estimate on each year's cases: FY2019, FY2022, FY2023 and FY2024, each measured on the
# frame's cases of that year. Asset-test errors are computed as in (c) on each year's official rates,
# for the states that had BBCE in that year, weighted by the benefits of their cases in the frame.
# The change is the sum of the pieces before rounding. The official rate is given beside the frame's
# for reference; nothing is added to it.
bys <- YS %>%
  inner_join(d %>% select(state, fiscal_year, official = payment_error_rate), by = c("state", "fiscal_year")) %>%
  inner_join(proj %>% select(state, resource_share_now), by = "state") %>%
  mutate(resource_now = resource_share_now * official / 100,
         asset = ifelse(bbce_by_qc, (add(official, resource_now, S) + pmax(0, FLAT - resource_now)) / 2, 0),
         asset_low = ifelse(bbce_by_qc, add(official, resource_now, S_LO), 0), asset_high = ifelse(bbce_by_qc, add(official, resource_now, S_HI), 0))
stopifnot(nrow(bys) == 4 * 49, !anyNA(bys[c("official", "asset", "benefits")]))
ya <- function(x, lab) x %>% group_by(fiscal_year) %>%
  summarise(group = lab, official_error_rate = weighted.mean(official, benefits), asset_test_errors = weighted.mean(asset, benefits),
            asset_low = weighted.mean(asset_low, benefits), asset_high = weighted.mean(asset_high, benefits), .groups = "drop")
by_year <- bind_rows(ya(bys, "All states"), ya(bys %>% filter(bbce_by_qc), "BBCE states")) %>%
  inner_join(YR %>% select(-change), by = c("fiscal_year", "group")) %>%
  mutate(caseload = leave_on_income + leave_on_assets + cliff, change = asset_test_errors + caseload) %>%
  transmute(fiscal_year, group, states, cases, benefits_billions = round(benefits_billions, 1), file_error_rate_now = round(now, 2),
            asset_test_errors = round(asset_test_errors, 2), leave_on_income = round(leave_on_income, 2),
            leave_on_assets = round(leave_on_assets, 2), over_income_group = round(cliff, 2), change = round(change, 2),
            change_low = round(asset_low + caseload, 2), change_high = round(asset_high + caseload, 2),
            file_error_rate_after = round(now + change, 2), change_pct_of_file_rate = round(100 * change / now, 1), official_error_rate = round(official_error_rate, 2),
            benefits_leaving_pct = round(income_leavers_benefits_pct + asset_leavers_benefits_pct, 1),
            over_income_cases = cliff_cases, over_income_households_pct = round(cliff_households_pct, 2), over_income_whole_allotment = round(newly_ineligible_benefits, 2),
            over_income_error_now = round(cliff_error_now, 2), over_income_gross_only = round(cliff_gross_only, 2), over_income_gross_and_net = round(cliff_gross_and_net, 2),
            over_income_net_only = round(cliff_net_only, 2), over_income_with_error_now_pct = round(cliff_with_error_now_pct), over_income_mean_allotment = round(cliff_mean_allotment),
            over_income_mean_error_now = round(cliff_mean_error_now)) %>% arrange(group, fiscal_year)
stopifnot(nrow(by_year) == 8, by_year$change[by_year$group == "BBCE states" & by_year$fiscal_year == 2024] == estimate$change[1])
wr(by_year, "tab_removal_by_year.csv")

cat("\nasset-testing states\n"); print(testing, row.names = FALSE)
cat("\nscaling\n"); print(scaling, row.names = FALSE)
cat(sprintf("\nshare of error dollars: %.4f (%.4f to %.4f); Mississippi %.4f; flat %.2f points\n", S, S_LO, S_HI, S_MS, FLAT))
cat(sprintf("\nBBCE states in the file, FY2024: error rate on the file %.2f; official rate %.2f, official overpayment rate %.2f; asset-test errors %.3f; over-income group %.3f percent of benefits\n", FILE24, OFFICIAL24, OVER24, ASSET, B))
cat("\nwhat the file leaves out\n"); print(coverage, row.names = FALSE)
cat("\nnot used: every FY2024 case of the public file\n"); print(public_file_run, row.names = FALSE)
cat("\nthe estimate\n"); print(estimate, row.names = FALSE)
cat("\nthe estimate on each year's cases\n"); print(as.data.frame(by_year), row.names = FALSE)
cat("\nnot used: a smaller over-income group\n"); print(staying, row.names = FALSE)
cat("\nby group of states, benefit-weighted\n")
print(as.data.frame(proj_sum[, c("group", "states", "file_error_rate_now", "asset_errors", "caseload", "change", "change_low", "change_high", "file_error_rate_after", "error_rate_fy2024")]), row.names = FALSE)
cat("\nstate share on FY2025 rates: states that change bracket\n")
print(as.data.frame(br %>% filter(state_share_estimate != state_share_now) %>%
                      transmute(state, error_rate_fy2025, with_estimate = round(with_estimate, 2), state_share_now, state_share_estimate, added_cost_millions)), row.names = FALSE)
cat("\nineligible and eligible households, by asset test\n"); print(utils::read.csv(file.path(RES, "tab_removal_ineligible_by_asset_test.csv")), row.names = FALSE)
cat("\nwhole-allotment overpayments by cause, FY2022-2023\n"); print(utils::read.csv(file.path(RES, "tab_removal_whole_allotment_by_cause.csv")), row.names = FALSE)
print(utils::read.csv(file.path(RES, "tab_removal_whole_allotment_by_cause_difference.csv"))[, -1], row.names = FALSE)
cat("\nasset test apart from the income limit\n"); print(utils::read.csv(file.path(RES, "tab_removal_income_limit_groups.csv")), row.names = FALSE)
print(utils::read.csv(file.path(RES, "tab_removal_income_limit_groups_pooled.csv"))[, c("outcome", "term", "estimate", "se", "n", "states")], row.names = FALSE)
cat("\nadoption, dollar measures, two-way fixed effects\n"); print(utils::read.csv(file.path(RES, "tab_removal_adoption_dollars_twfe.csv"))[, c("outcome", "term", "estimate", "se")], row.names = FALSE)
cat("\nadoption, dollar measures, never-treated controls\n"); print(cs2[cs2$event_time %in% c("post_1_to_3", "pre_m4_to_m2"), c("outcome", "event_time", "estimate", "se", "ci_low", "ci_high")], row.names = FALSE)
print(utils::read.csv(file.path(RES, "tab_removal_adoption_dollars_levels.csv")), row.names = FALSE)

