# Step 4 of Appendix A: the errors states would make in applying an asset test they do not apply now, by state and fiscal year,
# and the benefit-weighted averages in Table C1 ("Households QC finds over the new asset limit") and in the Appendix A table
# (Approach A, Approach B, and their midpoint).
#   Approach A, the same share of error dollars: resource errors become 7.66 percent of the state's error dollars, as in the
#     nine states that applied the federal asset test in FY2022 and FY2023: added = (rate - now) x s / (1 - s) - now.
#   Approach B, the same amount: resource errors rise to 1.05 points of the error rate: added = 1.05 - now.
#   now = the state's resource errors today (its resource share of errors times its official error rate). Neither is below zero.
#   States with their own asset limit under $10,000 (Texas) add the errors expected from lowering a limit already applied:
#     the resource errors of the states with raised limits in FY2022-2023, times the proportion more survey households over the
#     federal limit than over $5,000. States with no BBCE, or with the federal limit, add nothing.
# Policy is as it stands now (Idaho and Indiana without BBCE, Louisiana with the federal limit): the *_current_policy files.
#   Rscript asset_test_errors.R
# run from this folder. Reads removal_by_year_states_current_policy.csv and state_limit_bands.csv (this folder),
# snap_policy/analyses/bbce_asset_errors/results/tab_removal_projection_by_state.csv and tab_resource_errors_by_asset_test.csv,
# and ../00_qc_analysis_file/additional_data/fns_payment_error_rates_fy2023.csv and _fy2024.csv.
suppressMessages(library(data.table))
S_SHARE <- 0.0766; FLAT <- 1.05
RES <- "snap_policy/analyses/bbce_asset_errors/results"
proj <- fread(file.path(RES, "tab_removal_projection_by_state.csv"))[, .(state, resource_share_now)]
raised <- fread(file.path(RES, "tab_resource_errors_by_asset_test.csv"))[era == "FY2022-2023" & bbce_asset_test == "raised", mean_pp]
bands <- fread("state_limit_bands.csv")[group == "all households" & state_limit == 5000]
Q_SMALL <- raised * (bands$over_federal / bands$over_state_limit - 1)
st <- fread("removal_by_year_states_current_policy.csv")[!state %in% c("All states", "BBCE states")]
st[, benefits := as.numeric(benefits)]

one_year <- function(y) {
  off <- fread(sprintf("../00_qc_analysis_file/additional_data/fns_payment_error_rates_fy%d.csv", y))[, .(state, o = as.numeric(payment_error_rate))]
  d <- merge(merge(st[fiscal_year == y], off, by = "state"), proj, by = "state")
  d[, now := resource_share_now * o / 100]
  d[, `:=`(A = pmax(0, (o - now) * S_SHARE / (1 - S_SHARE) - now), B = pmax(0, FLAT - now))]
  d[, small := bbce_by_qc == TRUE & !is.na(state_limit) & state_limit > 0 & state_limit < 10000]
  for (v in c("A", "B")) d[, (v) := fifelse(bbce_by_qc != TRUE | asset_rule == "BBCE, federal asset test", 0, fifelse(small, Q_SMALL, get(v)))]
  d[, mid := (A + B) / 2]
  w <- function(x, s) sum(x[s] * d$benefits[s]) / sum(d$benefits[s])
  bb <- d$bbce_by_qc == TRUE; all <- rep(TRUE, nrow(d))   # BBCE states include Louisiana, which adds nothing at the federal limit
  data.table(fiscal_year = y, group = c("BBCE states", "All states"),
             approach_A = c(w(d$A, bb), w(d$A, all)), approach_B = c(w(d$B, bb), w(d$B, all)), midpoint = c(w(d$mid, bb), w(d$mid, all)))
}
res <- rbind(one_year(2023), one_year(2024))
cat(sprintf("Q_SMALL (Texas): %.3f points\n\n", Q_SMALL))
print(res[, lapply(.SD, function(x) if (is.numeric(x) && !is.integer(x)) round(x, 2) else x)], row.names = FALSE)
