# Savings against added cost share in the ten states of Table C2.
# Comment, Part 1 ("These Costs Bear on the Department's Statements About the Burden on States"): the ten states together
# would save about $120 million a year by paying their share on fewer benefits, and would pay about $740 million a year
# more under the higher share after allowing for the smaller benefit total.
#
# For each state that moves to a higher cost share in Table C2:
#   savings = current state share x FY2025 benefits x share of benefits the rule removes
#   added   = 5 percentage points  x FY2025 benefits x (1 - share of benefits the rule removes)
# The share of benefits the rule removes is the state's pooled FY2023-2024 estimate (households leaving on income plus
# households leaving on assets, as shares of benefits) from caseload_effects_by_year_states.R.
#
#   Rscript cost_share_savings_vs_costs.R
# run from this folder. Reads removal_pooled_fy2023_2024_states.csv (this folder), cost_share_simulation/state_inputs.csv,
# cost_share_simulation/caseload_point_estimates.csv, cost_share_simulation/fns_benefits_fy2025.csv and
# ../00_qc_analysis_file/additional_data/fns_payment_error_rates_fy2025.csv.
suppressMessages(library(data.table))
share <- function(r) { r <- round(r, 2); 5 * ((r >= 6) + (r >= 8) + (r >= 10)) }   # section 10105 thresholds

inp <- fread("cost_share_simulation/state_inputs.csv")
pt  <- fread("cost_share_simulation/caseload_point_estimates.csv")
ben <- fread("cost_share_simulation/fns_benefits_fy2025.csv")[, .(state, benefits = as.numeric(benefits_fy2025))]
r25 <- fread("../00_qc_analysis_file/additional_data/fns_payment_error_rates_fy2025.csv")[, .(state, r = as.numeric(payment_error_rate))]
pool <- fread("removal_pooled_fy2023_2024_states.csv")[, .(state, lost_pct = income_leavers_benefits_pct + asset_leavers_benefits_pct)]

# Table C2: FY2025 official rate plus the estimated change (caseload steps plus asset-test errors), as in 2_simulate_cost_share.R
x <- merge(inp[bbce == TRUE & state != "Indiana"], pt[, .(state, cl = effect)], by = "state")
x <- merge(merge(merge(x, ben, by = "state"), r25, by = "state"), pool, by = "state")
x[, `:=`(now = share(r), new = share(r + cl + q_c2))]
up <- x[new > now]
up[, `:=`(added_c2 = (new - now) / 100 * benefits / 1e6,
          savings = now / 100 * benefits * lost_pct / 100 / 1e6,
          added_net = (new - now) / 100 * benefits * (1 - lost_pct / 100) / 1e6)]
print(up[order(-added_c2), .(state, rate_fy2025 = r, with_change = round(r + cl + q_c2, 2), share_now = now, share_new = new,
                             benefits_millions = round(benefits / 1e6), benefits_lost_pct = round(lost_pct, 1),
                             added_cost_table_c2 = round(added_c2), savings = round(savings), added_after_smaller_benefits = round(added_net))],
      row.names = FALSE)
cat(sprintf("\nTen states: Table C2 added cost $%.0f million a year; savings from paying their share on fewer benefits $%.0f million;\nadded cost after allowing for the smaller benefit total $%.0f million.\n",
            sum(up$added_c2), sum(up$savings), sum(up$added_net)))
