# The ten states of Table C2: what they would save by paying their share on fewer benefits, and what they would pay under the
# higher share (Part 1: about $120 million against $740 million a year).
# Usage: cd 01_error_rates_and_cost_shares; Rscript cost_share_savings_vs_costs.R
# Reads: removal_pooled_fy2023_2024_states.csv (this folder, from caseload_effects_by_year_states.R); in cost_share_simulation/,
#   state_inputs.csv (included), caseload_point_estimates.csv (from 1_resample_caseload_effects.R) and fns_benefits_fy2025.csv;
#   ../00_qc_analysis_file/additional_data/fns_payment_error_rates_fy2025.csv.
# Writes: prints to the console; saved as outputs/cost_share_savings_vs_costs_output.txt.
# Note: savings = current state share x FY2025 benefits x share of benefits the rule removes;
#   added = 5 percentage points x FY2025 benefits x (1 - share of benefits the rule removes).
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
