# Code for the Better Government Lab comment on the proposed rule ending BBCE

This repository holds the code behind the Better Government Lab's public comment on the U.S. Department of Agriculture's
proposed rule "Supplemental Nutrition Assistance Program: Reforming Categorical Eligibility" (docket FNA-2026-0661) and its
Regulatory Impact Analysis (RIA). Appendix C of the comment lists, for each table and figure, the scripts that produce it.
The comment describes every method in its text; this code lets a reader reproduce the numbers.

Every input is public. The repository holds the code, small tables of program rules and published figures, and the
output files the scripts wrote for the comment. It does not hold the survey or QC microdata; the sections below say where
to get them.

## Folders

| Folder | What it covers |
|---|---|
| `00_qc_analysis_file/` | Builds the analysis file of SNAP Quality Control (QC) cases from the public QC files: the amounts the state agency budgeted, rebuilt from the allotment issued and the error findings, beside the amounts QC verified. Taken from the `snap_qc` project (https://github.com/giannella/snap_qc, Apache License 2.0; see `00_qc_analysis_file/LICENSE`). Several scripts in `01_error_rates_and_cost_shares/` run with this folder as the working directory. |
| `00_data_prep/` | Converts the public QC files to CSV (`qc_to_csv.R`) and extracts the survey records the reconstruction uses (`sipp/`). |
| `01_error_rates_and_cost_shares/` | Part 1 and Part 3 of the comment and Appendix A: the rule's effect on payment error rates (Table C1), state cost shares (Table C2 and the simulations), the savings and added costs in the ten states, households and benefits lost under each federal test (the Part 3 table), and overpayment rates when states adopted BBCE (note 3). `snap_policy/` is the part of the lab's `SNAP_policy` analysis that measures resource errors from the QC annual reports. |
| `02_resource_estimate_reconstruction/` | Part 2 and Appendix B: the reconstruction of the Department's resource equation (Tables C3, C4, C6 and C7), the decomposition of the rise from 4.1 to 11.5 percent, the survey undercount, the state-level check in the Limitations, and the 2019 equation applied to fiscal year 2023 cases. |
| `03_state_checks/` | Part 3: households over the federal income limits in states that raised their limits after fiscal year 2019, and the resource losses implied by the RIA's state table (Appendix C of the RIA). |

Each analysis folder has an `outputs/` folder (or output files beside the scripts) holding what the scripts printed for
the comment.

## Data to download

| Data | Files | Where |
|---|---|---|
| SNAP QC public use files | `qc_pub_fy2003.dta` to `qc_pub_fy2016.dta`; `qc_pub_fy2017.sav` to `qc_pub_fy2024.sav` (the analysis file does not use FY2020 or FY2021; the reconstruction reads FY2020, its pre-pandemic months) | https://snapqcdata.net/datafiles. Put the FY2017-2024 `.sav` files in `00_qc_analysis_file/qc_data/`. Convert the files the reconstruction reads to CSV with `00_data_prep/qc_to_csv.R` (FY2016, 2019, 2020 and 2023). `qc_to_csv.R` adds the STATENAME column that FNS's CSV downloads carry; the CSV downloads themselves work as well. `rebuild_usda_model_aug2009.R` reads `qc_pub_fy2009.dta` and `qc_pub_fy2016.dta` directly. `snap_policy/analyses/bbce_asset_errors/inputs/public_file_error_rates.R` reads `qc_data/` under `01_error_rates_and_cost_shares/snap_policy/`: put the FY2017-2019 and FY2022-2024 `.sav` files there, and the FY2003-2016 `.dta` files either there or in a folder named by the environment variable `QC_PRE2017_DIR`. |
| Survey of Income and Program Participation (SIPP), 2020 panel file | `pu2020.csv` (in `pu2020_csv.zip`); December 2019 is MONTHCODE 12 | https://www2.census.gov/programs-surveys/sipp/data/datasets/2020/ |
| SIPP, 2023, 2024 and 2025 files | `pu2023.sas7bdat`, `pu2024.sas7bdat`, `pu2025.sas7bdat` (December 2022, 2023 and 2024) | https://www2.census.gov/programs-surveys/sipp/data/datasets/2023/ (and `/2024/`, `/2025/`). Put them in `00_qc_analysis_file/sipp_assets/`. |
| SIPP 2008 panel, wave 4 | `w4/l08puw4.zip` (core), `w4/p08putm4.zip` (topical module 4), `l08puw1.sas`, `p08putm4.sas` | https://www2.census.gov/programs-surveys/sipp/data/datasets/2008/ |
| FNS payment error rates by state | FY2017-2025, as CSV in `00_qc_analysis_file/additional_data/fns_payment_error_rates_fyYYYY.csv` (included) | https://www.fns.usda.gov/snap/qc/per |
| SNAP QC annual reports | FY2002-2014, 2019, 2022, 2023 (PDFs; the tables read from them are included) | https://www.fns.usda.gov/snap/qc/annual-reports; `snap_policy/methods/qc_annual_reports/download_reports.R` and `sources.csv` list each file |
| FNS benefits by state, FY2025 | included as `cost_share_simulation/fns_benefits_fy2025.csv` | FNS SNAP Data Tables, https://www.fns.usda.gov/pd/supplemental-nutrition-assistance-program-snap |
| The 2026 RIA | a text conversion is included as `02_resource_estimate_reconstruction/inputs/ria_2026_text_conversion.txt` | docket FNA-2026-0661 on regulations.gov |
| The 2019 RIA | Appendix A's coefficients are typed into `apply_2019_ria_equation.R` | docket FNS-2018-0037, document FNS-2018-0037-0002 |

State BBCE policies (`bbce_income.csv`, `bbce_asset.csv`, `state_vehicle_rules.csv`) were compiled from USDA's BBCE charts,
the ERS SNAP Policy Database and state sources; `snap_policy/methods/reconstruction_fy2003_2024/tables/SOURCES.md`
documents the monthly BBCE table.

## Software

R 4.5.1 with data.table 1.17.8, dplyr 1.1.4, tidyr 1.3.1, haven 2.5.5, here 1.0.2, bit64 (for the survey's 64-bit household IDs), usmap (state FIPS codes in `bbce_rule_analysis.R`), and, for the QC analysis
file, ranger 0.17.0, yardstick 1.3.2, ggplot2 4.0.0 and scales 1.4.0. Reading the annual report PDFs needs pdftools 3.9.0.

## Order to run

1. **QC analysis file.** In `00_qc_analysis_file/`, with the QC `.sav` files in `qc_data/`:
   `Rscript 1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R`.
   It writes `all_years.rds`, `final.rds` and `reg_model_data.rds` (237,557 cases, FY2017-2019 and FY2022-2024). The
   comment used the file built on November 9, 2026 (snap_qc commit 9d0ef22; sha256 beginning 08e0e825).
2. **Survey extracts.** `00_data_prep/sipp/sipp2020_extract.R pu2020.csv sipp_dec_2019.rds`, then
   `00_data_prep/sipp/usda_rb_extract.R pu2020.csv sipp_dec_2019.rds sipp_dec_2019_rb.rds`; for the August 2009 survey,
   first cut the August 2009 core records from the wave 4 core file (RHCALMN and RHCALYR in columns 26-31) with
   `awk 'substr($0,26,6)=="082009"' l08puw4.dat > core_aug2009.dat`, then run `00_data_prep/sipp/usda_sipp2008_prep.R`
   (its header gives the arguments). The December 2022-2024 extracts are written
   by `bbce_rule_analysis.R` itself, as caches in `sipp_assets/data/`, the first time it runs.
3. **Caseload steps and error rates (Table C1, Appendix A, Part 3 table).** From `00_qc_analysis_file/`:
   `Rscript ../01_error_rates_and_cost_shares/bbce_rule_analysis.R`, then
   `Rscript ../01_error_rates_and_cost_shares/caseload_effects_by_year_states.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares`
   (and the same arguments for `caseload_effects_by_year.R` and `caseload_effects_by_year_people.R`, with the output folder
   `../01_error_rates_and_cost_shares/snap_policy/analyses/bbce_asset_errors/inputs` for `caseload_effects_by_year.R`).
   Then, from `01_error_rates_and_cost_shares/`: `Rscript asset_test_errors.R` (Step 4 and the asset row of Table C1).
4. **Resource errors in the QC annual reports, and overpayment rates (note 3).** From `01_error_rates_and_cost_shares/snap_policy/`:
   `Rscript methods/qc_annual_reports/build_resource_error_shares.R` (only if the PDFs change; its tables are included),
   `Rscript analyses/bbce_asset_errors/inputs/public_file_error_rates.R` (needs the QC files in `qc_data/`), and
   `Rscript analyses/bbce_asset_errors/bbce_asset_errors.R`.
5. **Cost shares (Table C2 and the simulations).** From `00_qc_analysis_file/`:
   `Rscript ../01_error_rates_and_cost_shares/cost_share_simulation/1_resample_caseload_effects.R ../01_error_rates_and_cost_shares/caseload_effects_by_year_states.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares/cost_share_simulation 1000`
   (1,000 resamples; several hours). Its output, `cost_share_simulation/caseload_draws.rds` (1.3 MB of draws, not
   microdata), is included, so the next command can be run without this step. Then
   `Rscript 01_error_rates_and_cost_shares/cost_share_simulation/2_simulate_cost_share.R 01_error_rates_and_cost_shares/cost_share_simulation`
   from the repository root. Finally, from `01_error_rates_and_cost_shares/`: `Rscript cost_share_savings_vs_costs.R`.
6. **The reconstruction (Part 2).** From `02_resource_estimate_reconstruction/`, after `mkdir data usda`, each of
   `rebuild_usda_model_dec2019.R`, `nonreporter_share_reproduces_usda.R`, `assets_over_limit_table_c6.R`, `assets_all_households_table_c7.R`,
   `reconstruction_variants.R`, `reconstruction_weighting_variants.R` and `state_estimates_check.R` takes the same eight arguments:
   `sipp_dec_2019_rb.rds inputs/state_vehicle_rules.csv usda_common.R qc_pub_fy2020.csv qc_pub_fy2023.csv qc_pub_fy2019.csv inputs/ria_2026_text_conversion.txt <bootstrap draws>`.
   Each takes seconds with 0 draws; the ranges in the comment used 200 to 1,000 draws. For the state-level check in the
   Limitations (correlation 0.81), run `state_estimates_check.R` with `inputs/state_vehicle_rules_viii8.csv` and `usda_common_vehicle_rules_viii8.R`.
   For the August 2009 survey: `rebuild_usda_model_aug2009.R sipp_aug_2009.rds inputs/state_vehicle_rules.csv usda_common.R qc_pub_fy2009.dta qc_pub_fy2016.dta qc_pub_fy2023.csv inputs/bbce_income.csv inputs/bbce_asset.csv`,
   once as is and once with the environment variable `ASSETDEF=guide2009` (the 2009 model's asset list); then
   `decompose_rise_4.1_to_11.5.R` with the eight arguments above. The survey undercount:
   `build_sipp_units.R <folder with sipp_dec_2022..2024.rds> sipp_dec_2019.rds inputs/state_vehicle_rules.csv data/sipp_units.rds usda_common.R`,
   then `sipp_snap_undercount.R data/sipp_units.rds qc_pub_fy2019.csv`. Appendix B:
   `apply_2019_ria_equation.R qc_pub_fy2016.csv qc_pub_fy2023.csv inputs/state_vehicle_rules.csv`.
7. **State checks (Part 3).** `03_state_checks/income_limits_2019_to_2024.R 00_qc_analysis_file/all_years.rds 00_qc_analysis_file/additional_data/bbce_income.csv 03_state_checks/outputs`
   (about 90 seconds) and `03_state_checks/ria_state_table_check.R qc_pub_fy2023.csv qc_pub_fy2019.csv 02_resource_estimate_reconstruction/inputs/ria_2026_text_conversion.txt`.

## Where each figure in the comment comes from

| In the comment | Figure | Script | Where the number is |
|---|---|---|---|
| Table C1, error rate now and the caseload rows | 6.81 / 7.44 / 7.13 percent; income and resource leavers; households QC finds over the income limits | `caseload_effects_by_year_states.R` | `removal_by_year_states_current_policy.csv` and `removal_pooled_fy2023_2024_states_current_policy.csv`, rows "BBCE states" (columns `now`, `leave_on_income`, `leave_on_assets`, `cliff`); split by test in `removal_pooled_fy2023_2024_tests_current_policy.csv` |
| Table C1, asset row; Appendix A approach table | A +0.84 / +0.80; B +0.88 / +0.90; midpoint +0.86 / +0.85 | `asset_test_errors.R` | `01_error_rates_and_cost_shares/outputs/asset_test_errors_output.txt` |
| Appendix A, Step 4 | 7.7 percent of error dollars; 1.05 points (0.72 to 1.62) in the nine asset-testing states | `bbce_asset_errors.R` | `results/tab_removal_asset_testing_states.csv`, row FY2022-2023 (`pooled_share`, `weighted_pp`) |
| Appendix A, why the midpoint | elasticity 0.71 and others | `bbce_asset_errors.R` | `results/tab_removal_scaling_test.csv` |
| Table C2 | ten states; $830 million a year | `2_simulate_cost_share.R` (check at the top), `cost_share_savings_vs_costs.R` | `cost_share_simulation/2_output.txt`, first lines; `outputs/cost_share_savings_vs_costs_output.txt` |
| Part 1, simulations | at least three states in 99 percent of simulations; nine in the typical one; 88 percent with asset-test errors halved | `2_simulate_cost_share.R` | `cost_share_simulation/2_output.txt` and `simulation_results.csv` |
| Part 1, savings against added cost in the ten states | $120 million against $740 million a year | `cost_share_savings_vs_costs.R` | `01_error_rates_and_cost_shares/outputs/cost_share_savings_vs_costs_output.txt`, last line |
| Note 3, overpayment rates | +0.05 points (SE 0.54); 3.1 and 3.1; 9.8 and 10.0 percent | `bbce_asset_errors.R` with `public_file_error_rates.R` | `results/tab_removal_adoption_dollars.csv` (overpayment_rate, post_1_to_3); `results/tab_removal_ineligible_by_asset_test.csv` |
| Part 3 table | households and benefits lost by test, FY2023 and FY2024 | `caseload_effects_by_year.R`, `caseload_effects_by_year_people.R` | `removal_by_year.csv` and `removal_by_year_tests.csv` |
| Table C3, rows 1 to 3; note 12 | 4.1, 7.2 and 11.5 percent; 57.7 percent | `nonreporter_share_reproduces_usda.R` | `02_.../outputs/nonreporter_share_reproduces_usda_output.txt`, table "Applied to FY2023 QC" |
| Table C3, row 4; note 10 | 12.9 percent; 66 percent; 7.9 million non-reporting households | `rebuild_usda_model_dec2019.R`, `nonreporter_share_reproduces_usda.R` | `outputs/rebuild_usda_model_dec2019_output.txt` (SUMMARY line); `outputs/nonreporter_share_reproduces_usda_output.txt`, line "Equation sample" |
| Table C3 and C4, range for the share | 55 to 66 percent | `reconstruction_weighting_variants.R` (55 percent, nothing tuned), `rebuild_usda_model_dec2019.R` (66 percent) | `outputs/reconstruction_weighting_variants_output.txt`, row D1 |
| Table C4 note, sampling range | about 50 to 66 percent | `nonreporter_share_reproduces_usda.R` with 200 draws | `outputs/nonreporter_share_reproduces_usda_output.txt` is the run without draws; the comment's range (49.5 to 66.7) is from the 200-draw run |
| Table C4 note, net shortfall in survey households | 15.2 million survey households reporting SNAP against 18.8 million QC households; about 19 percent (a net count, which understates non-reporting; the comment's household rate of 23 percent is from Meyer, Mittag, and Goerge 2022) | `build_sipp_units.R`, `sipp_snap_undercount.R` | `outputs/sipp_snap_undercount_output.txt` |
| Part 2, about 2.7 million unreported participants | 11.78 million QC households in the equation's group times 23 percent | `nonreporter_share_reproduces_usda.R` | `outputs/nonreporter_share_reproduces_usda_output.txt`, line "QC, pre-pandemic FY2020"; the multiplication is in the text |
| Tables C6 and C7 | medians, shares over the limit, 28.5 and 30.1 percent, 64 percent | `assets_over_limit_table_c6.R`, `assets_all_households_table_c7.R` | `outputs/assets_over_limit_table_c6_output.txt`; `outputs/assets_all_households_table_c7_output.txt` |
| Part 2, the rise from 4.1 to 11.5 percent | +0.4, +1.3, +4.7, +0.3, +0.7 | `rebuild_usda_model_aug2009.R` (both asset lists), `decompose_rise_4.1_to_11.5.R`, `nonreporter_share_reproduces_usda.R` | `outputs/rebuild_usda_model_aug2009_guide2009_output.txt` (52 percent gives 4.1 on FY2016 and 4.5 on FY2023); `outputs/decompose_rise_4.1_to_11.5_output.txt` (5.8, 10.8 and the split); 11.5 at 58 percent |
| Part 2, Limitations | correlation 0.81 with the Department's state figures | `state_estimates_check.R` with the Table VIII.8 vehicle-rule files (`state_vehicle_rules_viii8.csv`, `usda_common_vehicle_rules_viii8.R`) | `outputs/state_estimates_check_viii8_output.txt`, row "+ vehicle rule + region" |
| Appendix B | 4.4 percent (4.4 to 5.8 across readings) | `apply_2019_ria_equation.R` | `outputs/apply_2019_ria_equation_output.txt` |
| Part 3, states that raised their limits; Summary, 9.1 and 4.8 percent | 3.9 to 12.2 percent; 4.6 points; 9.1 (FY2024) and 4.8 (FY2019) percent | `income_limits_2019_to_2024.R` | `03_state_checks/outputs/income_limits_2019_to_2024_output.txt`, first table (`over_all`) and the difference-in-differences block |
| Part 3, state table | Texas 18.7, Idaho 18.5, Nebraska 15.4, Indiana 12.4 percent | `ria_state_table_check.R` | `03_state_checks/outputs/ria_state_table_check_output.txt` |

## Notes

- The output files are those the scripts wrote for the comment. On this copy of the code we repeated the runs that take
  seconds to minutes (the reconstruction scripts in `02_resource_estimate_reconstruction/` without bootstrap draws,
  `apply_2019_ria_equation.R`, `sipp_snap_undercount.R`, both state checks, `bbce_asset_errors.R`, `asset_test_errors.R` and
  `cost_share_savings_vs_costs.R`); they reproduce the figures above. The QC analysis file, the caseload steps, the
  bootstrap ranges, the 1,000 resamples and the 10,000 simulations were not repeated; their outputs are included as written.
- The scripts in `01_error_rates_and_cost_shares/` that start from `bbce_rule_analysis.R` evaluate parts of it by
  reading its text, so its section markers must stay as they are.
- `bbce_rule_analysis.R` was written by Ben Molin.

## License

The code in this repository is released under the Apache License 2.0; see `LICENSE`. The `snap_qc` code in
`00_qc_analysis_file/` is distributed under the same license.
