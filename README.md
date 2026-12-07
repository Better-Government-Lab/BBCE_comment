# Code for the Better Government Lab comment on the proposed rule ending BBCE

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24917304.svg)](https://doi.org/10.5281/zenodo.24917304)

Each release is archived on Zenodo. https://doi.org/10.5281/zenodo.24917304 always resolves to the latest release; the comment cites version 1.0.1, the code as used for the comment as submitted.

This repository holds the code behind the Better Government Lab's public comment on a proposed rule from the U.S.
Department of Agriculture (the Department), "Supplemental Nutrition Assistance Program: Reforming Categorical Eligibility"
(docket FNA-2026-0661), and on its Regulatory Impact Analysis (RIA). The rule would end broad-based categorical
eligibility (BBCE). The comment describes each method in its text, so you can follow it without the code. Appendix C of
the comment lists the scripts behind each table and figure. Use this code to reproduce the numbers.

Every input is public. The repository holds the code, small tables of program rules and published figures, and the output
files the scripts wrote for the comment. It does not hold the survey microdata or the SNAP Quality Control (QC) microdata;
"Data to download" says where to get them. The code is released under the Apache License 2.0 (see "License").

## How the code maps to the comment

The comment makes three kinds of estimates, and the code has a folder for each.

- **The rule's effect on payment error rates and state cost shares** (Part 1, Appendix A, Tables C1 and C2, the Part 3
  table). These start from two sources. The first is the public QC case files, rebuilt into an analysis file that puts
  what the state agency budgeted beside what QC verified. The second is a survey model of households over the resource
  limit. The code is in `01_error_rates_and_cost_shares/`.
- **The reconstruction of the Department's resource estimate** (Part 2, Appendix B, Tables C3, C4, C6 and C7). This
  rebuilds the Department's microsimulation model from its contractor's public documentation, on the Survey of Income and
  Program Participation (SIPP) for December 2019, and applies it to QC cases. The code is in
  `02_resource_estimate_reconstruction/`.
- **Checks of the RIA's state figures** (Part 3). These use the QC files and the RIA's own tables. The code is in
  `03_state_checks/`.

## Repository layout

| Folder | What it holds | When it runs |
|---|---|---|
| `00_qc_analysis_file/` | The build of the QC analysis file (`1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R` and `features.R`); the program-parameter tables it reads (`additional_data/`); and the folders for the raw QC files (`qc_data/`) and for the SIPP files the survey model reads (`sipp_assets/`). Copied from the `snap_qc` project (https://github.com/giannella/snap_qc). Several scripts in `01_` run with this folder as the working directory. | First |
| `00_data_prep/` | `sipp/`, which extracts the survey records the reconstruction uses. | First |
| `01_error_rates_and_cost_shares/` | Ben Molin's `bbce_rule_analysis.R` (the survey model, and the rule applied to fiscal year (FY) 2024 cases); the caseload scripts; the asset-test errors; the cost-share simulation (`cost_share_simulation/`); and `snap_policy/`, the part of the lab's SNAP policy analysis that measures resource errors from the QC annual reports and overpayment rates from the public files. | After `00_` |
| `02_resource_estimate_reconstruction/` | The rebuild of the Department's model and its variants; the decomposition of the rise from 4.1 to 11.5 percent; the survey undercount; and the 2019 equation applied to FY2023 cases. Shared definitions are in `usda_common.R`, and inputs are in `inputs/`. | After `00_data_prep/`. Independent of `01_`, except that two scripts read SIPP caches written by `bbce_rule_analysis.R` |
| `03_state_checks/` | Households over the federal income limits in states that raised their limits after FY2019, and the resource losses implied by the RIA's state table. | After `00_` |

Each analysis folder keeps what the scripts printed for the comment, in an `outputs/` folder or beside the scripts. Every
script opens with a header that says what it does, how to run it, what it reads and what it writes.

## How the pieces fit together

Arrows show which script reads which script's output. Square brackets name what the step produces in the comment.

```
DATA PREPARATION
  QC files (.sav, .dta) --> 00_qc_analysis_file/1_data_munging...R --> reg_model_data.rds, all_years.rds, final.rds
  QC files (CSV downloads: FY2016, 2019, 2020, 2023) --> read as downloaded by the reconstruction and state checks
  SIPP 2020 panel --> 00_data_prep/sipp/sipp2020_extract.R --> sipp_dec_2019.rds
                  --> 00_data_prep/sipp/usda_rb_extract.R --> sipp_dec_2019_rb.rds
  SIPP 2008 panel, wave 4 --> 00_data_prep/sipp/usda_sipp2008_prep.R --> sipp_aug_2009.rds
  SIPP 2023-2025 files --> bbce_rule_analysis.R (first run) --> sipp_assets/data/sipp_dec_2022.rds to sipp_dec_2024.rds
  QC annual report PDFs --> snap_policy/methods/qc_annual_reports/download_reports.R
                        --> build_resource_error_shares.R --> methods/qc_annual_reports/tables/ (included)

ERROR RATES AND COST SHARES (01_error_rates_and_cost_shares/)
  bbce_rule_analysis.R  (Part A, the survey model, is read as text by the three caseload scripts and 1_resample)
  + reg_model_data.rds
    --> caseload_effects_by_year.R --> snap_policy/analyses/bbce_asset_errors/inputs/removal_by_year*.csv   [Part 3 table]
    --> caseload_effects_by_year_states.R --> removal_by_year*.csv, removal_pooled_fy2023_2024_*.csv,
                                              *_current_policy.csv, state_limit_bands.csv (all in 01_)   [Table C1 caseload rows]
    --> caseload_effects_by_year_people.R --> shares of people (printed)
  QC files --> snap_policy/analyses/bbce_asset_errors/inputs/public_file_error_rates.R --> inputs/public_file_*.csv
  removal_by_year*.csv (inputs/) + public_file_*.csv + annual-report tables
    --> bbce_asset_errors.R --> results/tab_*.csv   [Appendix A Step 4; overpayment footnote in Part 1]
  caseload_effects_by_year_states.R output + bbce_asset_errors.R results
    --> asset_test_errors.R   [Table C1 asset row; Appendix A table of approaches]
  caseload_effects_by_year_states.R (run as text) + bbce_rule_analysis.R
    --> cost_share_simulation/1_resample_caseload_effects.R --> caseload_draws.rds, caseload_point_estimates.csv (included)
    --> cost_share_simulation/2_simulate_cost_share.R (also reads FNS error rates, bbce_asset_errors.R results)
                                                                       [Table C2; the 10,000 simulations]
  removal_pooled_fy2023_2024_states.csv + cost_share_simulation inputs
    --> cost_share_savings_vs_costs.R   [$120 million against $740 million]

RECONSTRUCTION (02_resource_estimate_reconstruction/)
  sipp_dec_2019_rb.rds + QC CSVs (FY2019, FY2020, FY2023) + usda_common.R + RIA text
    --> rebuild_usda_model_dec2019.R                         [Table C3, row 4: 12.9 percent at 66 percent non-reporters]
    --> nonreporter_share_reproduces_usda.R                  [Table C3, rows 1-3; Table C4; 7.9 and 11.8 million households]
    --> assets_over_limit_table_c6.R, assets_all_households_table_c7.R          [Tables C6 and C7]
    --> state_estimates_check.R                              [state check in the Limitations]
          its code from line 6 to "wcor <- function" is run by:
            reconstruction_variants.R, reconstruction_weighting_variants.R    [55 percent end of the range]
            decompose_rise_4.1_to_11.5.R (also reads data/rebuild_2009.rds)  [+4.7 and +0.3 points]
  sipp_aug_2009.rds + QC (FY2009, FY2016, FY2023) --> rebuild_usda_model_aug2009.R --> data/rebuild_2009*.rds
                                                                       [4.1 on FY2016; 4.5 on FY2023; asset list +1.3]
  sipp_dec_2019.rds + SIPP caches 2022-2024 --> build_sipp_units.R --> data/sipp_units.rds
    --> sipp_snap_undercount.R                               [19 percent net shortfall in households]
  QC CSVs (FY2016, FY2023) --> apply_2019_ria_equation.R     [Appendix B: 4.4 percent]

STATE CHECKS (03_state_checks/)
  all_years.rds + bbce_income.csv --> income_limits_2019_to_2024.R      [9.1 and 4.8 percent; ten states, 3.9 to 12.2]
  QC CSVs (FY2019, FY2023) + RIA text --> ria_state_table_check.R       [Texas, Idaho, Nebraska, Indiana]
```

Three groups of files pass results between scripts, and their names are easy to confuse.

- **`removal_by_year*.csv`.** All three caseload scripts write `removal_by_year.csv`, `removal_by_year_states.csv`,
  `removal_by_year_tests.csv` and `removal_by_year_cliff_nature.csv`, and two copies are kept:
  - The copies in `snap_policy/analyses/bbce_asset_errors/inputs/` come from `caseload_effects_by_year.R`. They give the
    Part 3 table and feed `bbce_asset_errors.R`.
  - The copies in `01_error_rates_and_cost_shares/` come from `caseload_effects_by_year_states.R`, which treats states
    with their own asset limit differently. They feed `2_simulate_cost_share.R`.

  Run `caseload_effects_by_year_people.R` with an output folder of its own, so it does not overwrite either set.
- **Files ending `_current_policy.csv`.** These apply state policy as it stands now: Idaho and Indiana out of BBCE, and
  Louisiana at the federal asset limit. Table C1, Table C2 and the asset-test errors use them. The cost-share simulation
  applies the same policy (Idaho and Indiana left out, no asset-test errors added for Louisiana); one version keeps FY2023-24
  policy for comparison.
- **`state_inputs.csv`** in `cost_share_simulation/`. An included table of each state's policy, its own asset limit, its
  resource share of error dollars, and the asset-test errors used in Table C2.

Some scripts run parts of other scripts, read as text. Do not change these parts:

- `bbce_rule_analysis.R`: the caseload scripts run its code up to the line `# PART B. QC` and replace two lines of Part A.
- `state_estimates_check.R`: three scripts run its lines 6 through `wcor <- function`, so its header must stay five lines.
- `caseload_effects_by_year_states.R`: `1_resample_caseload_effects.R` runs it from the line `args <- commandArgs` through
  `stopifnot(chk$k == 1`.

## Data to download

| Data | Files | Where |
|---|---|---|
| SNAP QC public use files | `qc_pub_fy2003.dta` to `qc_pub_fy2016.dta`; `qc_pub_fy2017.sav` to `qc_pub_fy2024.sav`; the CSV files for FY2016, 2019, 2020 and 2023 (`qcfy2016_csv.zip` and so on). The analysis file does not use FY2020 or FY2021; the reconstruction reads FY2020, its pre-pandemic months. | https://snapqcdata.net/datafiles. See the notes below the table for where to put each file. |
| Survey of Income and Program Participation (SIPP), 2020 panel file | `pu2020.csv` (in `pu2020_csv.zip`); December 2019 is MONTHCODE 12 | https://www2.census.gov/programs-surveys/sipp/data/datasets/2020/ |
| SIPP, 2023, 2024 and 2025 files | `pu2023.sas7bdat`, `pu2024.sas7bdat`, `pu2025.sas7bdat` (December 2022, 2023 and 2024) | https://www2.census.gov/programs-surveys/sipp/data/datasets/2023/ (and `/2024/`, `/2025/`). Put them in `00_qc_analysis_file/sipp_assets/`. |
| SIPP 2008 panel, wave 4 | `w4/l08puw4.zip` (core), `w4/p08putm4.zip` (topical module 4), `l08puw1.sas`, `p08putm4.sas` | https://www2.census.gov/programs-surveys/sipp/data/datasets/2008/ |
| Payment error rates by state, from USDA's Food and Nutrition Service (FNS) | FY2017-2025, as CSV in `00_qc_analysis_file/additional_data/fns_payment_error_rates_fyYYYY.csv` (included) | https://www.fns.usda.gov/snap/qc/per |
| SNAP QC annual reports | FY2002-2014, 2019, 2022, 2023 (PDFs; the tables read from them are included) | https://www.fns.usda.gov/snap/qc/annual-reports. `snap_policy/methods/qc_annual_reports/download_reports.R` and `sources.csv` list each file. |
| FNS benefits by state, FY2025 | Included as `cost_share_simulation/fns_benefits_fy2025.csv` | FNS SNAP Data Tables, https://www.fns.usda.gov/pd/supplemental-nutrition-assistance-program-snap |
| The 2026 RIA | A text conversion is included as `02_resource_estimate_reconstruction/inputs/ria_2026_text_conversion.txt` | Docket FNA-2026-0661 on regulations.gov |
| The 2019 RIA | Appendix A's coefficients are typed into `apply_2019_ria_equation.R` | Docket FNS-2018-0037, document FNS-2018-0037-0002 |

Where to put the QC files:

- Put the FY2017-2024 `.sav` files in `00_qc_analysis_file/qc_data/`.
- The reconstruction and state checks read the CSV files for FY2016, 2019, 2020 and 2023 as downloaded; they can be in
  any folder. For FY2020, use the full-year file (`qcfy2020_csv.zip`), not the two period files; the scripts keep its
  pre-pandemic months.
- `rebuild_usda_model_aug2009.R` reads `qc_pub_fy2009.dta` and `qc_pub_fy2016.dta` directly.
- `public_file_error_rates.R` reads `qc_data/` under `01_error_rates_and_cost_shares/snap_policy/`. Put the FY2017-2019
  and FY2022-2024 `.sav` files there. Put the FY2003-2016 `.dta` files either there or in a folder named by the
  environment variable `QC_PRE2017_DIR`.

The state BBCE policy tables (`bbce_income.csv`, `bbce_asset.csv`, `state_vehicle_rules.csv`) were compiled from USDA's BBCE
charts, the SNAP Policy Database of USDA's Economic Research Service, and state sources.
`01_error_rates_and_cost_shares/snap_policy/methods/reconstruction_fy2003_2024/tables/SOURCES.md` documents the monthly
BBCE table.

## Software

R 4.5.1 with data.table 1.17.8, dplyr 1.1.4, tidyr 1.3.1, haven 2.5.5 and here 1.0.2, plus bit64 (for the survey's 64-bit
household IDs) and usmap (for the numeric state codes in `bbce_rule_analysis.R`). The QC analysis file also needs ranger
0.17.0, yardstick 1.3.2, ggplot2 4.0.0 and scales 1.4.0. Reading the annual report PDFs needs pdftools 3.9.0. The August
2009 extract needs `awk`.

## Order to run

1. **QC analysis file.** Put the QC `.sav` files in `00_qc_analysis_file/qc_data/`. From `00_qc_analysis_file/`, run
   `Rscript 1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R`.
   It writes `all_years.rds`, `corrected.rds`, `final.rds` and `reg_model_data.rds` (237,557 cases, FY2017-2019 and
   FY2022-2024). The comment used the file built on November 9, 2026 (snap_qc commit 9d0ef22; sha256 beginning 08e0e825).
2. **Survey extracts.** From the repository root, run
   `Rscript 00_data_prep/sipp/sipp2020_extract.R pu2020.csv sipp_dec_2019.rds` and
   `Rscript 00_data_prep/sipp/usda_rb_extract.R pu2020.csv sipp_dec_2019.rds sipp_dec_2019_rb.rds`.
   For the August 2009 survey, cut the August 2009 core records from the wave 4 core file (RHCALMN and RHCALYR are in
   columns 26-31) with `awk 'substr($0,26,6)=="082009"' l08puw4.dat > core_aug2009.dat`, then run
   `Rscript 00_data_prep/sipp/usda_sipp2008_prep.R core_aug2009.dat l08puw1.sas p08putm4.dat p08putm4.sas sipp_aug_2009.rds`.
   You do not need to extract December 2022-2024: `bbce_rule_analysis.R` writes those extracts itself, as caches in
   `sipp_assets/data/`, the first time it runs.
3. **Survey model and caseload steps (Table C1, Appendix A Steps 1-3, the Part 3 table).** From `00_qc_analysis_file/`,
   run `Rscript ../01_error_rates_and_cost_shares/bbce_rule_analysis.R`. Then run
   `Rscript ../01_error_rates_and_cost_shares/caseload_effects_by_year_states.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares`
   and
   `Rscript ../01_error_rates_and_cost_shares/caseload_effects_by_year.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares/snap_policy/analyses/bbce_asset_errors/inputs`.
   For the shares of people, run `caseload_effects_by_year_people.R` with the same first three arguments and an output
   folder of its own.
4. **Resource errors in the QC annual reports, and overpayment rates.** From `01_error_rates_and_cost_shares/snap_policy/`,
   run:
   - `Rscript methods/qc_annual_reports/build_resource_error_shares.R`, only if the PDFs change (its tables are included);
   - `Rscript analyses/bbce_asset_errors/inputs/public_file_error_rates.R`, which needs the QC files in `qc_data/` (its
     outputs are included);
   - `Rscript analyses/bbce_asset_errors/bbce_asset_errors.R`.
5. **Asset-test errors (Table C1 asset row, Appendix A table).** From `01_error_rates_and_cost_shares/`, run
   `Rscript asset_test_errors.R`.
6. **Cost shares (Table C2 and the simulations).** From `00_qc_analysis_file/`, run
   `Rscript ../01_error_rates_and_cost_shares/cost_share_simulation/1_resample_caseload_effects.R ../01_error_rates_and_cost_shares/caseload_effects_by_year_states.R ../01_error_rates_and_cost_shares/bbce_rule_analysis.R sipp_assets reg_model_data.rds ../01_error_rates_and_cost_shares/cost_share_simulation 1000`.
   This draws 1,000 resamples and takes several hours. You can skip it: its output,
   `cost_share_simulation/caseload_draws.rds` (1.3 MB of draws, not microdata), is included. Then, from the repository
   root, run
   `Rscript 01_error_rates_and_cost_shares/cost_share_simulation/2_simulate_cost_share.R 01_error_rates_and_cost_shares/cost_share_simulation`
   (about two minutes). Finally, from `01_error_rates_and_cost_shares/`, run `Rscript cost_share_savings_vs_costs.R`.
7. **The reconstruction (Part 2, Appendix B).** Work from `02_resource_estimate_reconstruction/`, and first create two
   folders with `mkdir data usda`.
   - **December 2019 model.** Run each of `rebuild_usda_model_dec2019.R`, `nonreporter_share_reproduces_usda.R`,
     `assets_over_limit_table_c6.R`, `assets_all_households_table_c7.R`, `reconstruction_variants.R`,
     `reconstruction_weighting_variants.R` and `state_estimates_check.R` with the same eight arguments:
     `sipp_dec_2019_rb.rds inputs/state_vehicle_rules.csv usda_common.R qc_pub_fy2020.csv qc_pub_fy2023.csv qc_pub_fy2019.csv inputs/ria_2026_text_conversion.txt <bootstrap draws>`.
     Each takes seconds with 0 draws; the ranges in the comment used 200 to 1,000 draws.
   - **State-level check in the Limitations (correlation 0.81).** Run `state_estimates_check.R` with
     `inputs/state_vehicle_rules_viii8.csv` and `usda_common_vehicle_rules_viii8.R` in place of the second and third
     arguments.
   - **August 2009 survey.** Run
     `rebuild_usda_model_aug2009.R sipp_aug_2009.rds inputs/state_vehicle_rules.csv usda_common.R qc_pub_fy2009.dta qc_pub_fy2016.dta qc_pub_fy2023.csv inputs/bbce_income.csv inputs/bbce_asset.csv`
     twice: once as is, and once with the environment variable `ASSETDEF=guide2009` (the 2009 model's asset list). Then
     run `decompose_rise_4.1_to_11.5.R` with the eight arguments above.
   - **Survey undercount.** Run
     `build_sipp_units.R <folder with sipp_dec_2022.rds to sipp_dec_2024.rds> sipp_dec_2019.rds inputs/state_vehicle_rules.csv data/sipp_units.rds usda_common.R`,
     then `sipp_snap_undercount.R data/sipp_units.rds qc_pub_fy2019.csv`.
   - **Appendix B.** Run `apply_2019_ria_equation.R qc_pub_fy2016.csv qc_pub_fy2023.csv inputs/state_vehicle_rules.csv`.
8. **State checks (Part 3).** From the repository root, run
   `Rscript 03_state_checks/income_limits_2019_to_2024.R 00_qc_analysis_file/all_years.rds 00_qc_analysis_file/additional_data/bbce_income.csv 03_state_checks/outputs`
   (about 90 seconds) and
   `Rscript 03_state_checks/ria_state_table_check.R qc_pub_fy2023.csv qc_pub_fy2019.csv 02_resource_estimate_reconstruction/inputs/ria_2026_text_conversion.txt`.

Two steps take hours: the QC analysis-file build and the 1,000 resamples of step 6. The bootstrap draws of step 7 take
minutes to hours, depending on the number of draws. Everything else runs in seconds to a few minutes.

## Where each figure in the comment comes from

| In the comment | Figure | Script | Where the number is |
|---|---|---|---|
| Table C1, error rate now and the caseload rows | 6.81 (FY2023), 7.44 (FY2024) and 7.13 (pooled) percent; income and resource leavers; households QC finds over the income limits | `caseload_effects_by_year_states.R` | `removal_by_year_states_current_policy.csv` and `removal_pooled_fy2023_2024_states_current_policy.csv` in `01_error_rates_and_cost_shares/`, rows "BBCE states" (columns `now`, `leave_on_income`, `leave_on_assets`, `cliff`); by income test in `removal_pooled_fy2023_2024_tests_current_policy.csv` |
| Table C1, asset row; Appendix A table of approaches | In points, FY2023 and FY2024: Approach A +0.84 and +0.80; Approach B +0.88 and +0.90; midpoint +0.86 and +0.85 | `asset_test_errors.R` | `01_error_rates_and_cost_shares/outputs/asset_test_errors_output.txt` |
| Appendix A, Step 4 | 7.7 percent of error dollars; 1.05 points (0.72 to 1.62) in the nine asset-testing states | `bbce_asset_errors.R` | `results/tab_removal_asset_testing_states.csv`, row FY2022-2023 (`pooled_share`, `weighted_pp`) |
| Appendix A, why the midpoint | Elasticity 0.71 and others | `bbce_asset_errors.R` | `results/tab_removal_scaling_test.csv` |
| Table C2 | Ten states; $830 million a year | `2_simulate_cost_share.R` | `cost_share_simulation/2_output.txt`. Its first line checks the result against Table C2. |
| Part 1, simulations | At least three states in 99 percent of simulations; nine in the typical one; 88 percent with asset-test errors halved | `2_simulate_cost_share.R` | `cost_share_simulation/2_output.txt` and `simulation_results*.csv` |
| Part 1, savings against added cost in the ten states | $120 million against $740 million a year | `cost_share_savings_vs_costs.R` | `01_error_rates_and_cost_shares/outputs/cost_share_savings_vs_costs_output.txt`, last line |
| Part 1, footnote on overpayment rates | +0.05 points (standard error 0.54); 3.1 and 3.1; 9.8 and 10.0 percent | `bbce_asset_errors.R` with `public_file_error_rates.R` | `results/tab_removal_adoption_dollars.csv` (overpayment_rate, post_1_to_3); `results/tab_removal_ineligible_by_asset_test.csv` |
| Part 3 table | FY2023: income 8.2, assets 5.5, both 13.6 percent of households and 9.6 percent of benefits; FY2024: 6.8, 5.0, 11.8 and 8.3 | `caseload_effects_by_year.R` | `snap_policy/analyses/bbce_asset_errors/inputs/removal_by_year.csv`, rows "All states" (`income_leavers_households_pct`, `asset_leavers_households_pct`, `benefits_no_longer_issued_pct`); split by income test in `removal_by_year_tests.csv` |
| Table C3, rows 1 to 3; the footnote on the 58 percent share | 4.1, 7.2 and 11.5 percent; 57.7 percent | `nonreporter_share_reproduces_usda.R` | `02_resource_estimate_reconstruction/outputs/nonreporter_share_reproduces_usda_output.txt`, table "Applied to FY2023 QC" |
| Table C3, row 4, and its footnote | 12.9 percent; 66 percent; 7.9 million non-reporting households | `rebuild_usda_model_dec2019.R`, `nonreporter_share_reproduces_usda.R` | `outputs/rebuild_usda_model_dec2019_output.txt` (SUMMARY line); `outputs/nonreporter_share_reproduces_usda_output.txt`, line "Equation sample" |
| Tables C3 and C4, range for the share | 55 to 66 percent | `reconstruction_weighting_variants.R` (55 percent, nothing tuned), `rebuild_usda_model_dec2019.R` (66 percent) | `outputs/reconstruction_weighting_variants_output.txt`, row D1 |
| Table C4 note, sampling range | About 50 to 66 percent | `nonreporter_share_reproduces_usda.R` with 200 draws | The saved output is the run without draws; the comment's range (49.5 to 66.7) is from the 200-draw run |
| Table C4 note, net shortfall in survey households | 15.2 million survey households reporting SNAP against 18.8 million QC households, about 19 percent. A net count understates non-reporting; the comment's household rate of 23 percent is from Meyer, Mittag, and Goerge (2022). | `build_sipp_units.R`, `sipp_snap_undercount.R` | `outputs/sipp_snap_undercount_output.txt` |
| Part 2, about 2.7 million unreported participants | 11.78 million QC households in the equation's group times 23 percent | `nonreporter_share_reproduces_usda.R` | `outputs/nonreporter_share_reproduces_usda_output.txt`, line "QC, pre-pandemic FY2020"; the multiplication is in the text |
| Tables C6 and C7 | Medians, shares over the limit, 28.5 and 30.1 percent, 64 percent | `assets_over_limit_table_c6.R`, `assets_all_households_table_c7.R` | `outputs/assets_over_limit_table_c6_output.txt`; `outputs/assets_all_households_table_c7_output.txt` |
| Part 2, the rise from 4.1 to 11.5 percent | +4.7, +1.3, +0.7, +0.4 and +0.3 points | `rebuild_usda_model_aug2009.R` (both asset lists), `decompose_rise_4.1_to_11.5.R`, `nonreporter_share_reproduces_usda.R` | `outputs/rebuild_usda_model_aug2009_guide2009_output.txt` (52 percent gives 4.1 on FY2016 and 4.5 on FY2023); `outputs/decompose_rise_4.1_to_11.5_output.txt` (5.8, 10.8 and the split); 11.5 at 58 percent |
| Part 2, Limitations | Correlation 0.81 with the Department's state figures | `state_estimates_check.R` with the Table VIII.8 vehicle-rule files (`state_vehicle_rules_viii8.csv`, `usda_common_vehicle_rules_viii8.R`) | `outputs/state_estimates_check_viii8_output.txt`, row "+ vehicle rule + region" |
| Appendix B | 4.4 percent (4.4 to 5.8 across readings) | `apply_2019_ria_equation.R` | `outputs/apply_2019_ria_equation_output.txt` |
| Part 3, states that raised their limits; Summary, 9.1 and 4.8 percent | 3.9 to 12.2 percent; 4.6 points; 9.1 (FY2024) and 4.8 (FY2019) percent | `income_limits_2019_to_2024.R` | `03_state_checks/outputs/income_limits_2019_to_2024_output.txt`, first table (`over_all`) and the difference-in-differences block |
| Part 3, state table | Texas 18.7, Idaho 18.5, Nebraska 15.4, Indiana 12.4 percent | `ria_state_table_check.R` | `03_state_checks/outputs/ria_state_table_check_output.txt` |

## Methods in brief

These notes explain choices the scripts make. The comment's appendices give the full reasoning.

- **The QC analysis file.** The public QC files record what QC verified and the allotment the agency issued. They do not
  record the income and deductions the agency used. The build reconstructs those from the allotment and the error
  findings. It succeeds for 91 to 92 percent of households in each year. The file has no cases from Alaska, Hawaii, Guam
  or the Virgin Islands. Every caseload figure is measured on these cases, against their own error rate (6.81 percent in
  BBCE states in FY2023 and 7.44 percent in FY2024), not against the official rates.
- **What the public files leave out.** They omit two kinds of households: those QC found ineligible, and those whose
  overissuance equals their benefit. In both, the whole allotment counts in the official rate. Errors in applying an asset
  test are errors of this kind, so the public files cannot measure them. Appendix A Step 4 measures them instead on
  official rates from the QC annual reports. The difference between the official overpayment rate and the public-file
  rate measures overpayments of a whole allotment.
- **Income as the agency budgeted it.** The caseload scripts sort households by the agency's income figures, not QC's. A
  household the agency has under the federal income limits, but QC finds over them, stays on the caseload without BBCE,
  and its whole allotment counts as an error. A household over the limits on the agency's figures leaves, and its errors
  leave with it.
- **The survey model of resources** (Part A of `bbce_rule_analysis.R`). It is fit on households that reported SNAP in the
  SIPP for December 2022-2024 in BBCE states with no asset test. Its predictions are multiplied by a survey-error factor
  of 0.86 (range 0.67 to 1.00). The factor comes from survey households that reported SNAP and passed the income tests:
  1.35 percent of them appear over the limit in states that apply the federal limit, against 9.64 percent in BBCE states
  with no asset test, and 1 - 1.35 / 9.64 = 0.86. States with their own asset limit (Texas, Idaho and Indiana at $5,000,
  Nebraska at $25,000) lose only households between the federal limit and their own.
- **The reconstruction.** It follows the documentation of the Department's 2020 microsimulation model, MATH SIPP+, in
  attachments to FNS solicitation 12-3198-25-R-0002 on SAM.gov. The model selects participants from all households that
  look eligible, whether or not they reported SNAP, and adjusts them toward the QC caseload. The resource equation's
  variables are ours, because the Department has not published its own. The result is driven by the share of
  non-reporters in the sample the equation is fit on.

## What is not reproduced from scratch

- The 1,000 resamples behind the simulations and the bootstrap ranges (200 to 1,000 draws) were run once for the comment,
  and their outputs are included. Rerunning them takes hours.
- On a fresh copy of the repository, we reran the scripts that take seconds to minutes, and they reproduce the figures
  above: `apply_2019_ria_equation.R`, the reconstruction scripts without bootstrap draws, `sipp_snap_undercount.R`, both
  state checks, `bbce_asset_errors.R`, `public_file_error_rates.R`, `caseload_effects_by_year_states.R`,
  `asset_test_errors.R`, `cost_share_savings_vs_costs.R` and `2_simulate_cost_share.R` (from the included draws). The
  first stage of the QC analysis-file build reproduced `all_years.rds` exactly. We did not rerun the survey extracts in
  `00_data_prep/sipp/`, because the raw SIPP files were not on the test machine.
- Some included inputs were written by earlier runs and are used only for comparison. In
  `snap_policy/analyses/bbce_asset_errors/inputs/`, these are `caseload_steps_*.csv`, `removal_split_by_state.csv`,
  `removal_by_test.csv`, `removal_cliff_nature_dates.csv`, `removal_headline_by_version.csv` and
  `sipp_over_limit_by_state_rule.csv`.
- The state policy tables (BBCE income and asset limits, vehicle rules) were compiled by hand from the sources named
  above.

## Credits

Ben Molin wrote `bbce_rule_analysis.R`. The QC analysis-file build comes from the `snap_qc` project.

## License

The code in this repository is released under the Apache License 2.0; see `LICENSE`. The `snap_qc` code in
`00_qc_analysis_file/` is distributed under the same license.
