# Resource errors in the SNAP QC annual reports

This folder builds a state-by-fiscal-year table of two things USDA
publishes: the share of Quality Control variances that concern household
resources (bank accounts, vehicles and other assets), and the official
payment error rate. The purpose is to measure how much of a state's error
rate comes from resource errors, and to compare states with and without
broad-based categorical eligibility (BBCE).

Every share and every error rate here is read from a published PDF. The QC
case files are not used.

## Sources

| what | where | years |
|---|---|---|
| SNAP QC annual reports | https://www.fna.usda.gov/snap/qc/annual-reports | FY2002-2014, 2019, 2022, 2023 (16 reports) |
| Payment error rate sheets | https://www.fna.usda.gov/snap/qc/per | FY2003-2015, 2017-2019, 2022-2025 (20 sheets) |

Those are all the files the two pages listed on November 14, 2026. USDA
posts no annual report for FY2015-2018, 2020, 2021 or 2024, and no error
rates for FY2016, 2020 or 2021. `sources.csv` lists each file with its URL
and md5. The PDFs are in `additional_data/qc_annual_reports/` and
`additional_data/qc_payment_error_rates/`.

## Running

From the repository root, with R and the packages `pdftools`, `dplyr`,
`tidyr` and `here`:

```
Rscript methods/qc_annual_reports/download_reports.R              # fetches any PDF in sources.csv not on disk
Rscript methods/qc_annual_reports/build_resource_error_shares.R   # writes tables/ and checks/
```

Nothing outside the repository is read: the PDFs, the BBCE tables and the
state list are all tracked. The outputs in `tables/` and `checks/` are
tracked too, and a rerun reproduces them exactly. This was checked on a
fresh clone with R 4.5.1, pdftools 3.9.0 (poppler 26.01.0), dplyr 1.1.4 and
tidyr 1.3.1.

The one part that could differ on another machine is the PDF reader. A
different poppler version may place words a point or two differently. The
build does not fail silently in that case: it stops if any table is missing
a state, has its columns out of order or has shares that do not sum to 100.
If it stops, the message names the file, the page and the rows it could not
read; the row grouping tolerance is the `tol` argument of `page_rows()`.

To add a year when USDA posts a new report or sheet: add a line to
`sources.csv` (the md5 can be filled in after the download), run
`download_reports.R`, then the build. The build picks up every PDF in the
two folders by its file name. A new report layout may need the table
patterns near the top of section 1 of the build extended.

## Tables

`tables/resource_error_shares_by_state_fy.csv` has one row per state and
fiscal year: 53 jurisdictions (50 states, the District of Columbia, Guam
and the Virgin Islands) in 21 fiscal years, 1,113 rows. A value the sources
do not give is left empty.

| column | meaning |
|---|---|
| `fiscal_year`, `state`, `fips` | |
| `payment_error_rate`, `overpayment_rate`, `underpayment_rate` | official rates, percent of benefits issued |
| `error_rate_source` | `payment_error_rate_sheet`, or `annual_report_table_3` for FY2002, which has no sheet |
| `resource_share_all`, `resource_share_over`, `resource_share_under` | percent of variances under the program factor "resources", among all errors, overpayments and underpayments |
| `share_basis` | what the share is a share of that year: `variance_count`, `error_dollars` or `undetermined` (below) |
| `resource_pp_all`, `resource_pp_over`, `resource_pp_under` | share x the matching official rate / 100: percentage points of the error rate |
| `bbce_months` | months of the fiscal year with BBCE in effect |
| `bbce_no_asset_test_months` | months with BBCE and no asset test |
| `bbce_asset_test` | `federal` (no BBCE all year), `none` (BBCE without an asset test all year), `raised` (BBCE with a higher asset limit all year), `mixed` (changed during the year) |
| `bbce_asset_limit` | the dollar limit in the last month it was `raised` |
| `bbce_source` | `bbce_limits_by_state_month` or `bbce_asset_csv` |

The BBCE columns do not come from the PDFs. For the 50 states and the
District of Columbia they are summed from
`methods/reconstruction_fy2003_2024/tables/bbce_limits_by_state_month.csv`,
which runs through September 2024, so FY2025 is empty.

That table does not have Guam or the Virgin Islands. Their status comes
from `additional_data/bbce_asset.csv`, a snap_qc table by fiscal year (the
BBCE asset limit in dollars; 0 = no asset test; blank = no BBCE). It shows
no BBCE in Guam through FY2014 and in the Virgin Islands through FY2012,
and BBCE without an asset test after that. It does not give months. A year
with BBCE that follows a year with BBCE is counted as twelve months. The
first year with BBCE (Guam FY2015, Virgin Islands FY2013) is left empty,
because the month of adoption is not in the file.

The status was checked two ways. `bbce_asset.csv` agrees with the monthly
table in every state and fiscal year, FY1997-2024, on whether BBCE was in
effect at any point in the year. The State Options Reports
(`additional_data/snap_state_options_all_years.csv`) give BBCE as of
October 1 of 2015, 2016, 2017, 2022 and 2023; the monthly table agrees with
them for all 51 jurisdictions at each date except Vermont in October 2015,
which the report panel has as no BBCE. The reports for October 2022 and
October 2023 list the same nine states without BBCE as this table does in
FY2022 and FY2023: Alaska, Arkansas, Kansas, Mississippi, Missouri, South
Dakota, Tennessee, Utah and Wyoming.

`tables/resource_error_shares_us_by_fy.csv` holds the national row of each
source with the same columns.

`tables/program_factor_shares_by_state_fy.csv` holds the full published
distribution: for each state, year and error type (`all`, `over`, `under`),
the percent of variances under each of the five program factors
(non-financial, resources, income, deductions, other).

## Where the numbers are in the reports

The resource share is the RESOURCE column of "Distribution of Variances by
Program Factor": Tables 11, 12 and 13 in the FY2002-2014 reports and Tables
12, 13 and 14 in the FY2019, 2022 and 2023 reports, one table each for all
errors, overpayments and underpayments. The reports define resources as "a
household's liquid or non-liquid assets. These include Bank Accounts or Cash
on Hand, Nonrecurring Lump Sum Payments, Personal Property, Real Property,
and Vehicles." Only variances in cases with a dollar error are counted.

The annual reports also print official rates ("State Reported and Official
Dollar Error Rates", Table 3). The build uses them for FY2002 and compares
them with the sheets in the other years.

## What the share is a share of

The reports changed the weighting and do not say so in one place. The
FY2002-2014 reports say that "all variances cited in the case are
included." The FY2019-2023 reports say that error dollars are assigned to
the first variance coded.

The tables themselves settle it. A state's all-errors distribution has to
be a weighted average of its overpayment and underpayment distributions.
The build solves for the weight on overpayments in each state and compares
it with two candidates: the overpayment share of the state's reported error
dollars, and the overpayment share of its error cases
(`checks/share_basis_test_by_year.csv`).

| years | fit of the weighted average | mean gap to the dollar weight | mean gap to the case weight | `share_basis` |
|---|---|---|---|---|
| FY2002-2014 | within 0.003 points | 0.058 to 0.092 | 0.013 to 0.019 | `variance_count` |
| FY2019 | off by 2.1 points | 0.221 | 0.235 | `undetermined` |
| FY2022, 2023 | within 0.003 points | 0.003, 0.002 | 0.063, 0.076 | `error_dollars` |

So through FY2014 the share is the percent of variances counted, and in
FY2022 and FY2023 it is the percent of state-reported error dollars.

This matters for the percentage-point columns. In FY2022 and FY2023,
`resource_pp_all` is the part of the error rate attributed to resources, on
the assumption that the official rate divides among factors as the
state-reported error dollars do. USDA builds its own tables that way: in
the FY2023 report, each state's agency and client dollar error rates (Table
16) equal the agency and client shares of variances (Table 15) times the
official rate. Through FY2014 the product is an approximation. It is exact
only if a resource variance carries the same dollars as the average
variance. A resource error usually makes the household ineligible, so the
whole allotment is in error, and the product probably understates the
resource contribution in those years.

## Problems in the sources

**FY2019.** The three FY2019 tables do not agree with one another. Twenty-two
states have a resource share above zero among all errors; six do among
overpayments. Alaska is 13.58 percent among all errors and 0.00 in both the
overpayment and the underpayment table. The national figures are 1.89, 0.08
and 0.34. The all-errors figures are in line with other years. Use
`resource_share_all` for FY2019 and not the other two.

**Rows printed as zeros.** Four underpayment rows are printed as zero in all
five columns: Louisiana FY2012, Virginia FY2013, Virginia and Washington
FY2014. The same reports show a blank underpayment case error rate for
Virginia and Washington. A distribution over no variances is undefined, so
these shares are left empty (`checks/share_rows_printed_as_all_zero.csv`).

**FY2015.** The sheet lists 11 jurisdictions. The other 42 are empty.

**Sheets against annual reports.** The two sources agree on 802 of 810
state-year rows in the 15 years that have both
(`checks/error_rates_sheet_vs_annual_report_rows.csv`). Four of the eight
differences are 0.01. The other four:

| | sheet (over, under, total) | annual report | |
|---|---|---|---|
| Florida FY2003 | 5.50, 2.50, 7.93 | 5.50, 2.43, 7.93 | the sheet's parts do not sum to its total; the report's do |
| Mississippi FY2007 | 2.24, 0.42, 2.66 | 2.02, 0.98, 2.66 | the report's parts do not sum to its total |
| Illinois FY2008 | 3.39, 0.91, 4.30 | 3.39, 0.91, 4.42 | the report's total is not the sum of its parts |
| New Hampshire FY2014 | 3.97, 0.85, 4.81 | 3.89, 0.83, 4.72 | both consistent; the sheet is dated later |

The table carries the sheet's values as published, including Florida's
underpayment rate of 2.50.

**Assigned rates.** The official FY2005 rates for Louisiana and Mississippi
and the FY2006 rates for Louisiana were assigned by USDA after Hurricane
Katrina, according to the reports' footnotes.

## How the PDFs are read

`pdftools::pdf_data()` gives each word on a page with its position. The
build groups words into rows by vertical position, takes the words before
the first number as the state name and the numbers after it as the values.
It then requires, for every table:

- the column headers in the expected left-to-right order;
- the 53 jurisdictions and the national row, each once (the FY2015 sheet
  excepted);
- the five program-factor shares to sum to 100 within 0.06.

The build stops if any of these fails. All 48 program-factor tables, 16
official-rate tables and 20 sheets pass.

## Checks

| file | what it shows |
|---|---|
| `coverage_by_year.csv` | states with an error rate, a resource share and a BBCE status, by year |
| `share_basis_test_by_year.csv` | the weighting test above |
| `tables_read_by_file.csv` | each table read, its page and its row count |
| `rows_with_numbers_not_read.csv` | rows with numbers that were not taken as data: three case-error-rate rows with a blank cell, used only in the weighting test |
| `error_rate_total_vs_components.csv` | rows whose total differs from overpayment + underpayment by more than 0.01 |
| `error_rates_sheet_vs_annual_report_by_year.csv`, `..._rows.csv` | the sheets compared with the annual reports |
| `share_rows_printed_as_all_zero.csv` | the four rows set to missing |
| `bbce_status_vs_bbce_asset_csv.csv` | state-years where the monthly BBCE table and `bbce_asset.csv` disagree on whether BBCE was in effect: none |
| `bbce_status_vs_state_options_reports.csv` | the monthly BBCE table against each State Options Report edition |

The sheets for FY2015, 2017, 2018, 2024 and 2025 have no annual report to
be compared with. For them the only check is that overpayment plus
underpayment equals the total within 0.01 in every row, which holds.
