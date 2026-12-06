# Sources for the FY2003-FY2016 lookup tables

Every FY2003-FY2016 value in `tables/` traces to a document listed in one of
the files below. Each file was compiled on 2026-10-06 from the documents it
cites, records the page or table each value was read from, and says where a
value could not be sourced. Nothing in them is interpolated. Where one of
them refers to a `downloads/` folder or a local file name, that is a working
copy of the cited document and is not in this repository; the entry's URL is
the reference.

| what | file | main sources |
|---|---|---|
| Maximum allotments, standard deductions, shelter cap, minimum benefit, homeless shelter deduction, error threshold, Medicare Part B premium, October CPI | `federal_sources/sources.md` (values in the three CSVs beside it) | Appendix C of the annual "Characteristics of Food Stamp / SNAP Households" report (Mathematica for USDA FNS); FNS allotment tables and cost-of-living memoranda; Federal Register notices 64 FR 38287, 76 FR 67315 and 80 FR 53240 and FNS QC policy memos 14-03, 16-01 and 16-04 for the error threshold; CMS Trustees Reports; BLS series CUUR0000SA0 |
| State heating/cooling utility standards | `sua_sources/sources.md`, `sua_sources/coverage.md` (values in `state_hcsua_long.csv`; the reading used in `state_hcsua_wide_candidates.csv`) | The table of state utility allowances in the annual "Technical Documentation for the Fiscal Year X SNAP QC Database and the QC Minimodel" (Mathematica for USDA FNS), FY2004-FY2019; FNS charts of state utility allowances and state documents for FY2003 |
| Standard medical deductions | `smd_sources/sources.md` (values in `smd_events.csv`; the grid used in `smd_grid_end_of_fy.csv`) | Table F.4 of the same technical documentation, FY2007 on; state manuals for Texas and New Hampshire, which began earlier |
| How the public files' coding and definitions differ by year | `qc_documentation/coding_differences.md`, `qc_documentation/sources.md` | The technical documentation for each year FY2003-FY2017; FNS Handbook 310 and the FNS-380-1 instructions |
| State categorical-eligibility policy and the policy panel | `downloads/` (not tracked; `make_tables.R` downloads it) | USDA Economic Research Service, SNAP Policy Database, monthly, January 1996-December 2020, updated 2/29/2024, https://www.ers.usda.gov/data-products/snap-policy-data-sets |

The technical documentation and the public files for every year are posted at
https://snapqcdata.net/datafiles.

## How the sourced values were checked

- **Federal parameters.** Allotments, standard deductions and the shelter cap
  were each read in two documents per year, which agree on every value.
  `make_tables.R` then compares them with the case files' own fields
  (`checks/federal_tables_vs_case_files.csv`): the recorded maximum allotment,
  shelter cap and minimum benefit equal the table in 100% of rows in every
  year, the standard deduction in 100% of rows except FY2003 (99.25%).
- **Utility standards.** The reading of the technical documentation table
  that reproduces `additional_data/state_sua.csv` in 147 of 147 state-years
  (FY2017-2019) is applied to FY2004-2016. An estimate from the case files
  alone equals the published value in 645 of the 668 state-years that have
  one (`checks/sua_published_vs_case_files_fy2003_2016.csv`;
  `state_sua_fy2003_2016_long.csv` lists both values for every state-year).
- **Standard medical deductions.** An estimate from the cases each file
  flags as in a medical-deduction demonstration equals the published value in
  572 of 572 state-years (`smd_fy2003_2016_long.csv`).
- **Error threshold, Medicare premium, CPI.** These cannot be checked
  against the case files. The threshold was read independently in the
  Federal Register and FNS memos and in each year's technical documentation;
  the two readings agree.

## Values that rest on the case files, not on a published source

- Utility standard, FY2003, 14 states (only a chart row carried from an
  earlier date was found, or two sources conflict): Alabama, Colorado,
  Connecticut, Florida, Illinois, Louisiana, Mississippi, Montana, Nebraska,
  Rhode Island, South Carolina, South Dakota, Utah, Vermont.
- Utility standard, 4 state-years where the technical documentation prints
  two values without dates: Iowa FY2006, Montana FY2007, Maine FY2008,
  Massachusetts FY2008.
- Standard medical deduction, FY2003-FY2006, for states other than Texas and
  New Hampshire: no source lists the demonstration states before FY2007. The
  case files show no other state with one in those years.
- Illinois's standard-deduction offset in FY2016 ($7), read from the files'
  recorded standard deduction, which sits $7 under the federal table from
  FY2016 on.
- The months of Illinois's earlier reductions. The amounts are published:
  the QC technical documentation gives $4 for FY2011 (program start June 1,
  2011), FY2012 and FY2013, $7 for FY2014, and for FY2015 $4 from October
  2014 to February 2015 and $7 from March to September 2015 (PDF pages, as
  listed in `smd_sources/sources.md`: FY2011 pp. 48-49, FY2012 pp. 47-49,
  FY2013 pp. 48-49, FY2014 pp. 41-42, FY2015 Table III.4 p. 38). The
  certified benefits in the case files fit $4 from the July 2011
  sample month through February 2015, FY2014 included, and $7 from March
  2015 (`standard_deduction_offset_month_segments.csv` beside this file
  quotes both; `checks/standard_deduction_offset_illinois_by_month.csv`).
  Where the two differ (June 2011, FY2014) the table follows the case
  files.

## State BBCE limits by month

`bbce_sources/sources.md`: the ERS SNAP Policy Database through September
2020, and the QC technical documentation for FY2020 to FY2024 for the ten
changes from October 2020 to September 2024.
