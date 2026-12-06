# Reads the SNAP Quality Control annual reports and the payment error rate
# sheets published by USDA and writes, by state and fiscal year:
#   - the share of variances that fall under the program factor "resources"
#     (bank accounts, vehicles, other assets), among all errors, overpayments
#     and underpayments;
#   - the official overpayment, underpayment and payment error rates;
#   - the product of the two, in percentage points of the error rate;
#   - the state's broad-based categorical eligibility (BBCE) status that year.
#
# Inputs (see sources.csv and download_reports.R):
#   additional_data/qc_annual_reports/snap_qc_annual_report_fyYYYY.pdf
#   additional_data/qc_payment_error_rates/snap_per_fyYYYY.pdf
#   methods/reconstruction_fy2003_2024/tables/bbce_limits_by_state_month.csv
#   additional_data/bbce_asset.csv                    (BBCE in Guam and the Virgin Islands; a check)
#   additional_data/snap_state_options_all_years.csv  (a check)
#   additional_data/state_data.csv
#
#   Rscript methods/qc_annual_reports/build_resource_error_shares.R
#
# Outputs: tables/ and checks/ beside this script. README.md describes them.

suppressMessages({library(dplyr); library(tidyr); library(pdftools)})
HERE_DIR <- "methods/qc_annual_reports"
stopifnot(normalizePath(here::here()) == normalizePath(getwd()))
TAB <- file.path(HERE_DIR, "tables"); dir.create(TAB, showWarnings = FALSE)
CHK <- file.path(HERE_DIR, "checks"); dir.create(CHK, showWarnings = FALSE)
AR_DIR <- "additional_data/qc_annual_reports"
PER_DIR <- "additional_data/qc_payment_error_rates"
wr <- function(x, f) utils::write.csv(x, f, row.names = FALSE, na = "")
# tables/ are written without quotes, as the other tables in this repository are
wr_tab <- function(x, f) {
  stopifnot(!any(vapply(x, function(v) is.character(v) && any(grepl(",", v)), logical(1))))
  utils::write.csv(x, file.path(TAB, f), row.names = FALSE, na = "", quote = FALSE)
}

fy_of <- function(f) as.integer(sub(".*fy([0-9]{4})\\.pdf$", "\\1", f))
ar_files <- sort(list.files(AR_DIR, pattern = "^snap_qc_annual_report_fy[0-9]{4}\\.pdf$", full.names = TRUE))
per_files <- sort(list.files(PER_DIR, pattern = "^snap_per_fy[0-9]{4}\\.pdf$", full.names = TRUE))
stopifnot(length(ar_files) > 0, length(per_files) > 0)

# ---- states -----------------------------------------------------------------
states <- utils::read.csv("additional_data/state_data.csv", fileEncoding = "UTF-8-BOM")
stopifnot(nrow(states) == 53, !anyDuplicated(states$state))
US_LABELS <- c("U S AVERAGE", "US AVERAGE", "TOTAL", "U S TOTAL", "NATIONAL", "UNITED STATES")

# A row label as printed -> the state name in state_data.csv, "US" for the
# national row, NA for anything else. Footnote marks ("a/", "2/") are dropped.
state_of <- function(label) {
  s <- gsub("(^| )[A-Za-z0-9]{1,2}/", " ", label)
  s <- toupper(gsub("[^A-Za-z ]", " ", s))
  s <- gsub("\\s+", " ", trimws(s))
  s <- sub("^(NO|N) (CAROLINA|DAKOTA)$", "NORTH \\2", s)
  s <- sub("^(SO|S) (CAROLINA|DAKOTA)$", "SOUTH \\2", s)
  s <- sub("^(DIST OF COL|DIST OF COLUMBIA|D C|DC)$", "DISTRICT OF COLUMBIA", s)
  out <- states$state[match(s, toupper(states$state))]
  out[s %in% US_LABELS] <- "US"
  out
}

# ---- reading a table off a page ---------------------------------------------
# pdf_data() gives each word with its position. Words are grouped into rows by
# their vertical position; within a row the words before the first number are
# the label and the numbers after it are the values.
NUM <- "^[0-9]{1,3}(\\.[0-9]{1,2})?$"
page_rows <- function(words, tol = 4) {
  words <- words[order(words$y, words$x), ]
  row <- cumsum(c(1, diff(words$y) > tol))
  lapply(split(words, row), function(r) {
    r <- r[order(r$x), ]
    i <- 1
    while (i < nrow(r)) {   # a number printed as two words: "4" ".92"
      gap <- r$x[i + 1] - (r$x[i] + r$width[i])
      if (grepl("^[0-9]+$", r$text[i]) && grepl("^\\.[0-9]+$", r$text[i + 1]) && gap <= 2) {
        r$text[i] <- paste0(r$text[i], r$text[i + 1])
        r$width[i] <- r$x[i + 1] + r$width[i + 1] - r$x[i]
        r <- r[-(i + 1), ]
      } else i <- i + 1
    }
    val <- sub("^\\*", "", sub("%$", "", r$text))   # "*6.76", "12.5%"
    isnum <- grepl(NUM, val)
    first <- if (any(isnum)) min(which(isnum)) else nrow(r) + 1
    keep <- isnum & seq_along(isnum) >= first
    list(label = paste(r$text[seq_len(first - 1)], collapse = " "),
         nums = as.numeric(val[keep]), decimal = grepl("\\.", val[keep]),
         text = paste(r$text, collapse = " "), y = min(r$y))
  })
}

# Rows of a page that carry n values and a state (or national) label. A row
# with n + 1 numbers whose first or last has no decimal point, while the rest
# do, carries a footnote number; that number is dropped. Every other row with numbers is
# returned in `skipped` so that nothing is lost without being seen.
read_table <- function(words, n) {
  rs <- page_rows(words)
  rs <- lapply(rs, function(r) {
    k <- length(r$nums)
    if (k == n + 1 && !r$decimal[1] && all(r$decimal[-1])) r$nums <- r$nums[-1]
    else if (k == n + 1 && !r$decimal[k] && all(r$decimal[-k])) r$nums <- r$nums[-k]
    r
  })
  hit <- vapply(rs, function(r) length(r$nums) == n, logical(1))
  out <- data.frame(label = vapply(rs[hit], function(r) r$label, ""), stringsAsFactors = FALSE)
  out$state <- state_of(out$label)
  out <- cbind(out, do.call(rbind, lapply(rs[hit], function(r) r$nums)))
  names(out)[-(1:2)] <- paste0("v", seq_len(n))
  rownames(out) <- NULL
  other <- rs[!hit & vapply(rs, function(r) length(r$nums) >= 2, logical(1))]
  list(rows = out, skipped = vapply(other, function(r) r$text, ""), all_rows = rs)
}

# The 53 jurisdictions and the national row, each once. `complete = FALSE`
# allows a state to be absent (a table with a blank cell in that state's row).
check_complete <- function(tb, what, complete = TRUE) {
  skipped <- tb$skipped; tb <- tb$rows
  fail <- function(...) stop(what, ": ", ..., if (length(skipped)) paste0("; rows with numbers that were not read: ", paste(skipped, collapse = " | ")), call. = FALSE)
  if (anyNA(tb$state)) fail("unrecognised row label(s): ", paste(tb$label[is.na(tb$state)], collapse = " | "))
  if (anyDuplicated(tb$state)) fail("a state appears twice: ", paste(tb$state[duplicated(tb$state)], collapse = ", "))
  miss <- setdiff(c(states$state, "US"), tb$state)
  if (complete && length(miss)) fail("missing ", paste(miss, collapse = ", "))
  invisible(TRUE)
}

# x position of the first word on the page equal to each of `w`, in order
header_x <- function(words, w) vapply(w, function(k) {
  h <- words[toupper(words$text) == k, ]; if (!nrow(h)) NA_real_ else h$x[order(h$y, h$x)][1] }, 0)

read_log <- list(); skipped_log <- list()
note <- function(file, table, page, tb) {
  read_log[[length(read_log) + 1]] <<- data.frame(file = basename(file), table = table, page = page, rows = nrow(tb$rows))
  if (length(tb$skipped)) skipped_log[[length(skipped_log) + 1]] <<-
    data.frame(file = basename(file), table = table, page = page, row_not_read = tb$skipped)
}

# ---- 1. program-factor tables in the annual reports --------------------------
FACTORS <- c("nonfinancial", "resources", "income", "deductions", "other")
factor_tabs <- list(); ar_rates <- list(); case_rates <- list()
for (f in ar_files) {
  fy <- fy_of(f); txt <- pdf_text(f); dat <- pdf_data(f)

  pg <- which(grepl("DISTRIBUTION\\s+OF\\s+VARIANCES", txt) & grepl("PROGRAM\\s+FACTOR", txt) &
                grepl("U\\.S\\.\\s+Average", txt) & grepl("Wyoming", txt))
  if (length(pg) != 3) stop(basename(f), ": expected 3 program-factor tables, found ", length(pg))
  seen <- character(0)
  for (p in pg) {
    title <- regmatches(txt[p], regexpr("(?s)TABLE\\s+1[1-4]:.*?STATE", txt[p], perl = TRUE))
    stopifnot(length(title) == 1)
    type <- if (grepl("UNDERPAYMENT", title)) "under" else if (grepl("OVERPAYMENT", title)) "over" else
      if (grepl("ALL\\s+ERROR", title)) "all" else stop(basename(f), " p", p, ": cannot tell the error type from: ", title)
    hx <- header_x(dat[[p]], c("NON-FINANCIAL", "RESOURCE", "INCOME", "DEDUCTIONS", "OTHER"))
    if (anyNA(hx) || is.unsorted(hx, strictly = TRUE)) stop(basename(f), " p", p, ": column headers not in the expected order")
    tb <- read_table(dat[[p]], 5); note(f, paste0("program factors, ", type), p, tb)
    check_complete(tb, sprintf("%s p%d", basename(f), p))
    r <- tb$rows; names(r)[3:7] <- FACTORS
    factor_tabs[[length(factor_tabs) + 1]] <- cbind(fiscal_year = fy, error_type = type, r[, c("state", FACTORS)])
    seen <- c(seen, type)
  }
  stopifnot(setequal(seen, c("all", "over", "under")), length(seen) == 3)

  # state-reported and official dollar error rates
  p <- which(grepl("STATE\\s+REPORTED\\s+AND\\s+OFFICIAL\\s+DOLLAR\\s+ERROR\\s+RATES", txt) & grepl("Wyoming", txt))
  stopifnot(length(p) == 1)
  # capitals: the column headers, not the footnotes; the lowest six: not the table title
  h <- dat[[p]][dat[[p]]$text %in% c("REPORTED", "OFFICIAL"), ]
  h <- h[order(-h$y), ][seq_len(min(6, nrow(h))), ]
  h <- h[order(h$x), ]
  if (!identical(h$text, rep(c("REPORTED", "OFFICIAL"), 3))) stop(basename(f), " p", p, ": REPORTED/OFFICIAL headers not as expected")
  tb <- read_table(dat[[p]], 6); note(f, "reported and official dollar error rates", p, tb)
  check_complete(tb, sprintf("%s p%d", basename(f), p))
  r <- tb$rows
  ar_rates[[length(ar_rates) + 1]] <- data.frame(
    fiscal_year = fy, state = r$state,
    reported_overpayment_rate = r$v1, reported_underpayment_rate = r$v3, reported_payment_error_rate = r$v5,
    overpayment_rate = r$v2, underpayment_rate = r$v4, payment_error_rate = r$v6)

  # reported case error rates (share of cases with an error), used only in
  # the weighting test. A state with no underpayment case in its sample has a
  # blank cell and is left out of the test.
  p <- which(grepl("TABLE\\s+[0-9]+:\\s+ACTIVE\\s+CASE\\s+ERROR\\s+RATES", txt) & grepl("Wyoming", txt))
  stopifnot(length(p) == 1)
  tb <- read_table(dat[[p]], 3); note(f, "active case error rates", p, tb)
  check_complete(tb, sprintf("%s p%d", basename(f), p), complete = FALSE)
  case_rates[[length(case_rates) + 1]] <- data.frame(fiscal_year = fy, state = tb$rows$state,
                                                    case_over = tb$rows$v1, case_under = tb$rows$v2)
}
fac <- bind_rows(factor_tabs); ar_rates <- bind_rows(ar_rates); case_rates <- bind_rows(case_rates)

# Each row is a distribution: the five shares sum to 100. A few state-years
# are printed as five zeros (no variance of that type in the sample); those
# shares are undefined and are set to missing.
fac$row_sum <- rowSums(fac[, FACTORS])
zero_rows <- fac[fac$row_sum == 0, c("fiscal_year", "error_type", "state")]
if (any(abs(fac$row_sum - 100) > 0.06 & fac$row_sum != 0)) {
  print(fac[abs(fac$row_sum - 100) > 0.06 & fac$row_sum != 0, ]); stop("program-factor shares do not sum to 100")
}
wr(zero_rows, file.path(CHK, "share_rows_printed_as_all_zero.csv"))
fac[fac$row_sum == 0, FACTORS] <- NA
fac$row_sum <- NULL

# ---- 2. official error rates from the payment error rate sheets ---------------
per <- list()
for (f in per_files) {
  fy <- fy_of(f); dat <- pdf_data(f); stopifnot(length(dat) == 1)
  h <- header_x(dat[[1]], c("OVER", "UNDER"))
  hp <- dat[[1]][toupper(dat[[1]]$text) == "PAYMENT", ]
  # column order: over, under, payment error rate (the last "Payment" header word is the rightmost)
  if (anyNA(h) || !(h[1] < h[2] && max(hp$x) > h[2])) stop(basename(f), ": column headers not in the expected order")
  tb <- read_table(dat[[1]], 3); note(f, "payment error rates", 1, tb)
  r <- tb$rows
  if (anyNA(r$state)) stop(basename(f), ": unrecognised row label(s): ", paste(r$label[is.na(r$state)], collapse = " | "))
  stopifnot(!anyDuplicated(r$state))
  per[[length(per) + 1]] <- data.frame(fiscal_year = fy, state = r$state, overpayment_rate = r$v1,
                                       underpayment_rate = r$v2, payment_error_rate = r$v3)
}
per <- bind_rows(per)
per_n <- per %>% filter(state != "US") %>% count(fiscal_year, name = "states")
# every sheet covers the 53 jurisdictions except FY2015, which lists only the
# states whose data FNS judged reliable that year
stopifnot(all(per_n$states[per_n$fiscal_year != 2015] == 53))

# ---- checks on the error rates -------------------------------------------------
# (a) overpayment + underpayment against the printed total
comp <- bind_rows(cbind(source = "payment error rate sheet", per),
                  cbind(source = "annual report", ar_rates[, names(per)])) %>%
  mutate(over_plus_under = round(overpayment_rate + underpayment_rate, 2),
         difference = round(payment_error_rate - over_plus_under, 2)) %>%
  filter(abs(difference) > 0.011)
wr(comp, file.path(CHK, "error_rate_total_vs_components.csv"))

# (b) the sheet against the annual report of the same year
both <- inner_join(per, ar_rates[, names(per)], by = c("fiscal_year", "state"), suffix = c("_sheet", "_report"))
d <- function(a, b) round(a - b, 2)
both <- both %>% mutate(d_over = d(overpayment_rate_sheet, overpayment_rate_report),
                        d_under = d(underpayment_rate_sheet, underpayment_rate_report),
                        d_total = d(payment_error_rate_sheet, payment_error_rate_report))
wr(both %>% group_by(fiscal_year) %>%
     summarise(rows_compared = n(), rows_differing = sum(d_over != 0 | d_under != 0 | d_total != 0),
               largest_difference = max(abs(c(d_over, d_under, d_total))), .groups = "drop"),
   file.path(CHK, "error_rates_sheet_vs_annual_report_by_year.csv"))
wr(both %>% filter(d_over != 0 | d_under != 0 | d_total != 0), file.path(CHK, "error_rates_sheet_vs_annual_report_rows.csv"))

# ---- 3. what the shares are shares of -------------------------------------------
# The reports do not say in one consistent place whether a share is a share of
# variances counted or of error dollars. It can be read off the tables: the
# all-errors distribution of a state must be a weighted average of its
# overpayment and underpayment distributions, all = w*over + (1-w)*under. The
# weight w that fits best is compared with the overpayment share of
# state-reported error dollars and with the overpayment share of error cases.
wide <- fac %>% pivot_wider(names_from = error_type, values_from = all_of(FACTORS))
bt <- wide %>% filter(state != "US") %>%
  inner_join(ar_rates, by = c("fiscal_year", "state")) %>% inner_join(case_rates, by = c("fiscal_year", "state"))
A <- as.matrix(bt[, paste0(FACTORS, "_all")]); O <- as.matrix(bt[, paste0(FACTORS, "_over")]); U <- as.matrix(bt[, paste0(FACTORS, "_under")])
bt$w <- rowSums((A - U) * (O - U)) / rowSums((O - U)^2)
bt$fit_rmse <- sqrt(rowMeans((A - (bt$w * O + (1 - bt$w) * U))^2))
bt$w_dollars <- bt$reported_overpayment_rate / (bt$reported_overpayment_rate + bt$reported_underpayment_rate)
bt$w_cases <- bt$case_over / (bt$case_over + bt$case_under)
basis <- bt %>% filter(is.finite(w)) %>% group_by(fiscal_year) %>%
  summarise(states = n(),
            median_fit_rmse_pct_points = round(median(fit_rmse), 3),
            mean_abs_gap_to_dollar_weight = round(mean(abs(w - w_dollars)), 4),
            mean_abs_gap_to_case_weight = round(mean(abs(w - w_cases)), 4), .groups = "drop") %>%
  mutate(share_basis = case_when(
    median_fit_rmse_pct_points > 0.05 ~ "undetermined",
    mean_abs_gap_to_dollar_weight < 0.02 & mean_abs_gap_to_dollar_weight < mean_abs_gap_to_case_weight ~ "error_dollars",
    mean_abs_gap_to_case_weight < 0.03 & mean_abs_gap_to_case_weight < mean_abs_gap_to_dollar_weight ~ "variance_count",
    TRUE ~ "undetermined"))
wr(basis, file.path(CHK, "share_basis_test_by_year.csv"))

# ---- 4. BBCE by state and fiscal year --------------------------------------------
bb <- utils::read.csv("methods/reconstruction_fy2003_2024/tables/bbce_limits_by_state_month.csv")
bb$fiscal_year <- bb$yearmonth %/% 100 + (bb$yearmonth %% 100 >= 10)
bbfy <- bb %>% group_by(state = state_name, fiscal_year) %>%
  summarise(months = n(), bbce_months = sum(bbce == 1),
            bbce_no_asset_test_months = sum(bbce == 1 & bbce_asset == 1),
            raised = sum(bbce == 1 & bbce_asset == 0),
            bbce_asset_limit = { v <- bbce_a_amt[bbce == 1 & bbce_asset == 0]; if (length(v)) 1000 * v[length(v)] else NA_real_ },
            .groups = "drop") %>%
  filter(months == 12) %>%
  mutate(bbce_asset_test = case_when(bbce_months == 0 ~ "federal", bbce_no_asset_test_months == 12 ~ "none",
                                     raised == 12 ~ "raised", TRUE ~ "mixed")) %>%
  select(state, fiscal_year, bbce_months, bbce_no_asset_test_months, bbce_asset_test, bbce_asset_limit) %>%
  mutate(bbce_source = "bbce_limits_by_state_month")
stopifnot(all(bbfy$state %in% states$state))

# The monthly table has the 50 states and the District of Columbia. Guam and
# the Virgin Islands are taken from additional_data/bbce_asset.csv, which is
# by fiscal year: the BBCE asset limit in dollars, 0 = BBCE with no asset
# test, blank = no BBCE. It does not give months. A year with BBCE that
# follows a year with BBCE is counted as twelve months; the first year with
# BBCE is left empty, because the month of adoption is not in the file.
ba <- utils::read.csv("additional_data/bbce_asset.csv", fileEncoding = "UTF-8-BOM", check.names = FALSE) %>%
  pivot_longer(-state_name, names_to = "fiscal_year", values_to = "limit") %>%
  mutate(fiscal_year = as.integer(fiscal_year)) %>% rename(state = state_name)
stopifnot(setequal(ba$state, states$state))
terr <- ba %>% filter(state %in% setdiff(states$state, bbfy$state)) %>% arrange(state, fiscal_year) %>%
  group_by(state) %>% mutate(prev_bbce = lag(!is.na(limit))) %>% ungroup() %>%
  filter(!is.na(prev_bbce), is.na(limit) | prev_bbce) %>%      # drops 1996 (no year before it) and each first year of BBCE
  transmute(state, fiscal_year,
            bbce_months = ifelse(is.na(limit), 0L, 12L),
            bbce_no_asset_test_months = ifelse(!is.na(limit) & limit == 0, 12L, 0L),
            bbce_asset_test = case_when(is.na(limit) ~ "federal", limit == 0 ~ "none", TRUE ~ "raised"),
            bbce_asset_limit = ifelse(!is.na(limit) & limit > 0, limit, NA_real_),
            bbce_source = "bbce_asset_csv")
stopifnot(setequal(terr$state, c("Guam", "Virgin Islands")))
bbfy <- bind_rows(bbfy, terr)

# Two checks of the BBCE status against the tables copied from snap_qc.
# (a) bbce_asset.csv, by fiscal year: BBCE in any month here <=> a value there.
chk_a <- bbfy %>% filter(bbce_source == "bbce_limits_by_state_month") %>% inner_join(ba, by = c("state", "fiscal_year")) %>%
  filter((bbce_months > 0) != !is.na(limit)) %>%
  select(state, fiscal_year, bbce_months, bbce_asset_test, bbce_asset_csv_limit = limit)
wr(chk_a, file.path(CHK, "bbce_status_vs_bbce_asset_csv.csv"))
# (b) the State Options Reports: each edition gives BBCE as of October 1 of
# the year before its publication year, compared here with that month.
sor <- utils::read.csv("additional_data/snap_state_options_all_years.csv", fileEncoding = "UTF-8-BOM")[, c("Year", "State", "BBCE")]
sor$sor_bbce <- c(yes = 1L, bbce = 1L, no = 0L, "no bbce" = 0L)[tolower(trimws(sor$BBCE))]
stopifnot(!anyNA(sor$sor_bbce), all(sor$State %in% states$state))
chk_b <- sor %>% mutate(yearmonth = (Year - 1L) * 100L + 10L) %>%
  left_join(bb[, c("state_name", "yearmonth", "bbce")], by = c("State" = "state_name", "yearmonth")) %>%
  transmute(edition_year = Year, options_as_of = yearmonth, state = State, state_options_report_bbce = sor_bbce, monthly_table_bbce = bbce)
wr(chk_b %>% group_by(edition_year, options_as_of) %>%
     summarise(jurisdictions = n(), in_monthly_table = sum(!is.na(monthly_table_bbce)),
               agree = sum(state_options_report_bbce == monthly_table_bbce, na.rm = TRUE),
               disagree = paste(state[which(state_options_report_bbce != monthly_table_bbce)], collapse = "; "), .groups = "drop"),
   file.path(CHK, "bbce_status_vs_state_options_reports.csv"))

# ---- 5. the tables ------------------------------------------------------------------
# Official rates: the payment error rate sheet where one is posted, otherwise
# the annual report of that year (FY2002).
rates <- bind_rows(cbind(per, error_rate_source = "payment_error_rate_sheet"),
                   ar_rates %>% anti_join(per, by = c("fiscal_year", "state")) %>%
                     filter(!fiscal_year %in% per$fiscal_year) %>%
                     select(all_of(names(per))) %>% mutate(error_rate_source = "annual_report_table_3"))
res <- fac %>% select(fiscal_year, state, error_type, resources) %>%
  pivot_wider(names_from = error_type, values_from = resources, names_prefix = "resource_share_")
years <- sort(union(rates$fiscal_year, res$fiscal_year))
grid <- expand.grid(state = c(states$state, "US"), fiscal_year = years, stringsAsFactors = FALSE)
out <- grid %>% left_join(rates, by = c("fiscal_year", "state")) %>% left_join(res, by = c("fiscal_year", "state")) %>%
  left_join(basis[, c("fiscal_year", "share_basis")], by = "fiscal_year") %>%
  mutate(resource_pp_all = round(resource_share_all * payment_error_rate / 100, 3),
         resource_pp_over = round(resource_share_over * overpayment_rate / 100, 3),
         resource_pp_under = round(resource_share_under * underpayment_rate / 100, 3)) %>%
  left_join(bbfy, by = c("fiscal_year", "state")) %>%
  left_join(states, by = "state") %>%
  select(fiscal_year, state, fips, payment_error_rate, overpayment_rate, underpayment_rate, error_rate_source,
         resource_share_all, resource_share_over, resource_share_under, share_basis,
         resource_pp_all, resource_pp_over, resource_pp_under,
         bbce_months, bbce_no_asset_test_months, bbce_asset_test, bbce_asset_limit, bbce_source) %>%
  arrange(fiscal_year, state)

st_out <- out %>% filter(state != "US")
us_out <- out %>% filter(state == "US") %>% select(-state, -fips, -starts_with("bbce"))
stopifnot(nrow(st_out) == 53 * length(years), !anyDuplicated(st_out[, c("fiscal_year", "state")]))
wr_tab(st_out, "resource_error_shares_by_state_fy.csv")
wr_tab(us_out, "resource_error_shares_us_by_fy.csv")
wr_tab(fac %>% left_join(states, by = "state") %>% mutate(state = ifelse(state == "US", "U.S. Average", state)) %>%
         select(fiscal_year, state, fips, error_type, all_of(FACTORS)) %>% arrange(fiscal_year, error_type, is.na(fips), state),
       "program_factor_shares_by_state_fy.csv")

wr(bind_rows(read_log), file.path(CHK, "tables_read_by_file.csv"))
wr(if (length(skipped_log)) bind_rows(skipped_log) else data.frame(file = character(0)), file.path(CHK, "rows_with_numbers_not_read.csv"))

# coverage by year
cov <- st_out %>% group_by(fiscal_year) %>%
  summarise(states_with_error_rate = sum(!is.na(payment_error_rate)), states_with_resource_share = sum(!is.na(resource_share_all)),
            share_basis = first(share_basis), states_with_bbce_status = sum(!is.na(bbce_months)), .groups = "drop")
wr(cov, file.path(CHK, "coverage_by_year.csv"))
print(as.data.frame(cov), row.names = FALSE)
cat("\nshare basis test\n"); print(as.data.frame(basis), row.names = FALSE)
cat("\nrows with numbers that were not read as data:", if (length(skipped_log)) nrow(bind_rows(skipped_log)) else 0, "\n")
cat("error-rate rows where the total differs from over + under:", nrow(comp), "\n")
cat("sheet vs annual report rows differing:", sum(both$d_over != 0 | both$d_under != 0 | both$d_total != 0), "of", nrow(both), "\n")
cat("share rows printed as all zero:", nrow(zero_rows), "\n")
