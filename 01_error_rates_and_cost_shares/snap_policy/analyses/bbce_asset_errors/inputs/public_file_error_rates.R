# Error rates computed from the public QC case files, by state and fiscal year, and overpayment dollars by program factor.
# bbce_asset_errors.R uses them to split the official overpayment rate into whole-allotment overpayments and the rest (the
# Part 1 footnote on overpayment rates).
# Usage: cd 01_error_rates_and_cost_shares/snap_policy; Rscript analyses/bbce_asset_errors/inputs/public_file_error_rates.R
# Reads: qc_data/ in this folder: qc_pub_fy2017.sav to fy2019.sav and fy2022.sav to fy2024.sav, and qc_pub_fy2003.dta to
#   fy2016.dta there or in the folder named by the environment variable QC_PRE2017_DIR; methods/reconstruction_fy2003_2024/
#   tables/year_data.csv (error tolerances); methods/qc_annual_reports/tables/resource_error_shares_by_state_fy.csv (state codes).
# Writes: analyses/bbce_asset_errors/inputs/public_file_error_rates_by_state_fy.csv and public_file_overpayments_by_factor.csv.
#   Both are included, so bbce_asset_errors.R runs without the QC files.
# Note: the public file leaves out households found ineligible and households whose overissuance equals their benefit (QC
#   technical documentation, FY2003, p. 18); the official rate counts their whole allotment. So the official overpayment rate
#   less the public-file rate is the part that comes from whole-allotment errors, and the two underpayment rates should agree.
#   Benefits are RAWBEN, errors AMTERR, weights FYWGT; STATUS 2 is an overissuance and 3 an underissuance. An error counts when
#   it is over the tolerance in force (in FY2009, $25 through March and $50 from April; QC technical documentation, FY2009, p. 3).
suppressMessages(library(dplyr))
stopifnot(normalizePath(here::here()) == normalizePath(getwd()))
QC_DIR <- "qc_data"; PRE <- Sys.getenv("QC_PRE2017_DIR", QC_DIR)
thr <- utils::read.csv("methods/reconstruction_fy2003_2024/tables/year_data.csv")
fips <- utils::read.csv("methods/qc_annual_reports/tables/resource_error_shares_by_state_fy.csv") %>% distinct(state, fips)
YEARS <- c(2003:2019, 2022:2024)
V <- c("state", "yrmonth", "status", "amterr", "rawben", "fywgt")

one <- function(fy) {
  f <- if (fy <= 2016) file.path(PRE, sprintf("qc_pub_fy%d.dta", fy)) else file.path(QC_DIR, sprintf("qc_pub_fy%d.sav", fy))
  x <- if (fy <= 2016) haven::read_dta(f, col_select = dplyr::any_of(c(V, toupper(V)))) else
    haven::read_sav(f, col_select = dplyr::any_of(c(V, toupper(V))))
  x <- as.data.frame(lapply(haven::zap_labels(x), as.numeric)); names(x) <- tolower(names(x))
  stopifnot(all(V %in% names(x)), all(x$status %in% 1:3), !anyNA(x[, c("state", "rawben", "fywgt")]))
  t0 <- thr$error_threshold[thr$year == fy]; stopifnot(length(t0) == 1)
  x$tol <- if (fy == 2009) ifelse(x$yrmonth <= 200903, 25, 50) else t0
  x$err <- ifelse(!is.na(x$amterr) & x$amterr > x$tol, x$amterr, 0)
  x %>% group_by(fips = state) %>%
    summarise(fiscal_year = fy, cases = n(), benefits_millions = round(sum(fywgt * rawben) * 12 / 1e6, 1),
              public_over = round(100 * sum(fywgt * err * (status == 2)) / sum(fywgt * rawben), 3),
              public_under = round(100 * sum(fywgt * err * (status == 3)) / sum(fywgt * rawben), 3),
              # an error amount on a record coded as correct: counted in neither rate
              public_unclassified = round(100 * sum(fywgt * err * (status == 1)) / sum(fywgt * rawben), 3), .groups = "drop")
}
out <- bind_rows(lapply(YEARS, one)) %>% inner_join(fips, by = "fips") %>%
  mutate(public_error_rate = round(public_over + public_under, 3)) %>%
  select(fiscal_year, state, fips, cases, benefits_millions, public_error_rate, public_over, public_under, public_unclassified) %>%
  arrange(fiscal_year, state)
stopifnot(!anyDuplicated(out[, c("fiscal_year", "state")]))
utils::write.csv(out, "analyses/bbce_asset_errors/inputs/public_file_error_rates_by_state_fy.csv", row.names = FALSE, na = "")
print(out %>% group_by(fiscal_year) %>%
        summarise(states = n(), cases = sum(cases), benefits_billions = round(sum(benefits_millions) / 1e3, 1),
                  over = round(weighted.mean(public_over, benefits_millions), 2), under = round(weighted.mean(public_under, benefits_millions), 2),
                  unclassified = round(weighted.mean(public_unclassified, benefits_millions), 3)), n = Inf)

# ---- Overpayment dollars on the public file by program factor, FY2022 and FY2023 ----------
# Writes inputs/public_file_overpayments_by_factor.csv. The annual reports divide each
# state's overpayment dollars among five program factors, counting all error cases and, in
# these two years, assigning a case's dollars to the first variance coded. The same division
# of the public file covers only the cases that keep part of their allotment. The analysis
# takes the difference: overpayments of a whole allotment, by cause.
# Program factor of an element code: 100s non-financial; 200s resources; 321, 323 and
# 361-366 deductions; the other 300s income; 500s and above other.
factor_of <- function(e) ifelse(is.na(e), "none_coded", ifelse(e < 200, "nonfinancial", ifelse(e < 300, "resources",
  ifelse(e %in% c(321, 323) | (e >= 361 & e <= 366), "deductions", ifelse(e < 500, "income", "other")))))
FAC <- c("nonfinancial", "resources", "income", "deductions", "other", "none_coded")
byf <- bind_rows(lapply(2022:2023, function(fy) {
  x <- haven::read_sav(file.path(QC_DIR, sprintf("qc_pub_fy%d.sav", fy)), col_select = c("STATE", "FYWGT", "STATUS", "AMTERR", "RAWBEN", "ELEMENT1"))
  x <- as.data.frame(lapply(haven::zap_labels(x), as.numeric)); t0 <- thr$error_threshold[thr$year == fy]
  x$err <- ifelse(x$STATUS == 2 & !is.na(x$AMTERR) & x$AMTERR > t0, x$AMTERR, 0); x$fac <- factor(factor_of(x$ELEMENT1), FAC)
  ben <- tapply(x$FYWGT * x$RAWBEN, x$STATE, sum)
  m <- 100 * tapply(x$FYWGT * x$err, list(x$STATE, x$fac), sum) / as.numeric(ben); m[is.na(m)] <- 0
  data.frame(fiscal_year = fy, fips = as.numeric(rownames(m)), round(m, 4), check.names = FALSE)
})) %>% inner_join(fips, by = "fips") %>% select(fiscal_year, state, fips, all_of(FAC)) %>% arrange(fiscal_year, state)
stopifnot(nrow(byf) == 106, max(abs(rowSums(byf[, FAC]) - out$public_over[match(paste(byf$fiscal_year, byf$state), paste(out$fiscal_year, out$state))])) < 0.01)
utils::write.csv(byf, "analyses/bbce_asset_errors/inputs/public_file_overpayments_by_factor.csv", row.names = FALSE)
cat("\npublic-file overpayments by program factor, mean over states (points):\n"); print(round(colMeans(byf[, FAC]), 3))
