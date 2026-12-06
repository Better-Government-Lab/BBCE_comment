# Adds the variables the model rebuild needs (shelter, medical, child care, child support, family pointers) to the December
# 2019 extract.
# Usage: Rscript 00_data_prep/sipp/usda_rb_extract.R pu2020.csv sipp_dec_2019.rds sipp_dec_2019_rb.rds
# Reads: pu2020.csv and sipp_dec_2019.rds (from sipp2020_extract.R).
# Writes: sipp_dec_2019_rb.rds, the survey file every reconstruction script in 02_resource_estimate_reconstruction/ starts from.
suppressMessages(library(data.table))
a <- commandArgs(TRUE)
add <- c("TRENTMORT", "TUTILS", "EUTILITIES", "EENERGY_ASST", "TMDPAY", "THIPAYC", "TPAYWK", "TAMOUNTPAID", "RFAMREF", "EPNSPOUSE", "EPNCOHAB",
         "EPNPAR1", "EPNPAR2", "EEDFTPT", "TMWKHRS", "ECITIZEN", "TYRENTRY", "TOTCMDPAY", "THIPAYS", "ESSPARTBKNOW", "TSSPARTCAMT", "TSSPARTDAMT", "ESSSMNYN")
x <- fread(a[1], sep = "|", select = c("SSUID", "PNUM", "MONTHCODE", add), showProgress = FALSE)[MONTHCODE == 12][, MONTHCODE := NULL]
b <- as.data.table(readRDS(a[2]))
key <- function(d) paste(if (inherits(d$SSUID, "integer64")) bit64::as.character.integer64(d$SSUID) else as.character(d$SSUID), d$PNUM)
x[, k := key(x)]; b[, k := key(b)]
b <- merge(b, x[, c("k", add), with = FALSE], by = "k", all.x = TRUE)[, k := NULL]
saveRDS(b, a[3]); cat("rows:", nrow(b), " matched rent non-missing:", b[!is.na(TRENTMORT), .N], "\n")
print(b[RIN_UNIV == 1 & WPFINWGT > 0, lapply(.SD, function(z) round(mean(!is.na(z) & z > 0), 3)), .SDcols = c("TRENTMORT", "TUTILS", "TMDPAY", "THIPAYC", "TPAYWK", "TAMOUNTPAID", "EPNSPOUSE", "EPNCOHAB", "EPNPAR1")])
