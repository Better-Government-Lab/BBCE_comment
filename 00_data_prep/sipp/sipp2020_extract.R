# Extracts the December 2019 records (MONTHCODE 12) and the variables the reconstruction uses from the 2020 SIPP panel file.
# Usage: Rscript 00_data_prep/sipp/sipp2020_extract.R pu2020.csv sipp_dec_2019.rds
# Reads: pu2020.csv (Census Bureau, 2020 SIPP public use file).
# Writes: sipp_dec_2019.rds; prints record counts.
suppressMessages(library(data.table))
a <- commandArgs(TRUE)
need <- strsplit("SSUID EVEH1OWNER1 EVEH1OWNER2 EVEH1OWNER3 EVEH2OWNER1 EVEH2OWNER2 EVEH2OWNER3 EVEH3OWNER1 EVEH3OWNER2 EVEH3OWNER3 EVEH1USE EVEH2USE EVEH3USE PNUM ESSRSN2YN MONTHCODE WPFINWGT ERESIDENCEID RIN_UNIV RMESR RENROLL ESNAP_OWN RSNAP_MNYN RSNAP_CFLG RTANF_MNYN RSSI_MNYN TEHC_ST TSSCAMT TVEH1DEBTVAL TVEH2DEBTVAL TVEH3DEBTVAL TANNVAL TOINVVAL TVEH1VAL TVEH2VAL TVEH3VAL TVEH_NUM TAGE_EHC TSSSAMT TSNAP_AMT TPEARN TVAL_BANK TVAL_STMF TVAL_BOND TEQ_RE THVAL_VEH THVAL_RMU TPTOTINC SPANEL SWAVE ERELRPE ERACE EORIGIN EEDUC ETENURE RFPOV RHPOV TFTOTINC THTOTINC THVAL_BANK TVAL_RET TVAL_OTH TEQ_BUS TVAL_HOME TEQ_HOME TVAL_VEH TEQ_VEH TDEBT_VEH TNETWORTH THNETWORTH TVAL_AST TVAL_RENT TEQ_RENT TJSCHKVAL TJOCHKVAL TVAL_ESAV TIRAKEOVAL TTHR401VAL TLIFE_CVAL TINC_BANK TINC_STMF TINC_BOND TINC_AST RHNUMPER RFAMNUM ESEX EMS TVEH1_YEAR TVEH2_YEAR TVEH3_YEAR", " ")[[1]]
hdr <- names(fread(a[1], sep = "|", nrows = 0))
cat("missing:", setdiff(need, hdr), "\n")
x <- fread(a[1], sep = "|", select = intersect(need, hdr), showProgress = FALSE)
cat("rows all months:", nrow(x), "\n")
x <- x[MONTHCODE == 12]
saveRDS(x, a[2])
cat("December rows:", nrow(x), " in-universe with weight:", x[RIN_UNIV == 1 & WPFINWGT > 0, .N], "\n")
print(x[RIN_UNIV == 1 & WPFINWGT > 0, .(persons = .N, wt_millions = sum(WPFINWGT) / 1e6, snap = sum(RSNAP_MNYN == 1, na.rm = TRUE), snap_wt_m = sum(WPFINWGT[RSNAP_MNYN %in% 1]) / 1e6), by = .(SPANEL, SWAVE)])
