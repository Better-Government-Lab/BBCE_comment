# Builds an August 2009 person file from the 2008 SIPP panel, wave 4: the core file and topical module 4, which holds assets,
# vehicles, shelter and care costs, and medical spending. The 2019 RIA's resource equation was fit on August 2009 SIPP data.
# Usage: Rscript 00_data_prep/sipp/usda_sipp2008_prep.R <core_aug2009.dat> <l08puw1.sas> <p08putm4.dat> <p08putm4.sas> <sipp_aug_2009.rds>
# Reads: from www2.census.gov/programs-surveys/sipp/data/datasets/2008/: w4/l08puw4.zip, w4/p08putm4.zip, l08puw1.sas,
#   p08putm4.sas (and w4/p08tm4d.txt for reference). core_aug2009.dat is the wave 4 core file cut to August 2009 (RHCALMN 08
#   and RHCALYR 2009, columns 26-31): awk 'substr($0,26,6)=="082009"' l08puw4.dat > core_aug2009.dat
# Writes: sipp_aug_2009.rds, read by 02_resource_estimate_reconstruction/rebuild_usda_model_aug2009.R.
suppressPackageStartupMessages(library(data.table))
a <- commandArgs(TRUE)
lay <- function(f) { x <- readLines(f); m <- regmatches(x, regexec("^\\s*([A-Z0-9_]+)\\s+(\\$\\s*)?([0-9]+)\\s*-\\s*([0-9]+)", x)); m <- m[lengths(m) == 5]
  data.table(var = vapply(m, `[`, "", 2), chr = nzchar(trimws(vapply(m, `[`, "", 3))), s = as.integer(vapply(m, `[`, "", 4)), e = as.integer(vapply(m, `[`, "", 5))) }
grab <- function(lines, L, vars) { miss <- setdiff(vars, L$var); if (length(miss)) stop("not in layout: ", paste(miss, collapse = " "))
  out <- lapply(vars, function(v) { r <- L[var == v][1]; z <- trimws(substr(lines, r$s, r$e)); if (r$chr) z else suppressWarnings(as.numeric(z)) }); setNames(as.data.table(out), vars) }
CORE <- c("SSUID", "SHHADID", "EPPPNUM", "SROTATON", "SREFMON", "RHCALMN", "RHCALYR", "TFIPSST", "WPFINWGT", "WHFNWGT", "TAGE", "ESEX", "ERRP", "EMS", "EPNSPOUS", "EPNMOM", "EPNDAD", "EPNGUARD",
          "EHREFPER", "RFID", "EFREFPER", "EFNP", "EPPINTVW", "EPOPSTAT", "ECITIZEN", "EDISABL", "EDISPREV", "RMESR", "RENROLL", "EENLEVEL", "EHRSALL", "TPTOTINC", "TPEARN", "TPPRPINC", "TPTRNINC",
          "RCUTYP01", "RCUTYP03", "RCUTYP04", "RCUTYP20", "RCUTYP21", "RCUTYP27", "RCUOWN27", "THFDSTP", "ER01A", "ER01K", "ER03A", "ER03K", "ER04", "ER20", "ER27",
          "T01AMTA", "T01AMTK", "T03AMTA", "T03AMTK", "T04AMT", "T20AMT", "T27AMT", "TMTHRNT", "EUTILYN", "EEGYAST", "ERESNSS1", "ERESNSS2")
TM <- c("SSUID", "EPPPNUM", "TIAJTA", "TIAITA", "TALJCHA", "TALICHA", "TIMJA", "TIMIA", "TALSBV", "TSMJV", "TSMIV", "TSMJMAV", "TSMIMAV", "TOAEQ", "THOMEAMT", "TUTILS", "TCARECST", "EPAYCARE",
        "TMDPAY", "THIPAY", "EAUTOOWN", "EAUTONUM", "TCARVAL1", "TCARVAL2", "TCARVAL3", "TA1AMT", "TA2AMT", "TA3AMT", "EA1USE", "EA2USE", "EA3USE",
        "EA1OWN1", "EA1OWN2", "EA2OWN1", "EA2OWN2", "EA3OWN1", "EA3OWN2", "THHINTBK", "THHINTOT", "RHHSTK", "THHOTAST", "THHVEHCL", "THHIRA", "THHTHRIF")
core <- grab(readLines(a[1]), lay(a[2]), CORE)
tm <- grab(readLines(a[3]), lay(a[4]), TM)
for (d in list(core, tm)) d[, `:=`(SSUID = as.character(SSUID), EPPPNUM = as.integer(EPPPNUM))]
stopifnot(!anyDuplicated(core[, .(SSUID, EPPPNUM)]), !anyDuplicated(tm[, .(SSUID, EPPPNUM)]))
p <- merge(core, tm, by = c("SSUID", "EPPPNUM"), all.x = TRUE)
cat(sprintf("August 2009 person records: %d (weighted %.1fM); matched to topical module 4: %d.\n", nrow(p), p[, sum(WPFINWGT)] / 1e6, p[!is.na(TUTILS), .N]))
saveRDS(p, a[5])
