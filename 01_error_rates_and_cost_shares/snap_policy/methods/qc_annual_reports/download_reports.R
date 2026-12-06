# Downloads the PDFs listed in sources.csv that are not already on disk:
# the SNAP QC annual reports (https://www.fna.usda.gov/snap/qc/annual-reports)
# and the payment error rate sheets (https://www.fna.usda.gov/snap/qc/per).
#
#   Rscript methods/qc_annual_reports/download_reports.R
#
# The site answers 403 to a client that does not send a browser user agent,
# so one is sent. A file already on disk is left alone. After a download the
# file's md5 is compared with the one recorded in sources.csv; a difference
# means USDA has replaced the file since it was first retrieved.

HERE_DIR <- "methods/qc_annual_reports"
stopifnot(normalizePath(here::here()) == normalizePath(getwd()))
src <- utils::read.csv(file.path(HERE_DIR, "sources.csv"), stringsAsFactors = FALSE)
UA <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0 Safari/537.36"

for (i in seq_len(nrow(src))) {
  f <- src$local_file[i]
  if (file.exists(f)) next
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  utils::download.file(src$url[i], f, mode = "wb", quiet = TRUE, method = "libcurl", headers = c("User-Agent" = UA))
  if (!identical(readBin(f, "raw", 5), charToRaw("%PDF-"))) { file.remove(f); stop("not a PDF: ", src$url[i]) }
  same <- unname(tools::md5sum(f)) == src$md5[i]
  cat(sprintf("%-70s %s\n", f, if (same) "downloaded" else "downloaded; DIFFERS from the file recorded in sources.csv"))
  Sys.sleep(1)
}
have <- file.exists(src$local_file)
cat(sum(have), "of", nrow(src), "files on disk\n")
