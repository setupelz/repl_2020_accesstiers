# Check: rebuild the shipped de-identified village files from the Dataverse deposit.
# Not run by run_all.R. Usage, from the repository root:
#   Rscript Code/checks/rebuild_deidentified_village_files.R
# Reads: vill2014.dta and vill2018.dta, downloaded from doi:10.7910/DVN/JXP0YF
#        (files 3992831, 3992828) into a temporary folder and md5-checked.
# Writes: Data/raw/vill2014_deidentified.dta, Data/raw/vill2018_deidentified.dta.
# Removes names below district level, hamlet names, GPS, interviewer and
# supervisor fields, free-text answers, the interview start time and the KoBo
# instance id. The analysis reads none of these; Code/load_analysis_data.R joins
# on state, division and district names and on the village code, which are kept.
# Value labels are kept. Prints whether every kept column reads back identical.
library(readstata13)

drop_cols <- function(n) {
  fixed <- c("v_q4_subdistrict_name", "v_q5_village_name",
             "v_q100_interviewer_id", "v_q101_interviewer_name", "v_q102_supervisor_name",
             "v_q005_latitude", "v_q005_longitude", "v_q005_altitude", "v_q005_accuracy",
             "v_instanceID", "v_comments", "v_q104_start_time")
  hamlets <- grep("^v_q21_2_elec_hab[0-9]+$", n, value = TRUE)
  free_text <- grep("_other$|_other_specify$|^v_q38_5_other_elec_s$", n, value = TRUE)
  intersect(n, c(fixed, hamlets, free_text))
}

deposit <- data.frame(
  name = c("vill2014.dta", "vill2018.dta"),
  id   = c(3992831, 3992828),
  md5  = c("5c4020113c0e3975432cdd6608a7890a", "e2afc7b37ab885bea7c040e64c4d0e32"),
  stringsAsFactors = FALSE
)
tmp <- tempfile("vill_")
dir.create(tmp)
options(timeout = max(600, getOption("timeout")))
dir.create(here::here("Data", "raw"), recursive = TRUE, showWarnings = FALSE)
for (i in seq_len(nrow(deposit))) {
  f <- deposit$name[i]
  src <- file.path(tmp, f)
  utils::download.file(sprintf("https://dataverse.harvard.edu/api/access/datafile/%d?format=original",
                               deposit$id[i]), src, mode = "wb", quiet = TRUE)
  stopifnot(unname(tools::md5sum(src)) == deposit$md5[i])
  out <- here::here("Data", "raw", sub("\\.dta$", "_deidentified.dta", f))
  # read as Code/load_analysis_data.R does, so factors carry the value labels into the new file
  d <- read.dta13(src, nonint.factors = TRUE, generate.factors = TRUE)
  drop <- drop_cols(names(d))
  # free-text patterns can also match numeric count columns; drop only text ones
  numeric_other <- drop[grepl("_other", drop) & !vapply(d[drop], is.character, logical(1))]
  drop <- setdiff(drop, numeric_other)
  v2 <- as.data.frame(d[setdiff(names(d), drop)])
  # drop the per-column attributes of the full file; save.dta13 rebuilds them
  for (a in c("formats", "types", "val.labels", "var.labels", "label.table",
              "expansion.fields", "orig.dim", "datalabel", "time.stamp", "byteorder", "version"))
    attr(v2, a) <- NULL
  save.dta13(v2, out)
  cat(f, ": dropped", length(drop), "of", ncol(d), "columns:", paste(drop, collapse = ", "), "\n")

  # Check: every kept column reads back identical under Code/load_analysis_data.R's read options
  a <- read.dta13(src, nonint.factors = TRUE, generate.factors = TRUE)
  b <- read.dta13(out, nonint.factors = TRUE, generate.factors = TRUE)
  same <- vapply(names(b), function(k) identical(a[[k]], b[[k]]), logical(1))
  cat("  rows", nrow(a), nrow(b), "| kept columns identical:", sum(same), "of", length(same), "\n")
  if (!all(same)) cat("  differing:", paste(names(b)[!same], collapse = ", "), "\n")
}
unlink(tmp, recursive = TRUE)
