# Step 0: download the pooled household file from the Harvard Dataverse deposit
# doi:10.7910/DVN/JXP0YF (CC0 1.0) and check its md5 sum; a file already present
# with the right md5 is skipped.
# Writes: Data/raw/poolweights_dec31.dta (95 MB, too large for the repository).
# The village surveys and travel times are shipped in Data/raw/ (no names or
# coordinates).

files <- data.frame(
  name = c("poolweights_dec31.dta"),
  id   = c(3992829),
  # .dta files are ingested by Dataverse as .tab; ?format=original returns the deposited .dta
  original = c(TRUE),
  md5  = c("528cee9b026eb6636ebd64105c97dd86"),
  stringsAsFactors = FALSE
)

dir.create(here::here("Data", "raw"), recursive = TRUE, showWarnings = FALSE)
options(timeout = max(600, getOption("timeout")))

for (i in seq_len(nrow(files))) {
  dest <- here::here("Data", "raw", files$name[i])
  if (file.exists(dest) && unname(tools::md5sum(dest)) == files$md5[i]) {
    message("ok (present): ", files$name[i])
    next
  }
  url <- sprintf("https://dataverse.harvard.edu/api/access/datafile/%d%s",
                 files$id[i], if (files$original[i]) "?format=original" else "")
  message("downloading: ", files$name[i])
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  got <- unname(tools::md5sum(dest))
  if (got != files$md5[i]) {
    stop(sprintf("md5 mismatch for %s: got %s, expected %s", files$name[i], got, files$md5[i]))
  }
  message("ok (downloaded): ", files$name[i])
}
