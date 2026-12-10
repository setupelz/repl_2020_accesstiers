# Regenerate every code-based table and figure of Pelz & Urpelainen (2020),
# Energy Policy 145, 111782.
# Usage, from the repository root:  Rscript run_all.R
# Reads: Data/raw/ (Step 0 downloads poolweights_dec31.dta, about 100 MB, on the first run).
# Writes: Manuscript/Figures/*.png and Manuscript/Tables/*.tex (see README.md).
# Runtime about 8 minutes.

if (!nzchar(Sys.getenv("RENV_PROJECT"))) {
  stop("renv is not active: run from the repository root so .Rprofile loads renv, ",
       "after renv::restore() (see README.md).")
}
cat("R:", R.version.string, "\n")

steps <- c(
  "Code/00_download_inputs.R",            # Data/raw/poolweights_dec31.dta from Dataverse
  "Code/01_make_descriptive_figures.R",   # Figs. 1 to 3
  "Code/02_estimate_models_make_tables.R" # Tables 4 and 6, Figs. 4 and 5, SI
)
for (s in steps) {
  t0 <- Sys.time()
  cat("\n== ", s, "\n", sep = "")
  source(here::here(s), echo = FALSE)
  cat("elapsed:", format(Sys.time() - t0), "\n")
}
pk <- c("fixest", "survey", "srvyr", "margins", "stargazer", "ggplot2", "dplyr")
print(sapply(pk, function(p) as.character(packageVersion(p))))
