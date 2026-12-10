# Check: rebuild Data/raw/timetocity.csv (village code, travel time to the nearest
# city, no village coordinates) from the public raster. Not run by run_all.R.
# Usage, from the repository root:  Rscript Code/checks/rebuild_timetocity.R
# Uses sf and terra (both in renv.lock).
#
# The travel time is the 2015 accessibility-to-cities raster (Weiss et al. 2018,
# Nature 553, 333-336, https://doi.org/10.1038/nature25181; Malaria Atlas
# Project, CC BY 4.0) read at each survey village's point. The village points are
# in timetocity.rds in the Dataverse deposit doi:10.7910/DVN/JXP0YF (file
# 3992827). The script downloads both to a temporary folder, recomputes the
# travel time from the raster, stops unless it equals the deposited column for
# every village, and writes only the village code and the travel time.
library(sf)
library(terra)

tmp <- tempfile("timetocity_")
dir.create(tmp)
options(timeout = max(600, getOption("timeout")))

rds <- file.path(tmp, "timetocity.rds")
utils::download.file("https://dataverse.harvard.edu/api/access/datafile/3992827",
                     rds, mode = "wb", quiet = TRUE)
stopifnot(unname(tools::md5sum(rds)) == "dd7b5cf12432bf5505b740a65616aa9f")
pts <- readRDS(rds)
pts <- st_set_crs(st_set_crs(pts, NA), 4326)  # old-style crs object in the 2020 file

# Subset of the global raster covering the six survey states (MAP WCS)
tif <- file.path(tmp, "accessibility_to_cities_2015_subset.tif")
utils::download.file(paste0(
  "https://data.malariaatlas.org/geoserver/Accessibility/ows?service=WCS&version=2.0.1",
  "&request=GetCoverage&coverageId=Accessibility__201501_Global_Travel_Time_to_Cities",
  "&subset=Lat(18,31)&subset=Long(74,90)&format=image/tiff"), tif, mode = "wb", quiet = TRUE)
r <- rast(tif)

recomputed <- as.numeric(terra::extract(r, vect(pts))[, 2])
n_equal <- sum(recomputed == pts$timetocity)
cat("villages:", nrow(pts), " recomputed equal to deposited:", n_equal, "\n")
stopifnot(n_equal == nrow(pts))

out <- data.frame(village = pts$village, timetocity = recomputed)
out <- out[order(out$village), ]
write.csv(out, here::here("Data", "raw", "timetocity.csv"), row.names = FALSE)
cat("wrote Data/raw/timetocity.csv\n")
unlink(tmp, recursive = TRUE)
