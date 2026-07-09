# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Mapping prep
# Script 06 : Load district shapefile + build name crosswalk to sdist
# =====================================================================
# Prereq: model_df in memory (script 00).
# Packages: install.packages(c("sf","stringr","stringdist"))

library(sf)
library(dplyr)
library(stringr)
library(stringdist)

# District-level (ADM2) shapefile — one row per district already.
shp_path <- "C:/Users/RADS/Akhter Hameed Khan Foundation/Knowledge Unit - Documents/03_Data & Shapefiles/Shapefiles of Pakistan/Shapefile 2022/pak_admbnda_adm2_wfp_20220909.shp"

districts_sf <- st_read(shp_path, quiet = TRUE)

cat("Districts in shapefile:", nrow(districts_sf), "\n")
cat("Columns:", paste(names(districts_sf), collapse = ", "), "\n\n")
saveRDS(districts_sf, "districts_sf.rds")     # save for the mapping script

# ---- 1. Normalize names on both sides ------------------------------
norm <- function(x) {
  x |>
    tolower() |>
    str_replace_all("&", "and") |>
    str_replace_all("\\(.*?\\)", " ") |>                       # drop ( ... )
    str_replace_all("\\b(agency|district|protected area|tribal area|fr)\\b", " ") |>
    str_replace_all("[^a-z ]", " ") |>
    str_squish()
}

pdhs      <- sort(unique(as.character(model_df$sdist)))
shp_names <- districts_sf$ADM2_EN
pdhs_n    <- norm(pdhs)
shp_n     <- norm(shp_names)

# ---- 2. Exact match on normalized names ----------------------------
hit <- match(pdhs_n, shp_n)
cw  <- tibble(
  sdist    = pdhs,
  shp_ADM2 = ifelse(is.na(hit), NA_character_, shp_names[hit]),
  matched  = !is.na(hit)
)
cat("Auto-matched:", sum(cw$matched), "of", nrow(cw), "PDHS districts\n\n")
write.csv(cw, "crosswalk_auto.csv", row.names = FALSE)

# ---- 3. For UNMATCHED PDHS districts, suggest nearest candidates ---
unm <- cw |> filter(!matched)
if (nrow(unm) > 0) {
  unm_n <- norm(unm$sdist)
  guess <- sapply(unm_n, function(s) shp_names[which.min(stringdist(s, shp_n, "jw"))])
  dist  <- sapply(unm_n, function(s) round(min(stringdist(s, shp_n, "jw")), 3))
  report <- tibble(sdist = unm$sdist, best_guess = guess, jw_dist = dist)
  cat("--- UNMATCHED PDHS districts + best shapefile guess ---\n")
  print(report, n = Inf)
}

# ---- 4. Shapefile districts with NO PDHS match (FYI, will be blank) -
extra <- setdiff(shp_n, pdhs_n)
cat("\nShapefile districts not in PDHS (", length(extra), "):\n", sep = "")
print(sort(unique(districts_sf$ADM2_EN[shp_n %in% extra])))

# ---- 5. Report back to me ------------------------------------------
#   (1) the "Districts in shapefile" count + column list
#   (2) the "Auto-matched X of Y" line
#   (3) the full UNMATCHED report table from step 3
# =====================================================================