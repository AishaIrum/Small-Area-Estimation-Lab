# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Mapping prep
# Script 07 : Apply manual fixes, finalize the sdist <-> shapefile link
# =====================================================================
# Prereq: districts_sf.rds (script 06), district_mix (script 04 / CSV),
#         model_df in memory (script 00).

library(sf)
library(dplyr)
library(tidyr)

districts_sf <- readRDS("districts_sf.rds")

# modeled estimates (reload if needed)
if (!exists("district_mix")) {
  district_mix <- read.csv("district_method_mix_long.csv")
}
district_mix$sdist <- as.character(district_mix$sdist)

# ---- 1. Manual overrides: PDHS sdist -> shapefile ADM2_EN ----------
# Only the 16 that didn't auto-match. Karachi = word-order flips;
# the rest are spelling/transliteration variants.
overrides <- c(
  "jafarabad"           = "Jaffarabad",
  "layyah"              = "Leiah",
  "mirpurkhas"          = "Mirpur Khas",
  "naushahro firoze"    = "Naushahro Feroze",
  "shaheed benazirabad" = "Shaheed Benazir Abad",
  "umerkot"             = "Umer Kot",
  "kambar shahdadkot"   = "Kambar Shahdad Kot",
  "sudhonti"            = "Sudhnoti",
  "diamer"              = "Diamir",
  "hattian bala"        = "Jhelum Valley",
  "karachi central"     = "Central Karachi",
  "karachi east"        = "East Karachi",
  "karachi south"       = "South Karachi",
  "karachi west"        = "West Karachi",
  "karachi malir"       = "Malir Karachi",
  "korangi"             = "Korangi Karachi"
)
# chitral is handled separately below (it split into TWO polygons).

# ---- 2. Build the full crosswalk -----------------------------------
cw <- read.csv("crosswalk_auto.csv", stringsAsFactors = FALSE)
cw$shp_ADM2[match(names(overrides), cw$sdist)] <- overrides
cw <- cw |> select(sdist, shp_ADM2)

# Chitral: one PDHS district -> two shapefile polygons. Duplicate its row.
cw <- cw |> filter(sdist != "chitral")
cw <- bind_rows(
  cw,
  tibble(sdist = "chitral", shp_ADM2 = c("Chitral Lower", "Chitral Upper"))
)

# ---- 3. Sanity checks ----------------------------------------------
still_na <- cw |> filter(is.na(shp_ADM2))
cat("PDHS districts still unmatched:", nrow(still_na), "\n")
if (nrow(still_na)) print(still_na)

bad <- setdiff(na.omit(cw$shp_ADM2), districts_sf$ADM2_EN)
cat("Override names NOT found in shapefile:", length(bad), "\n")
if (length(bad)) print(bad)         # should be character(0)

# ---- 4. Attach estimates to polygons -------------------------------
# Join: shapefile district -> crosswalk -> wide method-mix estimates.
wide <- district_mix |>
  select(sdist, method, share) |>
  pivot_wider(names_from = method, values_from = share)

map_df <- districts_sf |>
  left_join(cw, by = c("ADM2_EN" = "shp_ADM2")) |>
  left_join(wide, by = "sdist")

# Coverage report:
cat("\nShapefile districts:", nrow(districts_sf), "\n")
cat("With an estimate attached:", sum(!is.na(map_df$sdist)), "\n")
cat("Blank (no PDHS estimate):", sum(is.na(map_df$sdist)), "\n")

saveRDS(map_df, "map_df.rds")       # ready for the mapping script

# ---- 5. Report back ------------------------------------------------
#   (1) "still unmatched" should be 0
#   (2) "Override names NOT found" should be 0
#   (3) the coverage report (how many polygons get an estimate)
# =====================================================================