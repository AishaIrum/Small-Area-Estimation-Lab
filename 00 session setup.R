# =====================================================================
# PDHS 2017-18  |  District Method Mix
# Script 00 : SESSION SETUP — run this FIRST in any new R session.
# Rebuilds `ir` and `model_df` so the modeling scripts have what they need.
# =====================================================================
# =====================================================================
# PDHS 2017-18  |  District Method Mix
# Script 00 : SESSION SETUP — run this FIRST in any new R session.
# Rebuilds `ir` and `model_df` so the modeling scripts have what they need.
# =====================================================================

library(haven)
library(dplyr)
library(labelled)
library(janitor)
library(brms)

# ---- Load the women's recode --------------------------------------
ir_path <- "C:/Users/RADS/Akhter Hameed Khan Foundation/Knowledge Unit - Documents/04_Knowledge Products and Research/District Method Mix/Data/DHS 2017-18/PKIR71DT/PKIR71FL.DTA"

ir <- read_dta(ir_path)          # ~14,502 women

# The CS weight for GB + AJK must be present (see README ON WEIGHTS):
stopifnot("sv005" %in% names(ir))

# ---- Rebuild the modeling dataset (users only) --------------------
model_df <- ir |>
  filter(v312 != 0) |>                          # current users only
  mutate(
    method = factor(
      case_when(
        v312 == 6  ~ "Female sterilization",
        v312 == 2  ~ "IUD",
        v312 == 3  ~ "Injectables",
        v312 == 11 ~ "Implant",
        v312 == 1  ~ "Pill",
        v312 == 5  ~ "Male condom",
        v312 == 9  ~ "Withdrawal",
        v312 == 8  ~ "Rhythm",
        TRUE       ~ "Other"
      ),
      levels = c("Female sterilization", "IUD", "Injectables", "Implant",
                 "Pill", "Male condom", "Withdrawal", "Rhythm", "Other")
    )
  ) |>
  transmute(
    sdist  = as_factor(sdist),
    method = method,
    age    = as_factor(v013),
    educ   = as_factor(v106),
    wealth = as_factor(v190),
    urban  = as_factor(v025),
    region = as_factor(v024),
    parity = as.numeric(v201),
    # COMBINED weight: v005 (6 national regions) + sv005 (GB + AJK).
    # They are mutually exclusive (one is always 0), so the sum is each
    # woman's correct weight. Valid for per-district / within-region work;
    # do NOT use it to pool GB/AJK into a single national total.
    weight = (v005 + sv005) / 1e6,
    psu    = v021,
    strata = v022
  )

# ---- Confirm we're ready ------------------------------------------
cat("ir rows:        ", nrow(ir), "\n")
cat("model_df rows:  ", nrow(model_df), "  (expect 4716)\n")
cat("missing in model_df:", sum(is.na(model_df)), "  (expect 0)\n")
cat("zero-weight users:  ", sum(model_df$weight == 0), "  (expect 0 now)\n")
# Ready for script 04 when rows = 4716, missing = 0, zero-weight = 0.
# =====================================================================