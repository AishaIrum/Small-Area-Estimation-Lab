# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Small-Area Estimation
# Script 02 : Build the modeling dataset
# Engine-agnostic: prepares data for whichever SAE model we choose next.
# =====================================================================

library(haven)
library(dplyr)
library(labelled)
library(janitor)

# `ir` should still be loaded from script 01. If not, re-read it:
# ir <- read_dta(ir_path)

# ---- 1. Restrict to current USERS ----------------------------------
# Method mix is defined among users only, so the model is fit on users.
users <- ir |> filter(v312 != 0)
nrow(users)   # expect 4,716

# ---- 2. Collapse v312 into method-mix categories -------------------
# Rare methods are pooled into "Other" so the multinomial stays stable.
# Adjust the grouping if you prefer different categories, but keep each
# category with enough national support to estimate.
users <- users |>
  mutate(
    method = case_when(
      v312 == 6  ~ "Female sterilization",
      v312 == 2  ~ "IUD",
      v312 == 3  ~ "Injectables",
      v312 == 11 ~ "Implant",
      v312 == 1  ~ "Pill",
      v312 == 5  ~ "Male condom",
      v312 == 9  ~ "Withdrawal",
      v312 == 8  ~ "Rhythm",
      TRUE       ~ "Other"   # male steril., LAM, EC, foam/jelly, etc.
    ),
    method = factor(
      method,
      levels = c("Female sterilization", "IUD", "Injectables", "Implant",
                 "Pill", "Male condom", "Withdrawal", "Rhythm", "Other")
    )
  )

# National distribution of the collapsed outcome (sanity check):
users |> tabyl(method) |> adorn_pct_formatting()

# ---- 3. Pull the covariates that drive the borrowing-of-strength ---
# These predict method choice AND vary across districts — that variation
# is the engine that lets thin districts lean on similar ones.
model_df <- users |>
  transmute(
    sdist  = as_factor(sdist),   # the small area (district)
    method = method,             # outcome (the composition)
    age    = as_factor(v013),    # 5-year age group
    educ   = as_factor(v106),    # education level
    wealth = as_factor(v190),    # wealth quintile
    urban  = as_factor(v025),    # urban / rural  (a design domain)
    region = as_factor(v024),    # province / region (a design domain)
    parity = as.numeric(v201),   # children ever born
    # design pieces carried along for later weighting / checks:
    weight = v005 / 1e6,
    psu    = v021,
    strata = v022
  )

# ---- 4. Missingness check ------------------------------------------
# Models silently drop rows with any missing covariate, so we look first.
colSums(is.na(model_df))     # want these all at / near zero

dim(model_df)                # rows ~ 4,716 minus any missing-covariate drops

# ---- 5. Report back to me ------------------------------------------
#   (1) the method distribution table from step 2
#   (2) the missingness counts from step 4
#   (3) the dim() from step 4
# Then we pick the modeling engine and fit the multilevel multinomial.
# =====================================================================
