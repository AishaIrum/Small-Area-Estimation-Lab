# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Small-Area Estimation
# Script 03 : Fit the multilevel multinomial  (brms, baseline / non-spatial)
# =====================================================================
# Prereq: run script 00 first so `model_df` (4716 rows) is in memory.

library(brms)
library(dplyr)

# ---- 1. Use all your cores -----------------------------------------
options(mc.cores = parallel::detectCores())

# ---- 2. Build a VALID prior for this exact model -------------------
# For a categorical model brms makes a separate coefficient set per
# method, so we start from the model's own prior template and then
# regularize. This guarantees every prior matches a real parameter.
model_formula <- method ~ age + educ + wealth + urban + region + parity +
                          (1 | sdist)

bprior <- default_prior(
  model_formula,
  data   = model_df,
  family = categorical(refcat = "Female sterilization")
)

# Weakly-informative regularization (tames the thin categories):
bprior$prior[bprior$class == "b"  & bprior$coef == ""] <- "normal(0, 2)"
bprior$prior[bprior$class == "sd" & bprior$coef == ""] <- "exponential(1)"

# (Optional) glance at what we're about to use:
# print(bprior)

# ---- 3. Quick run FIRST: confirm it compiles & samples -------------
fit_quick <- brm(
  model_formula,
  data    = model_df,
  family  = categorical(refcat = "Female sterilization"),
  prior   = bprior,
  chains  = 2,
  iter    = 400,
  seed    = 2018,
  refresh = 50
)

fit_quick   # did it sample without exploding?

# ---- 4. FULL fit: reuse the compiled model (no recompile) ----------
fit <- update(
  fit_quick,
  chains  = 4,
  iter    = 2000,            # 1000 warmup + 1000 sampling per chain
  warmup  = 1000,
  control = list(adapt_delta = 0.95),
  seed    = 2018,
  refresh = 100
)

# ---- 5. Convergence check + save -----------------------------------
fit
# Want: Rhat <= 1.01 nearly everywhere, no/few divergences, ESS in 100s+.

saveRDS(fit, "fit_brms_baseline.rds")
# (reload later with: fit <- readRDS("fit_brms_baseline.rds"))

# ---- 6. Report back to me ------------------------------------------
#   (1) confirmation the quick fit ran
#   (2) the top of the `fit` summary
#   (3) any Rhat / divergence warnings
# =====================================================================
rh <- rhat(fit)
sort(rh, decreasing = TRUE)[1:15]