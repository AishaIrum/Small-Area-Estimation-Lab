# =====================================================================
# PDHS 2017-18  |  District CPR & mCPR  —  SAE vs Direct, side by side
# Script 12
# =====================================================================
# CPR  = % of currently married women 15-49 using ANY method
# mCPR = % using a MODERN method
# Denominator = ALL women (not just users), so we use the full `ir` file.
# Prereq: run script 00 first (loads `ir`).
# Packages: install.packages(c("brms","survey","dplyr","tidyr","ggplot2"))

library(brms); library(survey); library(dplyr); library(tidyr); library(ggplot2)
stopifnot(exists("ir"))

# ---- 1. Build the CPR dataset from the FULL women file -------------
cpr_df <- ir |>
  transmute(
    sdist      = haven::as_factor(sdist),
    any_use    = as.integer(v312 != 0),        # CPR numerator
    modern_use = as.integer(v313 == 3),        # mCPR numerator
    age    = haven::as_factor(v013),
    educ   = haven::as_factor(v106),
    wealth = haven::as_factor(v190),
    urban  = haven::as_factor(v025),
    region = haven::as_factor(v024),
    parity = as.numeric(v201),
    weight = (v005 + sv005) / 1e6,             # combined weight (incl. GB/AJK)
    psu    = v021,
    strata = v022
  )
before <- nrow(cpr_df); cpr_df <- na.omit(cpr_df)
cat("Women:", nrow(cpr_df), " (dropped", before - nrow(cpr_df), "for missing)\n")
cat("Unweighted CPR:", round(mean(cpr_df$any_use)*100, 1),
    "%  mCPR:", round(mean(cpr_df$modern_use)*100, 1), "%\n\n")

# ---- 2. Fit (or reload) the two multilevel logistic models --------
options(mc.cores = parallel::detectCores())
pr <- prior(normal(0, 2), class = "b") + prior(exponential(1), class = "sd")

fit_one <- function(outcome, file) {
  if (file.exists(file)) return(readRDS(file))
  f <- as.formula(paste(outcome,
        "~ age + educ + wealth + urban + region + parity + (1 | sdist)"))
  m <- brm(f, data = cpr_df, family = bernoulli(), prior = pr,
           chains = 4, iter = 2000, warmup = 1000,
           control = list(adapt_delta = 0.95), seed = 2018, refresh = 200)
  saveRDS(m, file); m
}
cat("Fitting CPR model (or loading if already saved)...\n")
fit_cpr  <- fit_one("any_use",    "fit_cpr.rds")
cat("Fitting mCPR model...\n")
fit_mcpr <- fit_one("modern_use", "fit_mcpr.rds")

# quick convergence check
cat("Max R-hat  CPR:", round(max(brms::rhat(fit_cpr),  na.rm = TRUE), 3),
    " mCPR:",          round(max(brms::rhat(fit_mcpr), na.rm = TRUE), 3), "\n\n")

# ---- 3. SAE district estimates (population-weighted predicted prob) -
fd <- factor(as.character(cpr_df$sdist)); ud <- levels(fd)
G  <- model.matrix(~ 0 + fd); colnames(G) <- ud
Gw <- G * cpr_df$weight; Gw <- sweep(Gw, 2, colSums(Gw), "/")
n_women <- as.integer(table(fd)[ud])

sae_est <- function(fit, tag) {
  ep <- posterior_epred(fit, ndraws = 1000)      # draws x women (prob of use)
  dm <- ep %*% Gw                                # draws x district
  tibble(sdist = ud,
         !!paste0(tag, "_sae")    := colMeans(dm) * 100,
         !!paste0(tag, "_sae_lo") := apply(dm, 2, quantile, 0.025) * 100,
         !!paste0(tag, "_sae_hi") := apply(dm, 2, quantile, 0.975) * 100)
}
cpr_sae  <- sae_est(fit_cpr,  "cpr")
mcpr_sae <- sae_est(fit_mcpr, "mcpr")

# ---- 4. DIRECT district estimates (design-based) ------------------
options(survey.lonely.psu = "adjust")
des <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight,
                 data = cpr_df, nest = TRUE)

direct_est <- function(var, tag) {
  db <- svyby(as.formula(paste0("~", var)), ~sdist, des, svymean, na.rm = TRUE)
  se <- db[["se"]]; if (is.null(se)) se <- db[[grep("^se", names(db), value = TRUE)[1]]]
  tibble(sdist = as.character(db$sdist),
         !!paste0(tag, "_dir")    := db[[var]] * 100,
         !!paste0(tag, "_dir_lo") := pmax(0, db[[var]] - 1.96 * se) * 100,
         !!paste0(tag, "_dir_hi") := pmin(1, db[[var]] + 1.96 * se) * 100)
}
cpr_dir  <- direct_est("any_use",    "cpr")
mcpr_dir <- direct_est("modern_use", "mcpr")

# ---- 5. Merge everything into one district table ------------------
district_cpr <- cpr_sae |>
  left_join(cpr_dir,  by = "sdist") |>
  left_join(mcpr_sae, by = "sdist") |>
  left_join(mcpr_dir, by = "sdist") |>
  mutate(n_women = n_women[match(sdist, ud)],
         tier = case_when(n_women >= 100 ~ "strong (100+ women)",
                          n_women >= 50  ~ "borderline (50-99)",
                          TRUE           ~ "thin (<50)")) |>
  arrange(desc(cpr_sae))

write.csv(district_cpr, "district_cpr_mcpr_sae_vs_direct.csv", row.names = FALSE)

# ---- 6. Agreement summary + preview -------------------------------
cat("--- SAE vs Direct agreement (CPR), by tier ---\n")
print(district_cpr |> group_by(tier) |>
        summarise(n = n(),
                  corr = round(cor(cpr_sae, cpr_dir), 3),
                  mean_abs_diff_pp = round(mean(abs(cpr_sae - cpr_dir)), 2),
                  .groups = "drop"))

cat("\n--- A few districts (CPR & mCPR, SAE vs direct) ---\n")
print(district_cpr |>
        filter(sdist %in% c("islamabad","lahore","mianwali","dera bugti")) |>
        select(sdist, n_women, cpr_sae, cpr_dir, mcpr_sae, mcpr_dir),
      digits = 3)

# validation scatter: SAE vs direct CPR
p <- ggplot(district_cpr, aes(cpr_dir, cpr_sae, size = n_women, colour = tier)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(alpha = 0.6) +
  labs(title = "District CPR: SAE vs direct",
       subtitle = "On the line = agreement. Thin districts (small points) shrink toward the pattern.",
       x = "Direct CPR (%)", y = "SAE CPR (%)") +
  theme_minimal()
ggsave("val_cpr_sae_vs_direct.png", p, width = 8, height = 6, dpi = 150)

# ---- 7. Report back -----------------------------------------------
#   (1) the Women/CPR/mCPR header + Max R-hat line
#   (2) the SAE-vs-Direct agreement table
#   (3) the few-districts preview
# =====================================================================