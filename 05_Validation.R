# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Small-Area Estimation
# Script 05 : Validation — modeled (SAE) vs direct (survey-weighted)
# =====================================================================
# Prereq: run script 00 (model_df), and script 04 has produced
#         district_mix (in memory or as district_method_mix_long.csv).
# Packages: install.packages(c("ggplot2","survey","tidyr")) if needed.

library(dplyr)
library(tidyr)
library(ggplot2)
library(survey)

methods <- levels(model_df$method)

# Reload modeled estimates if they're not in memory:
if (!exists("district_mix")) {
  district_mix <- read.csv("district_method_mix_long.csv")
  district_mix$method <- factor(district_mix$method, levels = methods)
}
district_mix$sdist <- as.character(district_mix$sdist)

# ---- 1. DIRECT weighted point estimates per district-method --------
# Raw survey-weighted shares, no model. Always computable (just noisy
# when a district has few users).
direct_pt <- model_df |>
  count(sdist, method, wt = weight, name = "w", .drop = FALSE) |>
  group_by(sdist) |>
  mutate(direct = 100 * w / sum(w)) |>
  ungroup() |>
  mutate(sdist = as.character(sdist)) |>
  select(sdist, method, direct)

# ---- 2. DIRECT design-based interval widths (survey) ---------------
# Uses the complex design (weights, PSU, strata). For thin districts
# these SEs blow up or are unstable — which is exactly the point.
options(survey.lonely.psu = "adjust")
sd2 <- model_df |>
  mutate(mcode = factor(paste0("m", as.integer(method)),
                        levels = paste0("m", seq_along(methods))))

direct_se <- tryCatch({
  des <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight,
                   data = sd2, nest = TRUE)
  db  <- svyby(~mcode, ~sdist, des, svymean, na.rm = TRUE, vartype = "se")
  pc  <- grep("^mcodem",     names(db), value = TRUE)
  sc  <- grep("^se\\.mcodem", names(db), value = TRUE)
  lp  <- db |> select(sdist, all_of(pc)) |>
    pivot_longer(-sdist, names_to = "mc", values_to = "p") |>
    mutate(mc = sub("^mcode", "", mc))
  ls  <- db |> select(sdist, all_of(sc)) |>
    pivot_longer(-sdist, names_to = "mc", values_to = "se") |>
    mutate(mc = sub("^se\\.mcode", "", mc))
  inner_join(lp, ls, by = c("sdist", "mc")) |>
    mutate(
      method      = factor(methods[as.integer(sub("m", "", mc))], levels = methods),
      direct_ci_w = (pmin(1, p + 1.96*se) - pmax(0, p - 1.96*se)) * 100,
      sdist       = as.character(sdist)
    ) |>
    select(sdist, method, direct_ci_w)
}, error = function(e) { message("Survey SE step skipped: ", e$message); NULL })

# ---- 3. Merge direct + modeled ------------------------------------
val <- district_mix |>
  rename(modeled = share, mod_lo = share_lo, mod_hi = share_hi) |>
  mutate(mod_ci_w = mod_hi - mod_lo) |>
  left_join(direct_pt, by = c("sdist", "method"))
if (!is.null(direct_se)) val <- left_join(val, direct_se, by = c("sdist", "method"))

val <- val |>
  mutate(
    tier = factor(tier, levels = c("strong (50+ users)",
                                   "borderline (25-49)",
                                   "model-reliant (<25)")),
    abs_diff = abs(modeled - direct)
  )
write.csv(val, "validation_direct_vs_modeled.csv", row.names = FALSE)

# ---- 4. Agreement summary by tier ---------------------------------
summ <- val |>
  group_by(tier) |>
  summarise(
    district_methods = n(),
    correlation      = round(cor(direct, modeled), 3),
    mean_abs_diff_pp = round(mean(abs_diff), 2),
    mean_modeled_CI  = round(mean(mod_ci_w), 1),
    .groups = "drop"
  )
cat("\n--- Agreement of modeled vs direct, by reliability tier ---\n")
print(summ)

# ---- 5. Plots (saved as PNG to working directory) ------------------
# 5a. Direct vs modeled, faceted by method. Near the dashed line = agree.
p1 <- ggplot(val, aes(direct, modeled, size = n_users, colour = tier)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(alpha = 0.6) +
  facet_wrap(~method, scales = "free") +
  scale_size_continuous(range = c(0.4, 4)) +
  labs(title    = "Direct vs SAE-modeled method share, by district",
       subtitle = "Dashed line = perfect agreement. Big points (data-rich) should sit on it.",
       x = "Direct survey-weighted share (%)", y = "Modeled SAE share (%)") +
  theme_minimal()
ggsave("val_scatter_by_method.png", p1, width = 11, height = 8, dpi = 150)

# 5b. Shrinkage: the gap between direct and modeled vs sample size.
p2 <- ggplot(val, aes(n_users, abs_diff, colour = tier)) +
  geom_point(alpha = 0.5) +
  scale_x_log10() +
  geom_smooth(se = FALSE, colour = "black", linewidth = 0.5) +
  labs(title    = "Shrinkage fades as data grows",
       subtitle = "Direct and modeled diverge for thin districts, converge for data-rich ones",
       x = "Users in district (log scale)", y = "|direct - modeled| (percentage points)") +
  theme_minimal()
ggsave("val_shrinkage_vs_n.png", p2, width = 9, height = 6, dpi = 150)

# 5c. Precision: interval widths by tier (only if survey SEs computed).
if (!is.null(direct_se)) {
  cw <- val |>
    select(tier, modeled = mod_ci_w, direct = direct_ci_w) |>
    pivot_longer(c(modeled, direct), names_to = "estimate", values_to = "ci_width")
  p3 <- ggplot(cw, aes(tier, ci_width, fill = estimate)) +
    geom_boxplot(outlier.size = 0.4) +
    labs(title    = "SAE buys precision where direct estimation fails",
         subtitle = "Interval width by reliability tier (narrower = more precise)",
         x = NULL, y = "Interval width (percentage points)", fill = NULL) +
    theme_minimal()
  ggsave("val_precision_ci_width.png", p3, width = 9, height = 6, dpi = 150)
}

# ---- 6. Report back to me ------------------------------------------
#   (1) the agreement summary table from step 4
#   (2) a quick look at the three PNGs (open them from your folder)
# =====================================================================