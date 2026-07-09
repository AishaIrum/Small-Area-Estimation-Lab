# =====================================================================
# PDHS 2017-18  |  Modern-method mix: PROVINCE & NATIONAL
# Script 09 : Direct (design-based) estimates + model aggregated-up check
# =====================================================================
# Prereq: model_df (script 00); fitted model on disk/in memory.
# Packages: install.packages(c("survey","ggplot2","tidyr"))

library(brms)
library(survey)
library(dplyr)
library(tidyr)
library(ggplot2)

if (!exists("fit")) fit <- readRDS("fit_brms_baseline.rds")
stopifnot(exists("model_df"))

methods <- levels(model_df$method)
modern  <- c("Female sterilization", "IUD", "Injectables",
             "Implant", "Pill", "Male condom")
mod_idx <- which(methods %in% modern)

# Region labels present; "national" = all regions EXCEPT GB and AJK.
reg_levels <- levels(factor(as.character(model_df$region)))
cat("Region levels:", paste(reg_levels, collapse = ", "), "\n")
national_regions <- setdiff(reg_levels, c("gb", "ajk"))

# =====================================================================
# PART A — DIRECT design-based modern-method mix (among modern users)
# =====================================================================
options(survey.lonely.psu = "adjust")

md <- model_df |>
  filter(method %in% modern) |>
  mutate(method = droplevels(method))
mod_levels <- levels(md$method)                       # 6 modern, in order
md$mc <- factor(paste0("m", as.integer(md$method)),
                levels = paste0("m", seq_along(mod_levels)))

des_m <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight,
                   data = md, nest = TRUE)

tidy_mix <- function(sm, label) {
  est <- coef(sm); ci <- confint(sm)
  tibble(area      = label,
         mc        = sub("^mc", "", names(est)),
         direct    = as.numeric(est) * 100,
         direct_lo = ci[, 1] * 100,
         direct_hi = ci[, 2] * 100)
}

# National (6 regions) and each region
nat_direct <- tidy_mix(svymean(~mc, subset(des_m, region %in% national_regions)),
                       "NATIONAL")
prov_direct <- lapply(intersect(reg_levels, unique(as.character(md$region))),
                      function(rg) tidy_mix(svymean(~mc, subset(des_m, region == rg)), rg)) |>
  bind_rows()

direct_all <- bind_rows(nat_direct, prov_direct) |>
  mutate(method = factor(mod_levels[as.integer(sub("m", "", mc))], levels = modern)) |>
  select(area, method, direct, direct_lo, direct_hi)

# =====================================================================
# PART B — MODEL estimates aggregated up to province & national
# =====================================================================
if (!exists("epred") || dim(epred)[2] != nrow(model_df)) {
  epred <- posterior_epred(fit, ndraws = 1000)
}
ndraw <- dim(epred)[1]

# --- province (region) posterior, all methods, population-weighted ---
fr   <- factor(as.character(model_df$region))
ureg <- levels(fr)
Gr   <- model.matrix(~ 0 + fr); colnames(Gr) <- ureg
Grw  <- Gr * model_df$weight; Grw <- sweep(Grw, 2, colSums(Grw), "/")

summarise_modern <- function(draws_by_area, area_names) {
  # draws_by_area: list over methods? -> we pass an array draws x area x method
  NULL
}

Dreg <- array(0, c(ndraw, length(ureg), length(methods)))
for (k in seq_along(methods)) Dreg[, , k] <- epred[, , k] %*% Grw
modsum_r <- apply(Dreg[, , mod_idx, drop = FALSE], c(1, 2), sum)   # draws x region

prov_model <- lapply(mod_idx, function(k) {
  sh <- Dreg[, , k] / modsum_r                       # draws x region, modern-renormalized
  tibble(area     = ureg,
         method   = factor(methods[k], levels = modern),
         model    = colMeans(sh) * 100,
         model_lo = apply(sh, 2, quantile, 0.025) * 100,
         model_hi = apply(sh, 2, quantile, 0.975) * 100)
}) |> bind_rows()

# --- national (6 regions) model estimate -----------------------------
wn <- model_df$weight * (model_df$region %in% national_regions)
wn <- wn / sum(wn)
Dnat <- sapply(seq_along(methods), function(k) as.numeric(epred[, , k] %*% wn)) # draws x method
modsum_n <- rowSums(Dnat[, mod_idx, drop = FALSE])
nat_model <- lapply(seq_along(mod_idx), function(j) {
  k  <- mod_idx[j]
  sh <- Dnat[, k] / modsum_n
  tibble(area = "NATIONAL", method = factor(methods[k], levels = modern),
         model = mean(sh) * 100,
         model_lo = quantile(sh, 0.025) * 100,
         model_hi = quantile(sh, 0.975) * 100)
}) |> bind_rows()

model_all <- bind_rows(nat_model, prov_model)

# =====================================================================
# PART C — Compare direct vs model aggregated-up
# =====================================================================
compare <- direct_all |>
  left_join(model_all, by = c("area", "method")) |>
  mutate(diff_pp = round(model - direct, 2),
         direct  = round(direct, 1), model = round(model, 1))

write.csv(compare, "province_national_modern_mix.csv", row.names = FALSE)

cat("\n--- NATIONAL modern-method mix: direct vs model ---\n")
print(compare |> filter(area == "NATIONAL") |>
        select(method, direct, direct_lo, direct_hi, model, diff_pp), digits = 3)

cat("\n--- Mean |direct - model| by area (agreement check) ---\n")
print(compare |> group_by(area) |>
        summarise(mean_abs_diff_pp = round(mean(abs(diff_pp)), 2), .groups = "drop"))

# Validation scatter: if model aggregates up correctly, points hug the line
p <- ggplot(compare, aes(direct, model, colour = area)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(size = 2, alpha = 0.8) +
  labs(title = "District model aggregates up to match direct province/national estimates",
       subtitle = "Modern-method mix (%). Points on the dashed line = agreement.",
       x = "Direct design-based estimate (%)", y = "Model aggregated-up estimate (%)") +
  theme_minimal()
ggsave("val_aggregate_up.png", p, width = 8, height = 6, dpi = 150)

# ---- Report back ---------------------------------------------------
#   (1) the region-levels line (so we confirm GB/AJK exclusion)
#   (2) the NATIONAL direct-vs-model table
#   (3) the mean-abs-diff-by-area table
# =====================================================================

hies_dir <- "C:/Users/RADS/Akhter Hameed Khan Foundation/Knowledge Unit - Documents/03_Data & Shapefiles/Datasets/HIES 24-25/Stata-data-1/Stata data"

# every Stata file in the folder, with sizes:
f <- list.files(hies_dir, pattern = "\\.dta$", full.names = TRUE, ignore.case = TRUE)
data.frame(file = basename(f),
           MB   = round(file.info(f)$size / 1e6, 1))



labs <- function(d) {
  data.frame(
    var   = names(d),
    label = sapply(d, function(x) {
      l <- attr(x, "label")
      if (is.null(l)) NA_character_ else as.character(l)
    }),
    row.names = NULL
  )
}

cat("FP rows:", nrow(fp), " cols:", ncol(fp), "\n\n")
print(labs(fp), right = FALSE)

cat("\n--- ROSTER variables ---\n")
print(labs(roster), right = FALSE)