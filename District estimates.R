# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Small-Area Estimation
# Script 04 : Population-weighted district estimates + credible intervals
# =====================================================================
# Prereq: run script 00 (so `model_df` is in memory), and have the
#         fitted model on disk (fit_brms_baseline.rds) or in memory.

library(brms)
library(dplyr)
library(tidyr)      # install.packages("tidyr") if you don't have it

# ---- 0. Make sure we have what we need -----------------------------
if (!exists("fit")) fit <- readRDS("fit_brms_baseline.rds")
stopifnot(exists("model_df"), nrow(model_df) == 4716)

methods <- levels(model_df$method)     # the 9 method names, in order
ncat    <- length(methods)

# ---- 1. Posterior predicted method probabilities per sampled user --
# Array: draws x observations x category. 1000 draws keeps memory modest;
# raise to 4000 if comfortable and you want tighter interval endpoints.
nd    <- 1000
epred <- posterior_epred(fit, ndraws = nd)

# Alignment + sanity guards (catch silent problems early):
stopifnot(dim(epred)[3] == ncat)                 # 3rd dim = methods
stopifnot(dim(epred)[2] == nrow(model_df))       # obs line up with model_df
stopifnot(!anyNA(epred))                         # predictions all finite

# ---- 2. Survey-weighted aggregation to district (vectorized) -------
# Build an obs x district matrix of survey weights, normalized so each
# district's weights sum to 1. Then for each method, one matrix multiply
# gives the weighted district means across ALL posterior draws at once.
fd    <- factor(as.character(model_df$sdist))
udist <- levels(fd)

G  <- model.matrix(~ 0 + fd)            # obs x district (0/1 indicators)
colnames(G) <- udist
Gw <- G * model_df$weight               # weight each woman (row-wise)
Gw <- sweep(Gw, 2, colSums(Gw), "/")    # normalize columns -> weights/district = 1
stopifnot(!anyNA(Gw))

# n (unweighted users) per district, for the reliability tiers:
n_users <- as.integer(table(fd)[udist])

# For each method k: epred[,,k] (draws x obs) %*% Gw (obs x district)
#  -> draws x district posterior of that method's share.
res <- lapply(seq_len(ncat), function(k) {
  dm <- epred[, , k] %*% Gw                        # draws x district
  data.frame(
    sdist    = udist,
    method   = factor(methods[k], levels = methods),
    share    = colMeans(dm) * 100,
    share_lo = apply(dm, 2, quantile, 0.025) * 100,
    share_hi = apply(dm, 2, quantile, 0.975) * 100,
    n_users  = n_users,
    row.names = NULL
  )
})

district_mix <- bind_rows(res) |>
  mutate(
    tier = case_when(
      n_users >= 50 ~ "strong (50+ users)",
      n_users >= 25 ~ "borderline (25-49)",
      TRUE          ~ "model-reliant (<25)"
    )
  ) |>
  arrange(sdist, method)

# ---- 3. Wide point-estimate table (districts x methods) ------------
wide <- district_mix |>
  select(sdist, method, share) |>
  pivot_wider(names_from = method, values_from = share)

cat("Row sums range (should be ~100):",
    round(range(rowSums(wide[ , methods])), 2), "\n")

# ---- 4. Save -------------------------------------------------------
write.csv(district_mix, "district_method_mix_long.csv", row.names = FALSE)
write.csv(wide,         "district_method_mix_wide.csv", row.names = FALSE)

# ---- 5. Eyeball two districts: one data-rich, one thin -------------
cat("\n--- Islamabad (data-rich) ---\n")
print(district_mix |> filter(sdist == "islamabad") |>
        select(method, share, share_lo, share_hi), digits = 3)

cat("\n--- Mianwali (thin: 8 users) ---\n")
print(district_mix |> filter(sdist == "mianwali") |>
        select(method, share, share_lo, share_hi), digits = 3)

# ---- 6. Report back to me ------------------------------------------
#   (1) the row-sums range line (confirms shares sum to 100)
#   (2) the two printed district tables
# Note: tor ghar (0 users) has no sampled women, so no estimate here.
# =====================================================================