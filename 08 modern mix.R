# =====================================================================
# PDHS 2017-18  |  District Method Mix  —  Small-Area Estimation
# Script 08 : MODERN-method mix (renormalized inside the posterior)
# =====================================================================
# Prereq: model_df in memory (script 00); fitted model on disk/in memory.
# Modern  = Female sterilization, IUD, Injectables, Implant, Pill, Male condom
# Excluded (traditional/other) = Withdrawal, Rhythm, Other

library(brms)
library(dplyr)
library(tidyr)

if (!exists("fit")) fit <- readRDS("fit_brms_baseline.rds")
stopifnot(exists("model_df"), nrow(model_df) == 4716)

methods <- levels(model_df$method)
modern  <- c("Female sterilization", "IUD", "Injectables",
             "Implant", "Pill", "Male condom")
mod_idx <- which(methods %in% modern)

# ---- 1. Posterior predictions (reuse if already in memory) ---------
if (!exists("epred") || dim(epred)[2] != nrow(model_df)) {
  epred <- posterior_epred(fit, ndraws = 1000)
}
ndraw <- dim(epred)[1]

# ---- 2. Survey-weighted district posterior, ALL methods ------------
fd    <- factor(as.character(model_df$sdist))
udist <- levels(fd)
G  <- model.matrix(~ 0 + fd); colnames(G) <- udist
Gw <- G * model_df$weight
Gw <- sweep(Gw, 2, colSums(Gw), "/")
n_users <- as.integer(table(fd)[udist])

# D[draw, district, method] = all-method share (sums to 1 over methods)
D <- array(0, c(ndraw, length(udist), length(methods)))
for (k in seq_along(methods)) D[, , k] <- epred[, , k] %*% Gw

# ---- 3. Renormalize within MODERN methods, per draw ----------------
# modsum = modern share of all USERS (draws x district)
modsum <- apply(D[, , mod_idx, drop = FALSE], c(1, 2), sum)

modern_mix <- lapply(mod_idx, function(k) {
  sd_draws <- D[, , k] / modsum                 # draws x district, renormalized
  data.frame(
    sdist    = udist,
    method   = factor(methods[k], levels = modern),
    share    = colMeans(sd_draws) * 100,
    share_lo = apply(sd_draws, 2, quantile, 0.025) * 100,
    share_hi = apply(sd_draws, 2, quantile, 0.975) * 100,
    n_users  = n_users,
    row.names = NULL
  )
}) |> bind_rows() |>
  mutate(tier = case_when(n_users >= 50 ~ "strong (50+ users)",
                          n_users >= 25 ~ "borderline (25-49)",
                          TRUE          ~ "model-reliant (<25)")) |>
  arrange(sdist, method)

# ---- 4. Context: modern share OF USERS (not mCPR) ------------------
modern_of_users <- data.frame(
  sdist             = udist,
  modern_pct_users  = colMeans(modsum) * 100,
  modern_pct_lo     = apply(modsum, 2, quantile, 0.025) * 100,
  modern_pct_hi     = apply(modsum, 2, quantile, 0.975) * 100,
  n_users           = n_users,
  row.names = NULL
)

# ---- 5. Wide table + sanity check ----------------------------------
wide_modern <- modern_mix |>
  select(sdist, method, share) |>
  pivot_wider(names_from = method, values_from = share)
cat("Modern-mix row sums (should be ~100):",
    round(range(rowSums(wide_modern[ , modern])), 2), "\n")

# ---- 6. Save -------------------------------------------------------
write.csv(modern_mix,      "modern_method_mix_long.csv",  row.names = FALSE)
write.csv(wide_modern,     "modern_method_mix_wide.csv",  row.names = FALSE)
write.csv(modern_of_users, "modern_share_of_users.csv",   row.names = FALSE)

# ---- 7. Eyeball two districts --------------------------------------
cat("\n--- Islamabad: modern mix ---\n")
print(modern_mix |> filter(sdist == "islamabad") |>
        select(method, share, share_lo, share_hi), digits = 3)
cat("Islamabad modern share of users:",
    round(modern_of_users$modern_pct_users[modern_of_users$sdist=="islamabad"],1), "%\n")

cat("\n--- Mianwali (thin): modern mix ---\n")
print(modern_mix |> filter(sdist == "mianwali") |>
        select(method, share, share_lo, share_hi), digits = 3)
cat("Mianwali modern share of users:",
    round(modern_of_users$modern_pct_users[modern_of_users$sdist=="mianwali"],1), "%\n")

# ---- 8. Report back ------------------------------------------------
#   (1) the modern-mix row-sums line (should be ~100)
#   (2) the two district tables + their modern-share-of-users figures
# =====================================================================