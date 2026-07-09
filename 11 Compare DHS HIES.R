# =====================================================================
# PDHS 2017-18  vs  HIES 2024-25  |  Provincial method-mix comparison
# Script 11 : side-by-side table (4 provinces + 4-province national)
# =====================================================================
# Prereq: model_df in memory (script 00); HIES CSVs from script 10 in
#         the working directory.
# Note: PDHS is restricted to the SAME 4 provinces HIES covers, so the
#       "National" row is comparable (PDHS national elsewhere also
#       includes ICT/AJK/GB, which HIES does not).

library(survey); library(dplyr); library(tidyr)
stopifnot(exists("model_df"))

lvls    <- levels(model_df$method)
modern  <- c("Female sterilization","IUD","Injectables","Implant","Pill","Male condom")
provs   <- c("punjab","sindh","kpk","balochistan")

# harmonize area names across the two surveys
std_area <- function(a) {
  a <- tolower(a)
  dplyr::recode(a,
    "kpk" = "KP", "kp" = "KP", "punjab" = "Punjab", "sindh" = "Sindh",
    "balochistan" = "Balochistan",
    "national (4 prov)" = "National", "national" = "National")
}

# ---- 1. PDHS direct estimates on the 4 provinces -------------------
md <- model_df |> filter(as.character(region) %in% provs)
md$mc <- factor(paste0("m", as.integer(md$method)), levels = paste0("m", seq_along(lvls)))
options(survey.lonely.psu = "adjust")
des <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight, data = md, nest = TRUE)

tidy_mix <- function(sm, area) {
  est <- coef(sm); ci <- confint(sm)
  tibble(area = area, mc = sub("^mc","", names(est)),
         pdhs = as.numeric(est)*100, pdhs_lo = ci[,1]*100, pdhs_hi = ci[,2]*100) |>
    mutate(method = factor(lvls[as.integer(sub("m","",mc))], levels = lvls)) |>
    select(area, method, pdhs, pdhs_lo, pdhs_hi)
}

pdhs_block <- function(design) {
  bind_rows(
    tidy_mix(svymean(~mc, design, na.rm = TRUE), "National"),
    lapply(provs, function(p)
      tidy_mix(svymean(~mc, subset(design, as.character(region) == p), na.rm = TRUE),
               std_area(p))) |> bind_rows()
  )
}

pdhs_all    <- pdhs_block(des)
pdhs_modern <- pdhs_block(subset(des, method %in% modern)) |> filter(method %in% modern)

# ---- 2. HIES estimates (from script 10 CSVs) -----------------------
hies_all    <- read.csv("hies_provincial_all_method_mix.csv") |>
  transmute(area = std_area(area), method, hies = share, hies_lo = lo, hies_hi = hi)
hies_modern <- read.csv("hies_provincial_modern_mix.csv") |>
  transmute(area = std_area(area), method, hies = share, hies_lo = lo, hies_hi = hi)

# ---- 3. Merge into side-by-side comparisons ------------------------
order_area <- c("National","Punjab","Sindh","KP","Balochistan")

build <- function(pdhs, hies, keep) {
  left_join(pdhs, hies, by = c("area","method")) |>
    filter(method %in% keep) |>
    mutate(method = factor(method, levels = keep),
           area   = factor(area, levels = order_area),
           change_pp = round(hies - pdhs, 1),
           across(c(pdhs,pdhs_lo,pdhs_hi,hies,hies_lo,hies_hi), \(x) round(x,1))) |>
    arrange(area, method)
}

cmp_all    <- build(pdhs_all,    hies_all,    lvls)
cmp_modern <- build(pdhs_modern, hies_modern, modern)

write.csv(cmp_all,    "compare_pdhs_hies_all_method.csv", row.names = FALSE)
write.csv(cmp_modern, "compare_pdhs_hies_modern.csv",     row.names = FALSE)

# ---- 4. Show the modern comparison (the headline) ------------------
cat("=== MODERN-method mix: PDHS 2017-18 vs HIES 2024-25 (%) ===\n")
print(cmp_modern |> select(area, method, pdhs, hies, change_pp), n = Inf)

cat("\n=== Biggest shifts (|change| >= 5 pp), modern mix ===\n")
print(cmp_modern |> filter(abs(change_pp) >= 5) |>
        select(area, method, pdhs, hies, change_pp) |>
        arrange(desc(abs(change_pp))), n = Inf)

# ---- 5. Report back ------------------------------------------------
#   (1) the modern comparison table
#   (2) the "biggest shifts" table
# Files written: compare_pdhs_hies_modern.csv, compare_pdhs_hies_all_method.csv
# =====================================================================
