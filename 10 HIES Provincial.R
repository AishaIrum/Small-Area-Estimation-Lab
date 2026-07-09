# =====================================================================
# HIES 2024-25  |  PROVINCIAL contraceptive method mix (direct, weighted)
# Recent provincial benchmark to sit alongside the PDHS district surface.
# =====================================================================
# Base: currently married women 15-49 (the FP module's design population).
# Packages: install.packages(c("haven","labelled","survey","dplyr","tidyr"))

library(haven); library(labelled); library(dplyr); library(tidyr); library(survey)

base <- "C:/Users/RADS/Akhter Hameed Khan Foundation/Knowledge Unit - Documents/03_Data & Shapefiles/Datasets/HIES 24-25/Stata-data-1/Stata data"

fp     <- read_dta(file.path(base, "sec_04c_familyplanning.dta"))
roster <- read_dta(file.path(base, "plist_roster.dta"))

# ---- 0. Coverage check: which provinces, and the weight --------------
cat("Province labels:\n"); print(val_labels(fp$province))

# ---- 1. Attach weight + age from the roster (link by household+person)
rost <- roster |>
  transmute(hhcode, idc,
            weight = as.numeric(weight),
            age    = as.numeric(s1aq51))
fpm <- fp |> left_join(rost, by = c("hhcode", "idc"))
cat("\nMerged rows missing a weight:", sum(is.na(fpm$weight)), "\n")
cat("Age range (should be ~15-49):", paste(range(fpm$age, na.rm = TRUE), collapse = "-"), "\n")

# ---- 2. Assign each user a SINGLE method (effectiveness hierarchy) ----
cur <- paste0("s4cq3", letters[1:10])
cat_map  <- c(a="Pill", b="IUD", c="Injectables", d="Implant", e="Male condom",
              f="Female sterilization", g="Other", h="Rhythm", i="Withdrawal", j="Other")
rank_map <- c(f=1, b=2, d=3, c=4, a=5, e=6, h=7, i=8, g=9, j=10)   # lower = wins

M <- sapply(cur, function(v) fpm[[v]] == 1); M[is.na(M)] <- FALSE
colnames(M) <- letters[1:10]
n_methods <- rowSums(M)
cat("\nUsers by # methods reported:\n"); print(table(n_methods[n_methods > 0]))

ranks <- rank_map[letters[1:10]]
assign_letter <- apply(M, 1, function(r) {
  if (!any(r)) return(NA_character_)
  ls <- letters[1:10][r]; ls[which.min(ranks[ls])]
})

lvls <- c("Female sterilization","IUD","Injectables","Implant",
          "Pill","Male condom","Withdrawal","Rhythm","Other")
fpm <- fpm |>
  mutate(user    = n_methods >= 1,
         method  = factor(unname(cat_map[assign_letter]), levels = lvls),
         mc      = factor(ifelse(is.na(method), NA, paste0("m", as.integer(method))),
                          levels = paste0("m", seq_along(lvls))),
         stratum = interaction(province, region, drop = TRUE))

cat("\nCurrently married women 15-49:", nrow(fpm),
    " | current users:", sum(fpm$user), "\n")

# ---- 3. Survey design -------------------------------------------------
options(survey.lonely.psu = "adjust")
des <- svydesign(ids = ~prcode, strata = ~stratum, weights = ~weight,
                 data = fpm, nest = TRUE)

tidy_mix <- function(sm, area, lv) {
  est <- coef(sm); ci <- confint(sm)
  tibble(area = area, mc = sub("^mc", "", names(est)),
         share = as.numeric(est)*100, lo = ci[,1]*100, hi = ci[,2]*100) |>
    mutate(method = factor(lv[as.integer(sub("m","",mc))], levels = lv)) |>
    select(area, method, share, lo, hi)
}

# ---- 4. ALL-METHOD mix (among all current users) ---------------------
des_u <- subset(des, user)
am <- bind_rows(
  tidy_mix(svymean(~mc, des_u, na.rm = TRUE), "NATIONAL (4 prov)", lvls),
  lapply(sort(unique(as_factor(fpm$province))), function(p) {
    tidy_mix(svymean(~mc, subset(des_u, as_factor(province) == p), na.rm = TRUE),
             as.character(p), lvls)
  }) |> bind_rows()
)
write.csv(am, "hies_provincial_all_method_mix.csv", row.names = FALSE)

# ---- 5. MODERN-METHOD mix (among modern users; matches PDHS choice) --
modern <- c("Female sterilization","IUD","Injectables","Implant","Pill","Male condom")
des_mod <- subset(des, user & method %in% modern)
mm <- bind_rows(
  tidy_mix(svymean(~mc, des_mod, na.rm = TRUE), "NATIONAL (4 prov)", lvls),
  lapply(sort(unique(as_factor(fpm$province))), function(p) {
    tidy_mix(svymean(~mc, subset(des_mod, as_factor(province) == p), na.rm = TRUE),
             as.character(p), lvls)
  }) |> bind_rows()
) |> filter(method %in% modern)
write.csv(mm, "hies_provincial_modern_mix.csv", row.names = FALSE)

# ---- 6. Show results --------------------------------------------------
cat("\n=== HIES 2024-25 ALL-METHOD mix (%) ===\n")
print(am |> mutate(across(c(share,lo,hi), \(x) round(x,1))), n = Inf)
cat("\n=== HIES 2024-25 MODERN-METHOD mix (%) ===\n")
print(mm |> mutate(across(c(share,lo,hi), \(x) round(x,1))), n = Inf)

# ---- 7. Report back ---------------------------------------------------
#   (1) the province labels + age range + multi-method table
#   (2) "currently married ... | current users" counts
#   (3) the two mix tables (national + 4 provinces)
# =====================================================================