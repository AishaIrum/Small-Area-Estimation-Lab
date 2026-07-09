library(dplyr); library(survey); library(tidyr)

# province name — FATA now folded into KP
prov_name <- function(x) recode(as.character(x),
  punjab="Punjab", sindh="Sindh", kpk="KP", balochistan="Balochistan",
  fata="KP",                                  # <-- FATA merged into KP
  gb="Gilgit-Baltistan", ict="ICT", ajk="AJK")

# a KP-merged region key for the survey design (fata -> kpk)
cpr_df <- cpr_df |>
  mutate(region_m = factor(ifelse(as.character(region) == "fata", "kpk",
                                  as.character(region))))

# refresh the province column on the district table using the merged mapping
lut <- cpr_df |> distinct(sdist, region) |>
  mutate(sdist = as.character(sdist), province = prov_name(region)) |>
  select(sdist, province)
district_cpr <- district_cpr |>
  select(-any_of("province")) |>
  left_join(lut, by = "sdist") |>
  relocate(province, .after = sdist)

options(survey.lonely.psu = "adjust")
des <- svydesign(ids = ~psu, strata = ~strata, weights = ~weight,
                 data = cpr_df, nest = TRUE)

mk_total <- function(design, sdist_lab, prov_lab, nw) {
  a <- svymean(~any_use, design, na.rm = TRUE)
  m <- svymean(~modern_use, design, na.rm = TRUE)
  cpr <- coef(a)*100; se1 <- SE(a)*100; mcpr <- coef(m)*100; se2 <- SE(m)*100
  cl<-pmax(0,cpr-1.96*se1); ch<-pmin(100,cpr+1.96*se1)
  ml<-pmax(0,mcpr-1.96*se2); mh<-pmin(100,mcpr+1.96*se2)
  tibble(sdist=sdist_lab, province=prov_lab, n_women=nw,
    cpr_sae=round(cpr,1),  cpr_sae_lo=round(cl,1),  cpr_sae_hi=round(ch,1),
    cpr_dir=round(cpr,1),  cpr_dir_lo=round(cl,1),  cpr_dir_hi=round(ch,1),
    mcpr_sae=round(mcpr,1),mcpr_sae_lo=round(ml,1), mcpr_sae_hi=round(mh,1),
    mcpr_dir=round(mcpr,1),mcpr_dir_lo=round(ml,1), mcpr_dir_hi=round(mh,1),
    tier="— PROVINCE TOTAL —")
}

# province order using the MERGED region key
order_reg <- intersect(c("punjab","sindh","kpk","balochistan","ict","gb","ajk"),
                       as.character(unique(cpr_df$region_m)))

blocks <- lapply(order_reg, function(rg) {
  pn <- prov_name(rg)
  bind_rows(
    district_cpr |> filter(province == pn) |> arrange(desc(cpr_sae)),
    mk_total(subset(des, as.character(region_m) == rg),
             paste0(pn, " — TOTAL"), pn, sum(as.character(cpr_df$region_m) == rg))
  )
})

# national = 6 regions, but now KP already includes FATA
natreg <- setdiff(order_reg, c("gb","ajk"))
nat <- mk_total(subset(des, as.character(region_m) %in% natreg),
                "NATIONAL (excl. AJK/GB)", "NATIONAL",
                sum(as.character(cpr_df$region_m) %in% natreg))

combined <- bind_rows(nat, bind_rows(blocks))
writexl::write_xlsx(combined, "district_cpr_mcpr_with_totals.xlsx")
cat("Written. KP now includes FATA. Provinces:", length(order_reg), "\n")