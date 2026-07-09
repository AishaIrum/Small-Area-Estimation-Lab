#     which is the standard base for method mix.
ir |> tabyl(v502)
 
# 4e. Weight sanity check. v005 is a big integer; the real weight is
#     v005 / 1,000,000 (we'll apply that in a later step).
summary(ir$v005)
 
# 4f. Age groups (v013): confirm the 15-49 range (codes 1 through 7).
ir |> tabyl(v013)
 
# ---- 5. Report back to me -------------------------------------------
# Paste me:
#   (1) the dim() result  (rows x cols)
#   (2) the TRUE/FALSE table from step 3
#   (3) the count of distinct districts from step 4a
#   (4) the v312 table from 4b  (so we agree on the "not using" code)
#
# Once we've seen this, we move to:
#   Step 3 - lock down the population base + the "current user" definition
#   Step 4 - count actual users PER DISTRICT (the make-or-break table)
# =====================================================================
 