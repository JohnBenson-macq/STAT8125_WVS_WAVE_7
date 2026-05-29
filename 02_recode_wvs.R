# Recode all analysis variables to ordered integers using utils_recode.R helpers.

source("~/STAT8125/utils_recode.R")

recoded_df <- raw_df  # start from raw

# ── Outcomes ──────────────────────────────────────────────────────────────────
recoded_df$Q46_r  <- recode_q46(raw_df$Q46)   # 1–4, higher = happier
recoded_df$Q49_r  <- recode_10pt(raw_df$Q49)  # 1–10, higher = more satisfied
recoded_df$Q50_r  <- recode_10pt(raw_df$Q50)  # 1–10, higher = more satisfied (PRIMARY)

# ── Deprivation block (higher = worse deprivation) ───────────────────────────
recoded_df$Q51_r  <- recode_deprivation(raw_df$Q51)  # food
recoded_df$Q52_r  <- recode_deprivation(raw_df$Q52)  # unsafe from crime
recoded_df$Q53_r  <- recode_deprivation(raw_df$Q53)  # medicine
recoded_df$Q54_r  <- recode_deprivation(raw_df$Q54)  # cash income
recoded_df$Q55_r  <- recode_deprivation(raw_df$Q55)  # safe shelter

# ── Related insecurity ───────────────────────────────────────────────────────
recoded_df$Q56_r  <- recode_q56(raw_df$Q56)        # living standard vs parents (1=Worse, 3=Better)
recoded_df$Q142_r <- recode_worry(raw_df$Q142)     # job loss worry
recoded_df$Q143_r <- recode_worry(raw_df$Q143)     # children's education worry

# ── Social trust ─────────────────────────────────────────────────────────────
recoded_df$Q57_r  <- recode_q57(raw_df$Q57)
recoded_df$Q58_r  <- recode_trust(raw_df$Q58)
recoded_df$Q59_r  <- recode_trust(raw_df$Q59)
recoded_df$Q60_r  <- recode_trust(raw_df$Q60)
recoded_df$Q61_r  <- recode_trust(raw_df$Q61)
recoded_df$Q62_r  <- recode_trust(raw_df$Q62)
recoded_df$Q63_r  <- recode_trust(raw_df$Q63)

# ── Institutional confidence (theory-driven subset) ──────────────────────────
recoded_df$Q68_r  <- recode_confidence(raw_df$Q68)
recoded_df$Q69_r  <- recode_confidence(raw_df$Q69)
recoded_df$Q70_r  <- recode_confidence(raw_df$Q70)
recoded_df$Q71_r  <- recode_confidence(raw_df$Q71)
recoded_df$Q72_r  <- recode_confidence(raw_df$Q72)
recoded_df$Q73_r  <- recode_confidence(raw_df$Q73)
recoded_df$Q77_r  <- recode_confidence(raw_df$Q77)
recoded_df$Q78_r  <- recode_confidence(raw_df$Q78)

# ── Corruption / governance ───────────────────────────────────────────────────
recoded_df$Q112_r <- recode_10pt_corrupt(raw_df$Q112)
recoded_df$Q113_r <- recode_corruption_officials(raw_df$Q113)
recoded_df$Q114_r <- recode_corruption_officials(raw_df$Q114)
recoded_df$Q115_r <- recode_corruption_officials(raw_df$Q115)
recoded_df$Q116_r <- recode_corruption_officials(raw_df$Q116)
recoded_df$Q117_r <- recode_corruption_officials(raw_df$Q117)
recoded_df$Q118_r <- recode_q118(raw_df$Q118)
recoded_df$Q120_r <- recode_10pt_corrupt(raw_df$Q120)

# Q224–Q228 election fairness items
for (q in paste0("Q", 224:228)) {
  recoded_df[[paste0(q, "_r")]] <- recode_election(raw_df[[q]])
}

recoded_df$Q250_r <- recode_10pt_democracy(raw_df$Q250)
recoded_df$Q251_r <- recode_10pt_democracy(raw_df$Q251)
recoded_df$Q252_r <- recode_q252(raw_df$Q252)
recoded_df$Q293_r <- recode_10pt_democracy(raw_df$Q293)  # political system satisfaction

# ── Household economic controls ───────────────────────────────────────────────
recoded_df$Q279_r <- recode_employment(raw_df$Q279)
recoded_df$Q286_r <- recode_q286(raw_df$Q286)
recoded_df$Q287_r <- recode_q287(raw_df$Q287)
recoded_df$Q288_r <- recode_q288(raw_df$Q288)

# Q281 occupation – keep as factor (too many categories for ordinal)
recoded_df$Q281_r <- factor(na_wvs(raw_df$Q281))
# Q284 sector – factor
recoded_df$Q284_r <- factor(na_wvs(raw_df$Q284))
# Q285 chief wage earner – binary
recoded_df$Q285_r <- ifelse(na_wvs(raw_df$Q285) == "Yes", 1L, 0L)

# ── Demographics ──────────────────────────────────────────────────────────────
recoded_df$Q260_r <- recode_sex(raw_df$Q260)
recoded_df$Q262_r <- recode_age(raw_df$Q262)
recoded_df$Q270_r <- recode_hhsize(raw_df$Q270)
recoded_df$Q273_r <- recode_marital(raw_df$Q273)
recoded_df$Q274_r <- recode_children(raw_df$Q274)
recoded_df$Q275_r <- recode_education(raw_df$Q275)
recoded_df$Q289_r <- factor(na_wvs(raw_df$Q289))   # religion, factor
recoded_df$Q290_r <- factor(na_wvs(raw_df$Q290))   # ethnicity, factor
recoded_df$Q263_r <- recode_born_country(raw_df$Q263)

# ── Geography ─────────────────────────────────────────────────────────────────
recoded_df$region     <- factor(trimws(raw_df$N_REGION_ISO))
recoded_df$urban_rural <- recode_urban(raw_df$H_URBRURAL)
recoded_df$townsize   <- factor(trimws(raw_df$G_TOWNSIZE2))

# ── Economic value scales ─────────────────────────────────────────────────────
recoded_df$Q106_r <- recode_10pt_values(raw_df$Q106)
recoded_df$Q107_r <- recode_10pt_values(raw_df$Q107)

# ── Validation snapshot ───────────────────────────────────────────────────────
cat("\n-- Outcome distributions --\n")
print(table(recoded_df$Q50_r, useNA = "ifany"))
print(table(recoded_df$Q46_r, useNA = "ifany"))

cat("\n-- Deprivation items (higher=worse) --\n")
for (q in c("Q51_r","Q53_r","Q54_r","Q55_r")) {
  cat(q, ": "); print(table(recoded_df[[q]], useNA = "ifany"))
}

cat("\nRecoding complete. Object 'recoded_df' available.\n")

dir.create("data", showWarnings = FALSE)
saveRDS(recoded_df, "data/recoded_df.rds")
cat("Saved: data/recoded_df.rds\n")
