# Assemble the analysis-ready data.
# Builds:
#   - deprivation_score: simple sum of Q51+Q53+Q54+Q55 (range 4–16, higher=worse)
#   - deprivation_severe: count of items scored 4 (Often deprived)
#   - analysis_df: final variable set with labelled columns

library(dplyr)

# ── Build deprivation scores ──────────────────────────────────────────────────
recoded_df <- recoded_df |>
  mutate(
    deprivation_score  = Q51_r + Q53_r + Q54_r + Q55_r,          # 4–16
    deprivation_severe = (Q51_r == 4L) + (Q53_r == 4L) +
                         (Q54_r == 4L) + (Q55_r == 4L)            # 0–4
  )

# ── Institutional composite scores ───────────────────────────────────────────
# Built here for convenience; used in models 5–7
recoded_df <- recoded_df |>
  rowwise() |>
  mutate(
    # Mean institutional confidence (courts, govt, parties, parliament, civil service, police)
    inst_confidence = mean(c(Q68_r, Q69_r, Q70_r, Q71_r, Q72_r, Q73_r), na.rm = TRUE),
    inst_confidence = ifelse(is.nan(inst_confidence), NA_real_, inst_confidence),

    # Mean trust in groups (Q58–Q63)
    group_trust = mean(c(Q58_r, Q59_r, Q60_r, Q61_r, Q62_r, Q63_r), na.rm = TRUE),
    group_trust = ifelse(is.nan(group_trust), NA_real_, group_trust),

    # Mean corruption perception (Q113–Q117)
    corruption_officials = mean(c(Q113_r, Q114_r, Q115_r, Q116_r, Q117_r), na.rm = TRUE),
    corruption_officials = ifelse(is.nan(corruption_officials), NA_real_, corruption_officials)
  ) |>
  ungroup()

# ── Select final variable set ─────────────────────────────────────────────────
analysis_df <- recoded_df |>
  select(
    # Outcomes
    Q50 = Q50_r, Q49 = Q49_r, Q46 = Q46_r,

    # Core deprivation
    Q51 = Q51_r, Q53 = Q53_r, Q54 = Q54_r, Q55 = Q55_r,
    deprivation_score, deprivation_severe,

    # Related insecurity
    Q52 = Q52_r, Q56 = Q56_r, Q142 = Q142_r, Q143 = Q143_r,

    # Social trust
    Q57 = Q57_r, group_trust,

    # Institutional confidence block
    Q68 = Q68_r, Q69 = Q69_r, Q70 = Q70_r, Q71 = Q71_r,
    Q72 = Q72_r, Q73 = Q73_r, Q77 = Q77_r, Q78 = Q78_r,
    inst_confidence,

    # Corruption / governance
    Q112 = Q112_r, Q118 = Q118_r, Q120 = Q120_r,
    corruption_officials,
    Q250 = Q250_r, Q251 = Q251_r, Q252 = Q252_r, Q293 = Q293_r,

    # Economic controls
    employment = Q279_r, fin_buffer = Q286_r,
    soc_class = Q287_r, income_decile = Q288_r,
    chief_earner = Q285_r,

    # Demographics
    sex = Q260_r, age = Q262_r, hhsize = Q270_r,
    marital = Q273_r, n_children = Q274_r,
    education = Q275_r, born_country = Q263_r,

    # Geography
    region, urban_rural, townsize
  )

# ── Missingness audit by block ────────────────────────────────────────────────
blocks <- list(
  outcomes    = c("Q50", "Q49", "Q46"),
  deprivation = c("Q51", "Q53", "Q54", "Q55"),
  insecurity  = c("Q52", "Q56", "Q142", "Q143"),
  trust       = c("Q57", "group_trust"),
  institution = c("inst_confidence"),
  corruption  = c("corruption_officials", "Q112", "Q120"),
  governance  = c("Q250", "Q251", "Q252", "Q293"),
  economic    = c("employment", "fin_buffer", "soc_class", "income_decile"),
  demographic = c("sex", "age", "hhsize", "marital", "n_children", "education"),
  geography   = c("region", "urban_rural")
)

cat("\n-- Missingness by block --\n")
for (b in names(blocks)) {
  vars <- intersect(blocks[[b]], names(analysis_df))
  pct  <- sapply(vars, function(v) mean(is.na(analysis_df[[v]])) * 100)
  cat(sprintf("  %-14s: %s\n", b,
    paste(sprintf("%s=%.1f%%", vars, pct), collapse = ", ")))
}

# ── N available per progressive model ────────────────────────────────────────
core_vars  <- c("Q50","deprivation_score","sex","age","income_decile","education","region","urban_rural")
ins_vars   <- c(core_vars, "Q52","Q56","Q142","Q143","fin_buffer","soc_class")
inst_vars  <- c(ins_vars,  "inst_confidence","group_trust","Q57")
corr_vars  <- c(inst_vars, "corruption_officials","Q112","Q120","Q252")

n_core  <- sum(complete.cases(analysis_df[, core_vars]))
n_ins   <- sum(complete.cases(analysis_df[, ins_vars]))
n_inst  <- sum(complete.cases(analysis_df[, inst_vars]))
n_corr  <- sum(complete.cases(analysis_df[, corr_vars]))

cat(sprintf("\nComplete cases -- core: %d | +insecurity: %d | +inst: %d | +corruption: %d\n",
            n_core, n_ins, n_inst, n_corr))

cat("\n-- Deprivation score distribution --\n")
print(summary(analysis_df$deprivation_score))

cat("\n-- Region x urban/rural --\n")
print(table(analysis_df$region, analysis_df$urban_rural, useNA = "ifany",
            dnn = c("Region", "Urban=1/Rural=0")))

cat("\nBuild complete. Objects 'analysis_df' and 'recoded_df' available.\n")

dir.create("data",   showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)
saveRDS(analysis_df, "data/analysis_df.rds")

miss_summary <- analysis_df |>
  dplyr::summarise(dplyr::across(dplyr::everything(), ~mean(is.na(.)) * 100)) |>
  tidyr::pivot_longer(dplyr::everything(),
                      names_to  = "variable",
                      values_to = "pct_missing") |>
  dplyr::filter(pct_missing > 0) |>
  dplyr::arrange(dplyr::desc(pct_missing))
write.csv(miss_summary, "tables/missingness_summary.csv", row.names = FALSE)

cat("Saved: data/analysis_df.rds\n")
cat("Saved: tables/missingness_summary.csv\n")
