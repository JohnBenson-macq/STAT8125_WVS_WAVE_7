# Frequentist cumulative logit models.

library(dplyr)
library(ordinal)  
library(MASS)     

make_ord <- function(df, outcome = "Q50") {
  df[[outcome]] <- factor(df[[outcome]], ordered = TRUE)
  df
}

# ── Complete-case subsets ─────────────────────────────────────────────────────
core_vars <- c("Q50","deprivation_score","sex","age","education",
               "income_decile","region","urban_rural")
ins_vars  <- c(core_vars, "Q52","Q56","Q142","Q143","soc_class")
inst_vars <- c(ins_vars,  "inst_confidence","group_trust","Q57")

df_core <- make_ord(drop_na(analysis_df[, core_vars]))
df_ins  <- make_ord(drop_na(analysis_df[, ins_vars]))
df_inst <- make_ord(drop_na(analysis_df[, inst_vars]))

cat(sprintf("N: core=%d, +insecurity=%d, +institutional=%d\n",
            nrow(df_core), nrow(df_ins), nrow(df_inst)))

# ── Model A: simple deprivation score OLS (benchmark sanity check) ────────────
df_ols <- analysis_df |>
  filter(!is.na(Q50), !is.na(deprivation_score),
         !is.na(sex), !is.na(age), !is.na(income_decile))
modelA <- lm(Q50 ~ deprivation_score + sex + age + income_decile + region,
             data = df_ols)

cat("\n══ Model A (OLS benchmark) ══\n")
print(summary(modelA)$coefficients[1:6, , drop = FALSE])
cat(sprintf("  R² = %.3f, N = %d\n", summary(modelA)$r.squared, nrow(df_ols)))

# ── Model B: baseline ordinal (deprivation + demographics) ───────────────────
modelB <- clm(Q50 ~ deprivation_score + sex + age + education +
                income_decile + factor(urban_rural) + region,
              data = df_core,
              link = "logit")

cat("\n══ Model B (ordinal CLM — core) ══\n")
print(summary(modelB)$coefficients)
cat(sprintf("  AIC = %.1f, N = %d\n", AIC(modelB), nrow(df_core)))

# ── Model C: richer ordinal (add insecurity + institutional) ──────────────────
modelC <- clm(Q50 ~ deprivation_score + sex + age + education +
                income_decile + factor(urban_rural) + region +
                Q52 + Q56 + Q142 + Q143 + soc_class,
              data = df_ins,
              link = "logit")

cat("\n══ Model C (ordinal CLM — +insecurity) ══\n")
print(summary(modelC)$coefficients)
cat(sprintf("  AIC = %.1f, N = %d\n", AIC(modelC), nrow(df_ins)))

# ── Model D (frequentist): add institutional confidence ───────────────────────
modelD_freq <- clm(Q50 ~ deprivation_score + sex + age + education +
                     income_decile + factor(urban_rural) + region +
                     Q52 + Q56 + Q142 + Q143 + soc_class +
                     inst_confidence + group_trust + Q57,
                   data = df_inst,
                   link = "logit")

cat("\n══ Model D-freq (ordinal CLM — +institutional) ══\n")
print(summary(modelD_freq)$coefficients)
cat(sprintf("  AIC = %.1f, N = %d\n", AIC(modelD_freq), nrow(df_inst)))

# ── AIC comparison ────────────────────────────────────────────────────────────
cat("\n══ AIC comparison ══\n")
cat(sprintf("  Model B: %.1f\n  Model C: %.1f\n  Model D: %.1f\n",
            AIC(modelB), AIC(modelC), AIC(modelD_freq)))

# ── Proportional odds test for Model B ───────────────────────────────────────
cat("\n══ Nominal test (PO assumption) for Model B ══\n")
po_B <- tryCatch(
  nominal_test(modelB),
  error = function(e) { cat("  nominal_test failed:", conditionMessage(e), "\n"); NULL }
)
if (!is.null(po_B)) print(po_B)

cat("\nBenchmark models complete.\n")

# ── Persist model objects and AIC table ──────────────────────────────────────
dir.create("models", showWarnings = FALSE)
saveRDS(modelB,      "models/modelB.rds")
saveRDS(modelC,      "models/modelC.rds")
saveRDS(modelD_freq, "models/modelD_freq.rds")

dir.create("tables", showWarnings = FALSE)
aic_table <- data.frame(
  model = c("B", "C", "D"),
  AIC   = c(AIC(modelB), AIC(modelC), AIC(modelD_freq))
)
write.csv(aic_table, "tables/aic_comparison.csv", row.names = FALSE)

coefD <- as.data.frame(coef(summary(modelD_freq)))
coefD$term <- rownames(coefD)
rownames(coefD) <- NULL
coefD <- coefD[!grepl("^[0-9]", coefD$term), ]        # drop threshold rows
coefD <- coefD[, c("term", "Estimate", "Std. Error", "z value", "Pr(>|z|)")]
write.csv(coefD, "tables/coefD_freq.csv", row.names = FALSE)

if (!is.null(po_B)) {
  write.csv(as.data.frame(po_B), "tables/po_test_modelB.csv")
  cat("Saved: tables/po_test_modelB.csv\n")
}

cat("Saved: models/modelB.rds, modelC.rds, modelD_freq.rds\n")
cat("Saved: tables/aic_comparison.csv\n")
cat("Saved: tables/coefD_freq.csv\n")
