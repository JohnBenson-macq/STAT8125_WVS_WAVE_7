# Three sensitivity analyses, all using fast frequentist models:
#   A. Proportional-odds (PO) assumption test on full Model D-freq
#   B. Age nonlinearity: linear vs quadratic age term
#   C. Deprivation measurement robustness: additive score vs severe-count vs latent theta

library(ordinal)
library(MASS)
library(dplyr)
library(tidyr)

analysis_df <- readRDS("data/analysis_df_theta.rds")
dir.create("tables", showWarnings = FALSE)

# ── A. Proportional-odds assumption ───────────────────────────────────────────
modelD_freq <- readRDS("models/modelD_freq.rds")

po_test <- tryCatch(
  ordinal::nominal_test(modelD_freq),
  error = function(e) {
    cat("nominal_test failed:", conditionMessage(e), "\n")
    NULL
  }
)

if (!is.null(po_test)) {
  po_tbl <- as.data.frame(po_test)
  write.csv(po_tbl, "tables/po_test_modelD.csv")
  cat("PO test saved: tables/po_test_modelD.csv\n")
}

# ── B. Age nonlinearity ────────────────────────────────────────────────────────
ins_vars <- c("Q50","deprivation_score","sex","age","education",
              "income_decile","region","urban_rural",
              "Q52","Q56","Q142","Q143","soc_class")

df_nl <- analysis_df |>
  select(all_of(ins_vars)) |>
  drop_na() |>
  mutate(Q50  = factor(Q50, ordered = TRUE),
         age2 = age^2)

m_lin <- MASS::polr(
  Q50 ~ deprivation_score + sex + age + education +
    income_decile + factor(urban_rural) + region +
    Q52 + Q56 + Q142 + Q143 + soc_class,
  data = df_nl, Hess = TRUE)

m_quad <- MASS::polr(
  Q50 ~ deprivation_score + sex + age + age2 + education +
    income_decile + factor(urban_rural) + region +
    Q52 + Q56 + Q142 + Q143 + soc_class,
  data = df_nl, Hess = TRUE)

age_tbl <- data.frame(
  Model       = c("Linear age", "Quadratic age"),
  AIC         = round(c(AIC(m_lin), AIC(m_quad)), 1),
  Depriv_coef = round(c(coef(summary(m_lin))["deprivation_score","Value"],
                        coef(summary(m_quad))["deprivation_score","Value"]), 3),
  Depriv_SE   = round(c(coef(summary(m_lin))["deprivation_score","Std. Error"],
                        coef(summary(m_quad))["deprivation_score","Std. Error"]), 3)
)
write.csv(age_tbl, "tables/age_nonlinearity.csv", row.names = FALSE)
cat("Age nonlinearity saved: tables/age_nonlinearity.csv\n")

# ── C. Measurement robustness ─────────────────────────────────────────────────
base_covs <- c("sex","age","education","income_decile",
               "region","urban_rural","soc_class",
               "inst_confidence","group_trust")

fit_robust <- function(df, depvar) {
  fmla <- as.formula(paste0(
    "factor(Q50, ordered=TRUE) ~ ", depvar,
    " + sex + age + education + income_decile",
    " + factor(urban_rural) + region + soc_class",
    " + inst_confidence + group_trust"
  ))
  vars <- c("Q50", depvar, base_covs)
  d    <- df[, vars] |> drop_na()
  list(model = MASS::polr(fmla, data = d, Hess = TRUE), n = nrow(d))
}

r_sum  <- fit_robust(analysis_df, "deprivation_score")
r_sev  <- fit_robust(analysis_df, "deprivation_severe")
r_lat  <- fit_robust(analysis_df, "theta_hat")

# ── Non-cash deprivation index (Q54 excluded) ──────────────────────────────────
# Q54 ("went without cash income") is conceptually adjacent to financial
# satisfaction (Q50).  This check tests whether the deprivation effect persists
# when Q54 is excluded, using only Q51 (food) + Q53 (medicine) + Q55 (shelter).
analysis_df$deprivation_no_cash <- with(analysis_df, Q51 + Q53 + Q55)  # range 3-12

r_noc  <- fit_robust(analysis_df, "deprivation_no_cash")

get_row <- function(fit, depvar, label) {
  cf <- coef(summary(fit$model))
  data.frame(
    Measure   = label,
    N         = fit$n,
    Coef      = round(cf[depvar, "Value"],       3),
    SE        = round(cf[depvar, "Std. Error"],  3)
  )
}

meas_tbl <- rbind(
  get_row(r_sum, "deprivation_score",  "Additive score (4-16)"),
  get_row(r_sev, "deprivation_severe", "Severe-count (0-4)"),
  get_row(r_lat, "theta_hat",          "Latent theta (IRT)"),
  get_row(r_noc, "deprivation_no_cash","Non-cash index: Q51+Q53+Q55 (3-12)")
)
write.csv(meas_tbl, "tables/measurement_sensitivity.csv", row.names = FALSE)
cat("Measurement robustness saved: tables/measurement_sensitivity.csv\n")
cat("Sensitivity checks complete.\n")
