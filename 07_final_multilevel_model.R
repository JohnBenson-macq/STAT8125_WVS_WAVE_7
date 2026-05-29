# Bayesian multilevel ordinal regression.

library(brms)
library(posterior)
library(bayesplot)
library(dplyr)   

# ── Prepare modelling data ────────────────────────────────────────────────────
model_vars <- c("Q50","theta_hat","sex","age","education",
                "income_decile","soc_class",
                "urban_rural","region",
                "inst_confidence","group_trust",
                "corruption_officials")

model_df <- analysis_df |>
  select(all_of(model_vars)) |>
  drop_na() |>
  mutate(
    Q50       = factor(Q50, levels = 1:10, ordered = TRUE),
    urban_rural = factor(urban_rural, labels = c("Rural","Urban")),
    # Centre continuous predictors for MCMC efficiency
    theta_z   = scale(theta_hat)[,1],
    age_z     = scale(age)[,1],
    educ_z    = scale(education)[,1],
    income_z  = scale(income_decile)[,1],
    inst_z    = scale(inst_confidence)[,1],
    trust_z   = scale(group_trust)[,1],
    corrupt_z = scale(corruption_officials)[,1]
  )

cat(sprintf("Final model dataset: N = %d\n", nrow(model_df)))

# ── Priors ────────────────────────────────────────────────────────────────────
main_prior <- c(
  prior(normal(0, 2),    class = "b"),
  prior(normal(0, 1),    class = "sd"),
  prior(dirichlet(1),    class = "simo", coef = "moeduc_z1")  # only if monotonic
)

main_prior <- c(
  prior(normal(0, 2),  class = "b"),
  prior(normal(0, 1),  class = "sd"),
  prior(student_t(3, 0, 2.5), class = "Intercept")
)

# ── Model D1: region random intercept ────────────────────────────────────────
formula_D1 <- bf(
  Q50 ~ theta_z + age_z + sex + educ_z + income_z +
         soc_class + urban_rural +
         inst_z + trust_z + corrupt_z +
         (1 | region)
)

set.seed(2024)
model_D1 <- brm(
  formula     = formula_D1,
  data        = model_df,
  family      = cumulative("logit"),
  prior       = main_prior,
  chains      = 4,
  iter        = 2000,
  warmup      = 1000,
  cores       = 4,
  backend     = "rstan",
  seed        = 2024,
  file        = "model_D1_Q50",
  file_refit  = "on_change"
)

cat("\n══ Model D1 fixed effects ══\n")
print(fixef(model_D1))

cat("\n══ Model D1 random effects (region SD) ══\n")
print(VarCorr(model_D1))

# ── Model D2: random slope of theta by region ─────────────────────────────────
formula_D2 <- bf(
  Q50 ~ theta_z + age_z + sex + educ_z + income_z +
         soc_class + urban_rural +
         inst_z + trust_z + corrupt_z +
         (1 + theta_z | region)
)

set.seed(2025)
model_D2 <- brm(
  formula     = formula_D2,
  data        = model_df,
  family      = cumulative("logit"),
  prior       = main_prior,
  chains      = 4,
  iter        = 2000,
  warmup      = 1000,
  cores       = 4,
  backend     = "rstan",
  seed        = 2025,
  file        = "model_D2_Q50_slope",
  file_refit  = "on_change"
)

cat("\n══ Model D2 fixed effects ══\n")
print(fixef(model_D2))

cat("\n══ Model D2 random effects ══\n")
print(VarCorr(model_D2))

# ── Model comparison via LOO ──────────────────────────────────────────────────
loo_D1 <- loo(model_D1)
loo_D2 <- loo(model_D2)
cat("\n══ LOO comparison D1 vs D2 ══\n")
print(loo_compare(loo_D1, loo_D2))

# ── Posterior predictive checks ───────────────────────────────────────────────
dir.create("figures", showWarnings = FALSE)
pp7 <- pp_check(model_D1, ndraws = 50)
suppressMessages(ggplot2::ggsave("figures/fig7_ppcheck_D1.pdf", pp7,
                                  width = 8, height = 5))

# ── Credible interval plot for main effects ───────────────────────────────────
p_coef <- mcmc_intervals(
  as_draws_df(model_D1),
  pars = c("b_theta_z","b_sex","b_age_z","b_educ_z","b_income_z",
           "b_inst_z","b_trust_z","b_corrupt_z")
) +
  labs(title = "Model D1: Posterior credible intervals",
       subtitle = "Q50 Financial Satisfaction") +
  theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig8_coef_D1.pdf", p_coef,
                                  width = 7, height = 5))

# ── Regional random effects plot ──────────────────────────────────────────────
re_region <- ranef(model_D1)$region[, , "Intercept"]
re_df <- as.data.frame(re_region) |>
  tibble::rownames_to_column("region") |>
  rename(est = Estimate, lo = Q2.5, hi = Q97.5)

p_re <- ggplot(re_df, aes(x = reorder(region, est), y = est, ymin = lo, ymax = hi)) +
  geom_pointrange(colour = "#2c7bb6") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(title = "Regional random intercepts (Model D1)",
       x = NULL, y = "Effect on log-odds of higher Q50") +
  theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig9_region_ranef.pdf", p_re,
                                  width = 6, height = 5))

cat("Final multilevel model complete.\n")

dir.create("tables", showWarnings = FALSE)

fixef_D1 <- as.data.frame(fixef(model_D1)) |>
  tibble::rownames_to_column("Parameter") |>
  dplyr::filter(!grepl("^Intercept\\[", Parameter)) |>
  dplyr::mutate(dplyr::across(where(is.numeric), ~ round(., 3)))
write.csv(fixef_D1, "tables/fixef_D1.csv", row.names = FALSE)

write.csv(re_df, "tables/region_ranef.csv", row.names = FALSE)

loo_comp_df <- as.data.frame(loo_compare(loo_D1, loo_D2))
write.csv(loo_comp_df, "tables/loo_D1_D2.csv")

cat("Saved: tables/fixef_D1.csv, tables/region_ranef.csv, tables/loo_D1_D2.csv\n")
