# Extension analysis

library(brms)
library(posterior)
library(bayesplot)
library(ggplot2)
library(dplyr)   

main_prior <- c(
  prior(normal(0, 2),  class = "b"),
  prior(normal(0, 1),  class = "sd"),
  prior(student_t(3, 0, 2.5), class = "Intercept")
)

# ── Model E: Q49 life satisfaction ───────────────────────────────────────────
model_vars_q49 <- c("Q49","theta_hat","sex","age","education",
                    "income_decile","soc_class",
                    "urban_rural","region",
                    "inst_confidence","group_trust",
                    "corruption_officials")

model_df_q49 <- analysis_df |>
  select(all_of(model_vars_q49)) |>
  drop_na() |>
  mutate(
    Q49       = factor(Q49, levels = 1:10, ordered = TRUE),
    urban_rural = factor(urban_rural, labels = c("Rural","Urban")),
    theta_z   = scale(theta_hat)[,1],
    age_z     = scale(age)[,1],
    educ_z    = scale(education)[,1],
    income_z  = scale(income_decile)[,1],
    inst_z    = scale(inst_confidence)[,1],
    trust_z   = scale(group_trust)[,1],
    corrupt_z = scale(corruption_officials)[,1]
  )

cat(sprintf("Q49 model dataset: N = %d\n", nrow(model_df_q49)))

formula_ext <- bf(
  Q49 ~ theta_z + age_z + sex + educ_z + income_z +
         soc_class + urban_rural +
         inst_z + trust_z + corrupt_z +
         (1 | region)
)

set.seed(2024)
model_E_q49 <- brm(
  formula    = update(formula_ext, Q49 ~ .),
  data       = model_df_q49,
  family     = cumulative("logit"),
  prior      = main_prior,
  chains     = 4, iter = 2000, warmup = 1000, cores = 4,
  backend    = "rstan", seed = 2024,
  file       = "model_E_Q49",
  file_refit = "on_change"
)

cat("\n══ Model E (Q49 Life Satisfaction) fixed effects ══\n")
print(fixef(model_E_q49))

# ── Model F: Q46 happiness ────────────────────────────────────────────────────
model_vars_q46 <- gsub("Q49","Q46", model_vars_q49)

model_df_q46 <- analysis_df |>
  select(all_of(model_vars_q46)) |>
  drop_na() |>
  mutate(
    Q46       = factor(Q46, levels = 1:4, ordered = TRUE),
    urban_rural = factor(urban_rural, labels = c("Rural","Urban")),
    theta_z   = scale(theta_hat)[,1],
    age_z     = scale(age)[,1],
    educ_z    = scale(education)[,1],
    income_z  = scale(income_decile)[,1],
    inst_z    = scale(inst_confidence)[,1],
    trust_z   = scale(group_trust)[,1],
    corrupt_z = scale(corruption_officials)[,1]
  )

cat(sprintf("Q46 model dataset: N = %d\n", nrow(model_df_q46)))

set.seed(2024)
model_F_q46 <- brm(
  formula = bf(
    Q46 ~ theta_z + age_z + sex + educ_z + income_z +
           soc_class + urban_rural +
           inst_z + trust_z + corrupt_z +
           (1 | region)
  ),
  data       = model_df_q46,
  family     = cumulative("logit"),
  prior      = main_prior,
  chains     = 4, iter = 2000, warmup = 1000, cores = 4,
  backend    = "rstan", seed = 2024,
  file       = "model_F_Q46",
  file_refit = "on_change"
)

cat("\n══ Model F (Q46 Happiness) fixed effects ══\n")
print(fixef(model_F_q46))

# ── Comparison: theta_z coefficient across Q50, Q49, Q46 ─────────────────────
extract_theta <- function(model, outcome_label) {
  draws <- as_draws_df(model, variable = "b_theta_z")
  data.frame(
    outcome = outcome_label,
    mean    = mean(draws$b_theta_z),
    lo_95   = quantile(draws$b_theta_z, 0.025),
    hi_95   = quantile(draws$b_theta_z, 0.975),
    lo_50   = quantile(draws$b_theta_z, 0.25),
    hi_50   = quantile(draws$b_theta_z, 0.75)
  )
}

theta_comparison <- bind_rows(
  extract_theta(model_D1,    "Q50 Financial\nSatisfaction"),
  extract_theta(model_E_q49, "Q49 Life\nSatisfaction"),
  extract_theta(model_F_q46, "Q46 Happiness")
)

cat("\n══ Deprivation (theta_z) coefficient comparison ══\n")
print(theta_comparison)

# ── Coefficient comparison plot ───────────────────────────────────────────────
p_compare <- ggplot(theta_comparison,
                    aes(x = outcome, y = mean, ymin = lo_95, ymax = hi_95)) +
  geom_pointrange(size = 0.8, colour = "#2c7bb6") +
  geom_linerange(aes(ymin = lo_50, ymax = hi_50), size = 2,
                 colour = "#2c7bb6", alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  labs(title = "Effect of Latent Deprivation on Wellbeing Outcomes",
       subtitle = "Posterior mean with 50% and 95% credible intervals",
       x = NULL, y = "Log-odds coefficient (theta_z)") +
  theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig10_theta_comparison.pdf",
                                  p_compare, width = 6, height = 5))

cat("Extension models complete. Figure saved to figures/fig10_theta_comparison.pdf\n")

dir.create("tables", showWarnings = FALSE)
write.csv(theta_comparison, "tables/theta_comparison.csv", row.names = FALSE)
cat("Saved: tables/theta_comparison.csv\n")
