# Test whether the deprivation effect on financial satisfaction differs by

library(brms)
library(posterior)
library(bayesplot)
library(dplyr)

analysis_df <- readRDS("data/analysis_df_theta.rds")

model_vars <- c("Q50","theta_hat","sex","age","education",
                "income_decile","soc_class",
                "urban_rural","region",
                "inst_confidence","group_trust",
                "corruption_officials")

model_df <- analysis_df |>
  select(all_of(model_vars)) |>
  drop_na() |>
  mutate(
    Q50         = factor(Q50, levels = 1:10, ordered = TRUE),
    urban_rural = factor(urban_rural, labels = c("Rural","Urban")),
    theta_z     = scale(theta_hat)[,1],
    age_z       = scale(age)[,1],
    educ_z      = scale(education)[,1],
    income_z    = scale(income_decile)[,1],
    inst_z      = scale(inst_confidence)[,1],
    trust_z     = scale(group_trust)[,1],
    corrupt_z   = scale(corruption_officials)[,1]
  )

main_prior <- c(
  prior(normal(0, 2),          class = "b"),
  prior(normal(0, 1),          class = "sd"),
  prior(student_t(3, 0, 2.5),  class = "Intercept")
)

# ── Model D3: D1 + theta_z x urban_rural ─────────────────────────────────────
formula_D3 <- bf(
  Q50 ~ theta_z * urban_rural + age_z + sex + educ_z + income_z +
         soc_class +
         inst_z + trust_z + corrupt_z +
         (1 | region)
)

set.seed(2024)
model_D3 <- brm(
  formula    = formula_D3,
  data       = model_df,
  family     = cumulative("logit"),
  prior      = main_prior,
  chains     = 4, iter = 2000, warmup = 1000, cores = 4,
  backend    = "rstan", seed = 2024,
  file       = "model_D3_interaction",
  file_refit = "on_change"
)

cat("\n-- Model D3 (interaction) fixed effects --\n")
print(fixef(model_D3))

# ── LOO comparison D1 vs D3 ───────────────────────────────────────────────────
model_D1 <- readRDS("model_D1_Q50.rds")
loo_D1   <- loo(model_D1)
loo_D3   <- loo(model_D3)
loo_comp <- loo_compare(loo_D1, loo_D3)
cat("\n-- LOO comparison D1 vs D3 --\n")
print(loo_comp)

dir.create("tables",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

loo_tbl <- as.data.frame(loo_comp)
write.csv(loo_tbl, "tables/loo_D1_D3_interaction.csv")

# Key coefficients: theta_z main effect, urban_rural, and interaction
int_pars <- c("b_theta_z", "b_urban_ruralUrban", "b_theta_z:urban_ruralUrban")
int_draws <- as_draws_df(model_D3, variable = int_pars)

int_tbl <- do.call(rbind, lapply(int_pars, function(p) {
  x <- int_draws[[p]]
  data.frame(
    Parameter = p,
    Mean      = round(mean(x), 3),
    SD        = round(sd(x),   3),
    Q2.5      = round(quantile(x, 0.025), 3),
    Q97.5     = round(quantile(x, 0.975), 3)
  )
}))
write.csv(int_tbl, "tables/interaction_coefs.csv", row.names = FALSE)

# Coefficient plot
p_int <- mcmc_intervals(
  as_draws_df(model_D3),
  pars = int_pars
) + theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig12_interaction_coef.pdf",
                                  p_int, width = 7, height = 4))

cat("Saved: tables/loo_D1_D3_interaction.csv, tables/interaction_coefs.csv\n")
cat("Saved: figures/fig12_interaction_coef.pdf\n")
cat("Interaction model complete.\n")
