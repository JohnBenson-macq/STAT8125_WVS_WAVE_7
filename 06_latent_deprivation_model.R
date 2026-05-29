# Bayesian IRT model to estimate respondent-level latent deprivation (theta)

library(brms)
library(posterior)
library(dplyr)  

select <- dplyr::select

# ── Prepare IRT data (long format) ───────────────────────────────────────────
dep_items <- c("Q51","Q53","Q54","Q55")

irt_df <- analysis_df |>
  mutate(id = row_number()) |>
  select(id, all_of(dep_items)) |>
  tidyr::pivot_longer(cols = all_of(dep_items),
                      names_to  = "item",
                      values_to = "response") |>
  filter(!is.na(response)) |>
  mutate(
    response = factor(response, levels = 1:4, ordered = TRUE),
    item     = factor(item)
  )

cat(sprintf("IRT data: %d observations, %d respondents\n",
            nrow(irt_df), n_distinct(irt_df$id)))

# ── Bayesian graded response model ───────────────────────────────────────────
# response ~ item-specific thresholds + item discrimination (fixed) + person ability (random)
# We use a simplified partial-credit style model via brms multilevel cumulative:
#   response ~ (1 | item) + (1 | id)
# Interpretation: random effect for id = latent deprivation theta

latent_formula <- bf(
  response ~ 1 + (1 | item) + (1 | id),
  disc ~ 1 + (1 | item)   # item-varying discrimination
)

latent_prior <- c(
  prior(normal(0, 2),   class = "Intercept"),
  prior(normal(0, 1),   class = "sd", group = "id"),
  prior(normal(0, 1),   class = "sd", group = "item"),
  prior(normal(0, 0.5), class = "sd", dpar = "disc", group = "item")
)

set.seed(2024)
latent_model <- brm(
  formula = latent_formula,
  data    = irt_df,
  family  = cumulative("logit"),
  prior   = latent_prior,
  chains  = 4,
  iter    = 2000,
  warmup  = 1000,
  cores   = 4,
  backend = "rstan",  # preferred; falls back to rstan if not available
  seed    = 2024,
  file    = "latent_deprivation_model"  # saves/loads cached fit
)

cat("\n══ Latent deprivation model summary ══\n")
print(summary(latent_model))

# ── Posterior predictive check ────────────────────────────────────────────────
dir.create("figures", showWarnings = FALSE)
pp5 <- bayesplot::pp_check(latent_model, ndraws = 50)
suppressMessages(ggplot2::ggsave("figures/fig5_irt_ppcheck.pdf", pp5,
                                  width = 8, height = 5))
cat("PP check saved to figures/fig5_irt_ppcheck.pdf\n")

# ── Extract theta (posterior mean per respondent) ─────────────────────────────
re_draws <- as_draws_df(latent_model, variable = "r_id")

theta_means <- re_draws |>
  select(starts_with("r_id")) |>
  summarise(across(everything(), mean)) |>
  tidyr::pivot_longer(everything(),
                      names_to  = "param",
                      values_to = "theta_hat") |>
  mutate(id = as.integer(gsub("r_id\\[(\\d+),.*", "\\1", param))) |>
  select(id, theta_hat)

analysis_df <- analysis_df |>
  mutate(id = row_number()) |>
  left_join(theta_means, by = "id") |>
  select(-id)

cat(sprintf("\nTheta extracted for %d respondents (%.1f%% coverage)\n",
            sum(!is.na(analysis_df$theta_hat)),
            mean(!is.na(analysis_df$theta_hat)) * 100))

# ── Correlation check: theta vs simple deprivation score ─────────────────────
cat(sprintf("Correlation theta_hat vs deprivation_score: %.3f\n",
            cor(analysis_df$theta_hat, analysis_df$deprivation_score,
                use = "complete.obs")))

# ── Item parameter plot ───────────────────────────────────────────────────────
item_params <- as_draws_df(latent_model, variable = c("r_item")) |>
  select(starts_with("r_item")) |>
  summarise(across(everything(), mean)) |>
  tidyr::pivot_longer(everything(), names_to = "param", values_to = "est") |>
  mutate(item = gsub("r_item\\[(.*),.*\\]", "\\1", param))

p_items <- ggplot(item_params, aes(x = item, y = est)) +
  geom_col(fill = "#2c7bb6") +
  labs(title = "Item endorsement effects",
       x = "Deprivation item", y = "Posterior mean effect") +
  theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig6_item_params_2.pdf", p_items,
                                  width = 5, height = 4))

cat("Latent deprivation model complete. 'theta_hat' added to analysis_df.\n")

dir.create("data", showWarnings = FALSE)
saveRDS(analysis_df, "data/analysis_df_theta.rds")
write.csv(theta_means, "data/theta_means.csv", row.names = FALSE)
cat("Saved: data/analysis_df_theta.rds\n")
cat("Saved: data/theta_means.csv\n")
dir.create("tables", showWarnings = FALSE)
write.csv(item_params, "tables/item_params.csv", row.names = FALSE)
cat("Saved: tables/item_params.csv\n")
