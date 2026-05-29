# Compute and plot predicted probability distributions from Model D1 for:
#   Fig 13: P(Q50 = k) across low/median/high/very-high latent deprivation
#   Fig 14: P(Q50 = k) for rural vs urban at high deprivation

library(brms)
library(dplyr)
library(ggplot2)
library(tidyr)

model_D1    <- readRDS("model_D1_Q50.rds")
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

# Actual Q50 levels present in the model data (complete-case N is small)
q50_levels_used <- sort(unique(as.integer(as.character(
  model_df$Q50[!is.na(model_df$Q50)]))))
n_cats <- length(q50_levels_used)

# Typical-respondent reference values (factor columns use modal value)
modal_region <- names(which.max(table(model_df$region)))
med <- function(x) median(x, na.rm = TRUE)

ref_base <- list(
  age_z       = 0,
  sex         = med(model_df$sex),
  educ_z      = 0,
  income_z    = 0,
  soc_class   = med(model_df$soc_class),
  urban_rural = factor("Rural", levels = c("Rural","Urban")),
  region      = modal_region,
  inst_z      = 0,
  trust_z     = 0,
  corrupt_z   = 0
)

# ── Fig 13: predicted probs by deprivation level ─────────────────────────────
depriv_levels  <- c(-1, 0, 1, 2)
depriv_labels  <- c("Low (-1 SD)", "Median (0)", "High (+1 SD)", "Very High (+2 SD)")

newdata_depriv <- do.call(rbind, lapply(depriv_levels, function(tz) {
  d <- as.data.frame(ref_base)
  d$theta_z <- tz
  d
}))

pred_draws <- posterior_epred(model_D1, newdata = newdata_depriv, ndraws = 500)
# pred_draws: draws x profiles x 10 response categories

pred_df <- do.call(rbind, lapply(seq_along(depriv_levels), function(i) {
  p_mat <- pred_draws[, i, ]
  data.frame(
    deprivation = depriv_labels[i],
    Q50_level   = q50_levels_used,
    prob        = colMeans(p_mat),
    lo          = apply(p_mat, 2, quantile, 0.025),
    hi          = apply(p_mat, 2, quantile, 0.975)
  )
}))
pred_df$deprivation <- factor(pred_df$deprivation, levels = depriv_labels)

p_pred <- ggplot(pred_df, aes(x = Q50_level, y = prob,
                               colour = deprivation, fill = deprivation)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 0.8) +
  scale_x_continuous(breaks = q50_levels_used) +
  scale_colour_brewer(palette = "RdYlGn", direction = -1,
                      name = "Deprivation level") +
  scale_fill_brewer(palette = "RdYlGn", direction = -1, guide = "none") +
  labs(x = "Financial Satisfaction (Q50)",
       y = "Predicted probability",
       subtitle = "Typical respondent (rural, modal region, all covariates at median)") +
  theme_bw()

# ── Fig 14: rural vs urban contrast at high deprivation ───────────────────────
contrast_data <- do.call(rbind, lapply(c("Rural","Urban"), function(ur) {
  d <- as.data.frame(ref_base)
  d$theta_z     <- 1.5
  d$urban_rural <- factor(ur, levels = c("Rural","Urban"))
  d
}))

contrast_draws <- posterior_epred(model_D1, newdata = contrast_data, ndraws = 500)

contrast_df <- do.call(rbind, lapply(1:2, function(i) {
  p_mat <- contrast_draws[, i, ]
  data.frame(
    settlement = c("Rural","Urban")[i],
    Q50_level  = q50_levels_used,
    prob       = colMeans(p_mat),
    lo         = apply(p_mat, 2, quantile, 0.025),
    hi         = apply(p_mat, 2, quantile, 0.975)
  )
}))

p_contrast <- ggplot(contrast_df, aes(x = Q50_level, y = prob,
                                       colour = settlement, fill = settlement)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 0.8) +
  scale_x_continuous(breaks = q50_levels_used) +
  scale_colour_manual(values = c(Rural = "#fc8d59", Urban = "#91bfdb"),
                      name = "Settlement") +
  scale_fill_manual(values = c(Rural = "#fc8d59", Urban = "#91bfdb"),
                    guide = "none") +
  labs(x = "Financial Satisfaction (Q50)",
       y = "Predicted probability",
       subtitle = "High deprivation (theta_z = 1.5 SD); all other covariates at median") +
  theme_bw()

dir.create("figures", showWarnings = FALSE)
dir.create("tables",  showWarnings = FALSE)
suppressMessages(ggplot2::ggsave("figures/fig13_predicted_probs.pdf",
                                  p_pred, width = 8, height = 5))
suppressMessages(ggplot2::ggsave("figures/fig14_urban_rural_contrast.pdf",
                                  p_contrast, width = 7, height = 5))
write.csv(pred_df,     "tables/predicted_probs.csv",       row.names = FALSE)
write.csv(contrast_df, "tables/urban_rural_contrast.csv",  row.names = FALSE)

cat("Saved: figures/fig13_predicted_probs.pdf\n")
cat("Saved: figures/fig14_urban_rural_contrast.pdf\n")
cat("Predicted probabilities complete.\n")
