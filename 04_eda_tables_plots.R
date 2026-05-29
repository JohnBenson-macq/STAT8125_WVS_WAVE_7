# Exploratory data analysis,

library(dplyr)
library(ggplot2)
library(tidyr)

dir.create("figures", showWarnings = FALSE)

# ── 1. Outcome frequency tables ───────────────────────────────────────────────
cat("\n══ Q46 Happiness (1=Not at all happy, 4=Very happy) ══\n")
print(table(analysis_df$Q46, useNA = "ifany"))

cat("\n══ Q49 Life Satisfaction (1–10) ══\n")
print(table(analysis_df$Q49, useNA = "ifany"))

cat("\n══ Q50 Financial Satisfaction (1–10) ══\n")
print(table(analysis_df$Q50, useNA = "ifany"))

# ── 2. Deprivation item frequency tables ─────────────────────────────────────
cat("\n══ Deprivation items (1=Never deprived … 4=Often deprived) ══\n")
dep_labels <- c("Q51 Food","Q53 Medicine","Q54 Cash income","Q55 Safe shelter")
dep_vars   <- c("Q51","Q53","Q54","Q55")
for (i in seq_along(dep_vars)) {
  cat(sprintf("\n  %s\n", dep_labels[i]))
  print(table(analysis_df[[dep_vars[i]]], useNA = "ifany"))
}

cat("\n  Q52 Unsafe from crime\n")
print(table(analysis_df$Q52, useNA = "ifany"))

# ── 3. Missingness summary table ─────────────────────────────────────────────
miss_tbl <- analysis_df |>
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_missing") |>
  filter(pct_missing > 0) |>
  arrange(desc(pct_missing))

cat("\n══ Variables with missing data (% missing) ══\n")
print(miss_tbl, n = 50)

# ── 4. Deprivation score distribution ────────────────────────────────────────
p_depriv <- ggplot(analysis_df |> filter(!is.na(deprivation_score)),
                   aes(x = deprivation_score)) +
  geom_bar(fill = "#2c7bb6", colour = "white") +
  scale_x_continuous(breaks = 4:16) +
  labs(title = "Deprivation Score Distribution",
       subtitle = "Sum of Q51+Q53+Q54+Q55; higher = worse deprivation",
       x = "Deprivation Score (4–16)", y = "Count") +
  theme_bw()
ggsave("figures/fig1_deprivation_score.pdf", p_depriv, width = 7, height = 4)

# ── 5. Cross-tab Q50 × deprivation quintile ───────────────────────────────────
analysis_df <- analysis_df |>
  mutate(
    depriv_cat = cut(deprivation_score,
                     breaks = c(3, 6, 9, 12, 16),
                     labels = c("Low (4–6)", "Moderate (7–9)",
                                "High (10–12)", "Very High (13–16)"),
                     include.lowest = TRUE),
    Q50_cat = cut(Q50,
                  breaks = c(0, 3, 6, 10),
                  labels = c("Low (1–3)", "Medium (4–6)", "High (7–10)"),
                  include.lowest = TRUE)
  )

cat("\n══ Q50 category × Deprivation category ══\n")
print(table(analysis_df$Q50_cat, analysis_df$depriv_cat,
            dnn = c("Financial Satisfaction", "Deprivation"), useNA = "ifany"))

p_crosstab <- analysis_df |>
  filter(!is.na(Q50_cat), !is.na(depriv_cat)) |>
  count(depriv_cat, Q50_cat) |>
  group_by(depriv_cat) |>
  mutate(prop = n / sum(n)) |>
  ggplot(aes(x = depriv_cat, y = prop, fill = Q50_cat)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("#d7191c","#fdae61","#1a9641"),
                    name = "Financial\nSatisfaction") +
  labs(title = "Financial Satisfaction by Deprivation Level",
       x = "Deprivation Category", y = "Proportion") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
ggsave("figures/fig2_crosstab_q50_deprivation.pdf", p_crosstab, width = 7, height = 5)

# ── 6. Q50 distribution by region ────────────────────────────────────────────
p_region <- analysis_df |>
  filter(!is.na(Q50), !is.na(region)) |>
  ggplot(aes(x = Q50, fill = factor(urban_rural,
                                     labels = c("Rural","Urban")))) +
  geom_histogram(binwidth = 1, position = "dodge", colour = "white") +
  facet_wrap(~ region, scales = "free_y") +
  scale_fill_manual(values = c("#fc8d59","#91bfdb"), name = "Settlement") +
  labs(title = "Financial Satisfaction (Q50) by Region",
       x = "Q50 Score", y = "Count") +
  theme_bw(base_size = 9)
ggsave("figures/fig3_q50_by_region.pdf", p_region, width = 10, height = 7)

# ── 7. Region × urban/rural counts ───────────────────────────────────────────
cat("\n══ Region × Urban/Rural counts ══\n")
print(table(analysis_df$region,
            factor(analysis_df$urban_rural, labels = c("Rural","Urban")),
            dnn = c("Region","Settlement"), useNA = "ifany"))

# ── 8. Deprivation score vs Q50 scatterplot (with smoother) ──────────────────
p_scatter <- analysis_df |>
  filter(!is.na(deprivation_score), !is.na(Q50)) |>
  ggplot(aes(x = deprivation_score, y = Q50)) +
  geom_jitter(alpha = 0.15, width = 0.3, height = 0.3, size = 0.8) +
  geom_smooth(method = "loess", se = TRUE, colour = "#d7191c") +
  scale_x_continuous(breaks = 4:16) +
  scale_y_continuous(breaks = 1:10) +
  labs(title = "Financial Satisfaction vs Deprivation Score",
       x = "Deprivation Score (4=lowest, 16=highest)",
       y = "Financial Satisfaction Q50 (1–10)") +
  theme_bw()
ggsave("figures/fig4_scatter_q50_deprivation.pdf", p_scatter, width = 6, height = 5)

# ── 9. Descriptive summary table ─────────────────────────────────────────────
cat("\n══ Continuous variable summaries ══\n")
cont_vars <- c("Q50","Q49","Q46","deprivation_score",
               "age","hhsize","n_children","income_decile",
               "inst_confidence","group_trust","corruption_officials")
print(sapply(cont_vars, function(v) {
  x <- analysis_df[[v]]
  c(n    = sum(!is.na(x)),
    mean = round(mean(x, na.rm=TRUE), 2),
    sd   = round(sd(x,   na.rm=TRUE), 2),
    min  = min(x, na.rm=TRUE),
    max  = max(x, na.rm=TRUE))
}))

cat("\nEDA complete. Figures saved to figures/\n")
