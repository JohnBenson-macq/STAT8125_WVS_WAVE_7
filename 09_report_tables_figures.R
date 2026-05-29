# Export all tables and figures for the final report.

library(dplyr)
library(tidyr)
library(ggplot2)
library(knitr)
library(kableExtra)
library(posterior)
library(bayesplot)

dir.create("tables",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

desc_cont <- analysis_df |>
  select(
    `Q50 Financial satisfaction` = Q50,
    `Q49 Life satisfaction`      = Q49,
    `Q46 Happiness`              = Q46,
    `Deprivation score`          = deprivation_score,
    `Age`                        = age,
    `Household size`             = hhsize,
    `Education (ISCED)`          = education,
    `Income decile`              = income_decile,
    `Institutional confidence`   = inst_confidence,
    `Group trust`                = group_trust,
    `Corruption perception`      = corruption_officials
  ) |>
  summarise(across(everything(), list(
    N    = ~ sum(!is.na(.)),
    Mean = ~ round(mean(., na.rm = TRUE), 2),
    SD   = ~ round(sd(.,   na.rm = TRUE), 2),
    Min  = ~ min(., na.rm = TRUE),
    Max  = ~ max(., na.rm = TRUE)
  ))) |>
  pivot_longer(everything(), names_to = c("Variable","stat"), names_sep = "_(?=[A-Z])") |>
  pivot_wider(names_from = stat, values_from = value)

tbl1 <- kable(desc_cont, format = "latex", booktabs = TRUE,
              caption = "Descriptive statistics for continuous analysis variables") |>
  kable_styling(latex_options = c("hold_position","scale_down"))
writeLines(as.character(tbl1), "tables/table1_descriptives.tex")
cat("Table 1 saved.\n")


block_miss <- analysis_df |>
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) |>
  pivot_longer(everything(), names_to = "Variable", values_to = "Pct_Missing") |>
  filter(Pct_Missing > 0) |>
  mutate(Block = case_when(
    Variable %in% c("Q50","Q49","Q46")                          ~ "Outcomes",
    Variable %in% c("Q51","Q53","Q54","Q55","deprivation_score",
                    "deprivation_severe")                        ~ "Deprivation",
    Variable %in% c("Q52","Q56","Q142","Q143")                  ~ "Insecurity",
    Variable %in% c("Q57","group_trust","Q58","Q59","Q60",
                    "Q61","Q62","Q63")                           ~ "Trust",
    Variable %in% c("inst_confidence","Q68","Q69","Q70",
                    "Q71","Q72","Q73","Q77","Q78")               ~ "Institutional",
    Variable %in% c("corruption_officials","Q112","Q118",
                    "Q120","Q113","Q114","Q115","Q116","Q117")   ~ "Corruption",
    Variable %in% c("Q250","Q251","Q252","Q293")                 ~ "Governance",
    Variable %in% c("employment","fin_buffer","soc_class",
                    "income_decile","chief_earner")              ~ "Economic",
    Variable %in% c("sex","age","hhsize","marital","n_children",
                    "education","born_country")                  ~ "Demographics",
    TRUE                                                         ~ "Geography"
  )) |>
  arrange(Block, desc(Pct_Missing)) |>
  mutate(Pct_Missing = sprintf("%.1f%%", Pct_Missing))

tbl2 <- kable(block_miss, format = "latex", booktabs = TRUE,
              col.names = c("Variable","% Missing","Block"),
              caption = "Missingness by analysis block") |>
  kable_styling(latex_options = "hold_position")
writeLines(as.character(tbl2), "tables/table2_missingness.tex")
cat("Table 2 saved.\n")


make_coef_row <- function(model, name) {
  cf <- summary(model)$coefficients
  rows <- grep("deprivation_score|theta", rownames(cf), value = TRUE)
  if (length(rows) == 0) rows <- head(rownames(cf), 3)
  data.frame(
    Model  = name,
    N      = nrow(model$model),
    AIC    = round(AIC(model), 1),
    coef   = round(cf[rows[1], "Estimate"], 3),
    se     = round(cf[rows[1], "Std. Error"], 3)
  )
}

freq_comparison <- bind_rows(
  make_coef_row(modelB,      "Model B (core)"),
  make_coef_row(modelC,      "Model C (+insecurity)"),
  make_coef_row(modelD_freq, "Model D (+institutional)")
)

tbl3 <- kable(freq_comparison, format = "latex", booktabs = TRUE,
              col.names = c("Model","N","AIC","Deprivation coef","SE"),
              caption = "Frequentist ordinal model comparison (Q50)") |>
  kable_styling(latex_options = "hold_position")
writeLines(as.character(tbl3), "tables/table3_freq_models.tex")
cat("Table 3 saved.\n")


fe_D1 <- as.data.frame(fixef(model_D1)) |>
  tibble::rownames_to_column("Parameter") |>
  filter(!grepl("^Intercept\\[", Parameter)) |>
  mutate(across(where(is.numeric), ~ round(., 3))) |>
  rename(`Posterior Mean` = Estimate, `Est. Error` = Est.Error,
         `2.5%` = Q2.5, `97.5%` = Q97.5)

tbl4 <- kable(fe_D1, format = "latex", booktabs = TRUE,
              caption = "Bayesian multilevel ordinal model D1: fixed effects (Q50)") |>
  kable_styling(latex_options = "hold_position")
writeLines(as.character(tbl4), "tables/table4_bayes_D1.tex")
cat("Table 4 saved.\n")


tbl5 <- kable(theta_comparison, format = "latex", booktabs = TRUE,
              digits = 3,
              col.names = c("Outcome","Post. Mean","2.5%","97.5%","25%","75%"),
              caption = "Latent deprivation (theta) effect across three wellbeing outcomes") |>
  kable_styling(latex_options = "hold_position")
writeLines(as.character(tbl5), "tables/table5_theta_comparison.tex")
cat("Table 5 saved.\n")

dep_profile <- analysis_df |>
  select(Q51, Q53, Q54, Q55) |>
  pivot_longer(everything(), names_to = "Item", values_to = "Score") |>
  filter(!is.na(Score)) |>
  group_by(Item, Score) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(Item) |>
  mutate(prop = n / sum(n))

item_labels <- c(Q51="Food", Q53="Medicine", Q54="Cash income", Q55="Safe shelter")
dep_profile$Item <- item_labels[dep_profile$Item]

p_profile <- ggplot(dep_profile, aes(x = factor(Score), y = prop, fill = Item)) +
  geom_col(position = "dodge") +
  scale_x_discrete(labels = c("1\n(Never)","2\n(Rarely)","3\n(Sometimes)","4\n(Often)")) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Deprivation Item Profiles",
       subtitle = "Higher score = more deprived",
       x = "Response (recoded)", y = "Proportion") +
  theme_bw()
suppressMessages(ggplot2::ggsave("figures/fig11_deprivation_profiles.pdf",
                                  p_profile, width = 7, height = 5))

cat("All tables and figures exported.\n")
cat("  Tables: tables/table1_descriptives.tex through table5_theta_comparison.tex\n")
cat("  Figures: figures/fig1_deprivation_score.pdf through fig11_deprivation_profiles.pdf\n")
