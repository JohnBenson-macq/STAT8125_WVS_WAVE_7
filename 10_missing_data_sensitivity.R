# Compare complete-case Model B results with multiple-imputation estimates.

library(mice)
library(dplyr)

analysis_df <- readRDS("data/analysis_df.rds")

vars_B <- c("Q50", "deprivation_score", "sex", "age", "education",
            "income_decile", "urban_rural", "region")

df_B <- analysis_df[, vars_B]

df_cc <- df_B[complete.cases(df_B), ]
m_cc  <- lm(Q50 ~ deprivation_score + sex + age + education +
              income_decile + factor(urban_rural) + factor(region),
            data = df_cc)

cc_row <- data.frame(
  Analysis  = "Complete case (OLS)",
  N         = nrow(df_cc),
  Estimate  = round(coef(m_cc)["deprivation_score"], 3),
  Std_Error = round(summary(m_cc)$coefficients["deprivation_score","Std. Error"], 3)
)

set.seed(2024)
imp <- mice(df_B, m = 20, method = "pmm", printFlag = FALSE)

fits    <- with(imp, lm(Q50 ~ deprivation_score + sex + age + education +
                          income_decile + factor(urban_rural) + factor(region)))
pooled  <- pool(fits)
p_sum   <- summary(pooled)
mi_row  <- data.frame(
  Analysis  = "Multiple imputation (m = 20, PMM)",
  N         = nrow(df_B),
  Estimate  = round(p_sum[p_sum$term == "deprivation_score", "estimate"], 3),
  Std_Error = round(p_sum[p_sum$term == "deprivation_score", "std.error"], 3)
)

sensitivity_tbl <- rbind(cc_row, mi_row)

dir.create("tables", showWarnings = FALSE)
write.csv(sensitivity_tbl, "tables/missing_data_sensitivity.csv", row.names = FALSE)

cat("Missing data sensitivity:\n")
print(sensitivity_tbl)
cat("Saved: tables/missing_data_sensitivity.csv\n")
