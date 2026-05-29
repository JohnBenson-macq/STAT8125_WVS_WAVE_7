# Read Bolivia WVS Wave 7 CSV 

library(readr)

data_path <- tryCatch(
  file.path(dirname(rstudioapi::getActiveDocumentContext()$path), "Bolivia (1).csv"),
  error = function(e) ""
)
if (!file.exists(data_path)) {
  data_path <- "~/STAT8125/Bolivia (1).csv"
}

raw_df <- read_csv(
  data_path,
  col_types    = cols(.default = col_character()),
  trim_ws      = TRUE,
  locale       = locale(encoding = "latin1"),
  show_col_types = FALSE
)

cat("Dimensions:", nrow(raw_df), "rows x", ncol(raw_df), "columns\n")
stopifnot(nrow(raw_df) == 2067, ncol(raw_df) == 606)

safe_trim <- function(x) gsub("^\\s+|\\s+$", "", x, perl = FALSE)
raw_df[] <- lapply(raw_df, safe_trim)

cat("Load complete. Object 'raw_df' available.\n")

dir.create("data", showWarnings = FALSE)
saveRDS(raw_df, "data/raw_df.rds")
cat("Saved: data/raw_df.rds\n")
