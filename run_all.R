# Sources the full analysis pipeline in order.
# Run this once from the STAT8125/ directory before knitting the Rmd.
#
# Scripts 06, 07, 08, 11, 13 fit Bayesian models via brms/Stan.
# They cache their results to .rds files, so re-running is fast after the
# first successful run.
#
# Usage (from R console, with working directory set to STAT8125/):
#   source("run_all.R")
#
# Or from the terminal:
#   Rscript run_all.R

# Resolve the directory containing this script.
# Searches all call frames for $ofile (set by source()); falls back to
# the --file= argument used by Rscript.

script_dir <- local({
  ofile <- NULL
  for (i in seq_len(sys.nframe())) {
    env <- sys.frame(i)
    val <- tryCatch(get("ofile", envir = env, inherits = FALSE),
                   error = function(e) NULL)
    if (!is.null(val) && nchar(val) > 0) ofile <- val
  }
  if (!is.null(ofile)) {
    dirname(normalizePath(ofile))
  } else {
    args <- commandArgs(trailingOnly = FALSE)
    idx  <- grep("--file=", args)
    if (length(idx) > 0) {
      dirname(normalizePath(sub("--file=", "", args[idx[1]])))
    } else {
      stop("Cannot determine script directory. Set working dir to STAT8125/ manually.")
    }
  }
})

# Set working directory so relative paths inside scripts (data/, figures/)
# resolve correctly.
old_wd <- setwd(script_dir)
on.exit(setwd(old_wd), add = TRUE)
cat(sprintf("Working directory: %s\n", getwd()))

script_names <- c(
  "01_load_data.R",
  "02_recode_wvs.R",
  "03_build_analysis_df.R",
  "04_eda_tables_plots.R",
  "05_benchmark_ordinal_models.R",
  "06_latent_deprivation_model.R",
  "07_final_multilevel_model.R",
  "08_extensions_q49_q46.R",
  "09_report_tables_figures.R",
  "10_missing_data_sensitivity.R",
  "11_interaction_model.R",
  "12_sensitivity_checks.R",
  "13_predicted_probabilities.R"
)

# Build absolute paths so source() never relies on getwd() to find the file.
scripts <- file.path(script_dir, script_names)

for (s in scripts) {
  cat(sprintf("\n%s\n-- Running: %s --\n%s\n",
              strrep("=", 60), basename(s), strrep("=", 60)))
  tryCatch(
    source(s, echo = FALSE),
    error = function(e) {
      cat(sprintf("ERROR in %s: %s\n", basename(s), conditionMessage(e)))
      cat("Continuing to next script...\n")
    }
  )
}

cat("\nPipeline complete.\n")
