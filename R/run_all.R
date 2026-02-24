# ============================================================================
# run_all.R -- Master pipeline script
# ============================================================================
# Sources all analysis scripts in order. Run from the repository root:
#   source("R/run_all.R")
#
# Each step checks for cached outputs (e.g., model fits in fits/) and skips
# expensive computation where possible. To force a full re-run, delete the
# contents of fits/ before running.
#
# Prerequisites:
#   - Long-format data in data/02_long.csv (with language and run columns)
#   - R packages listed in README.md installed
#   - CmdStan installed (for brms backend)

t0 <- proc.time()

cat("\n",
    "================================================================\n",
    " LLM-as-a-Judge Analysis Pipeline\n",
    "================================================================\n\n")

# --- 0. Shared utilities & config -------------------------------------------
cat(">> Step 0: Loading utilities and configuration...\n")
source("R/00_utils.R")

# --- 1. Agreement & reliability ----------------------------------------------
cat("\n>> Step 1: Agreement & reliability analysis...\n")
source("R/01_agreement.R")

# --- 2. Model fitting --------------------------------------------------------
cat("\n>> Step 2: Fitting Bayesian ordinal models...\n")
source("R/02_fit_model.R")

# --- 3. Individual judge analysis --------------------------------------------
cat("\n>> Step 3: Individual judge contrasts & ROPE analysis...\n")
source("R/03_judge_analysis.R")

# --- 4. Jury construction & analysis ----------------------------------------
cat("\n>> Step 4: Jury weight optimisation & jury contrasts...\n")
source("R/04_jury_analysis.R")

# --- 5. Bias analysis --------------------------------------------------------
cat("\n>> Step 5: Length and within-family bias analysis...\n")
source("R/05_bias_analysis.R")

# --- 6. Language comparison --------------------------------------------------
cat("\n>> Step 6: Cross-language comparison (English vs Kinyarwanda)...\n")
source("R/06_language_comparison.R")

# --- Done --------------------------------------------------------------------
elapsed <- (proc.time() - t0)["elapsed"]
cat(sprintf(
  "\n================================================================\n Pipeline complete in %.1f minutes.\n Outputs: plots/ outputs/ fits/\n================================================================\n",
  elapsed / 60
))
