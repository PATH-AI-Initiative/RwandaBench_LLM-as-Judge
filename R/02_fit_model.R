# ============================================================================
# 02_fit_model.R -- Bayesian cumulative ordinal mixed-effects model
# ============================================================================
# Fits the main analysis model: a proportional-odds (cumulative logit) ordinal
# regression with evaluator x criterion and evaluator x z_len interactions,
# a withinFamily bias term, and random intercepts for question and responder.
#
# The model is fit separately for the primary English run and (if present)
# the first Kinyarwanda run.
#
# Inputs:   data/02_long.csv (via 00_utils.R)
# Outputs:  fits/fit_en.rds, fits/fit_rw.rds
#           fits/df_en_fit.rds, fits/df_rw_fit.rds

if (!exists("PATHS")) source("R/00_utils.R")

# --- Identify primary runs per language --------------------------------------

df_meta <- read.csv(PATHS$data) %>% as_tibble() %>% clean_names()
en_runs <- df_meta %>% filter(language == "english") %>% pull(run) %>% unique() %>% sort()
rw_runs <- df_meta %>% filter(language == "kinyarwanda") %>% pull(run) %>% unique() %>% sort()
rm(df_meta)

primary_en_run <- en_runs[1]
primary_rw_run <- if (length(rw_runs) > 0) rw_runs[1] else NULL

# --- Load and prepare data ---------------------------------------------------

message("Loading English data (run ", primary_en_run, ")...")
df_en <- load_evaluation_data(PATHS$data, lang = "english", runs = primary_en_run)
df_en_fit <- prepare_model_data(df_en)

if (!is.null(primary_rw_run)) {
  message("Loading Kinyarwanda data (run ", primary_rw_run, ")...")
  df_rw <- load_evaluation_data(PATHS$data, lang = "kinyarwanda", runs = primary_rw_run)
  df_rw_fit <- prepare_model_data(df_rw)
}

# --- Model specification -----------------------------------------------------

MODEL_FORMULA <- bf(
  score ~
    evaluator + criterion + z_len + withinFamily +
    evaluator:criterion + evaluator:z_len + evaluator:withinFamily +
    (1 | question_id) + (1 | responder)
)

PRIORS <- c(
  prior(student_t(3, 0, 2.5), class = "Intercept"),
  prior(normal(0, 0.7),       class = "b")
)

# --- Fitting function --------------------------------------------------------

#' Fit the Bayesian ordinal model
#'
#' @param data Data frame prepared by prepare_model_data().
#' @param file_stem File stem for caching (e.g., "fit_en"). The model is saved
#'   to fits/<file_stem>.rds if it doesn't already exist there.
#' @param chains Number of MCMC chains.
#' @param iter Total iterations per chain (including warmup).
#' @param warmup Warmup iterations per chain.
#' @return A brmsfit object.
fit_ordinal_model <- function(data, file_stem,
                              chains = 10, iter = 3000, warmup = 1000) {
  fit_path <- file.path(PATHS$fits, paste0(file_stem, ".rds"))

  if (file.exists(fit_path)) {
    message("Loading cached model from ", fit_path)
    return(readRDS(fit_path))
  }

  message("Fitting model (this may take 30-60 minutes)...")
  fit <- brm(
    MODEL_FORMULA,
    data    = data,
    family  = cumulative("logit"),
    prior   = PRIORS,
    backend = "cmdstanr",

    chains  = chains,
    cores   = min(chains, parallel::detectCores(logical = FALSE)),
    threads = threading(3, grainsize = 2000),

    iter    = iter,
    warmup  = warmup,
    init    = 0.1,
    control = list(adapt_delta = 0.98, max_treedepth = 11),

    refresh = 50,
    save_warmup = FALSE,
    seed    = 123
  )

  saveRDS(fit, fit_path)
  message("Model saved to ", fit_path)
  fit
}

# --- Fit models --------------------------------------------------------------

fit_en <- fit_ordinal_model(df_en_fit, "fit_en")

# Save prepared data alongside fits for downstream scripts (skip if already cached)
en_data_path <- file.path(PATHS$fits, "df_en_fit.rds")
if (!file.exists(en_data_path)) saveRDS(df_en_fit, en_data_path)

if (!is.null(primary_rw_run)) {
  fit_rw <- fit_ordinal_model(df_rw_fit, "fit_rw")
  rw_data_path <- file.path(PATHS$fits, "df_rw_fit.rds")
  if (!file.exists(rw_data_path)) saveRDS(df_rw_fit, rw_data_path)
}

# --- Model diagnostics -------------------------------------------------------

run_diagnostics <- function(fit, label) {
  message("\n=== Diagnostics: ", label, " ===")

  rhat_range <- range(brms::rhat(fit), na.rm = TRUE)
  message("  Rhat range: ", round(rhat_range[1], 4), " - ", round(rhat_range[2], 4))
  if (rhat_range[2] > 1.01) warning("  Rhat > 1.01 detected!")

  ess_b <- min(brms::ess_bulk(fit), na.rm = TRUE)
  ess_t <- min(brms::ess_tail(fit), na.rm = TRUE)
  message("  Min ESS bulk: ", round(ess_b), "  |  Min ESS tail: ", round(ess_t))
  if (ess_b < 400) warning("  Low bulk ESS detected!")

  np <- nuts_params(fit)
  n_div <- sum(np$Parameter == "divergent__" & np$Value == 1)
  message("  Divergent transitions: ", n_div)
  if (n_div > 0) warning("  Divergent transitions detected!")
}

run_diagnostics(fit_en, "English")
if (!is.null(primary_rw_run)) run_diagnostics(fit_rw, "Kinyarwanda")

message("\n02_fit_model.R complete. Model fits saved to fits/.")
