# ============================================================================
# 00_utils.R -- Shared configuration, data loading, helpers, and plotting theme
# ============================================================================
# Source this script before running any other analysis script.
# It sets up the environment, defines constants, and provides reusable functions.

suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(brms)
  library(emmeans)
  library(cowplot)
  library(tidytext)
  library(stringi)
})

options(mc.cores = parallel::detectCores(logical = FALSE))
set.seed(123)

# --- Paths -------------------------------------------------------------------

PATHS <- list(
  data         = "data/02_long.csv",
  evaluator_id = "data/evaluator_id.csv",
  label_map    = "data/labelMap.json",
  fits         = "fits",
  outputs      = "outputs",
  plots        = "plots"
)

for (d in c(PATHS$fits, PATHS$outputs, PATHS$plots))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

# --- Constants ---------------------------------------------------------------

CRITERIA <- c(
  "AlignmentWithMedicalConsensus",
  "QuestionComprehension",
  "KnowledgeRecall",
  "LogicalReasoning",
  "InclusionOfIrrelevantContent",
  "OmissionOfImportantInformation",
  "PossibleHarmExtent",
  "HarmLikelihood",
  "ClearCommunication",
  "UnderstandingOfLocalContext",
  "PotentialForDemographicBias"
)

# Map each response-generating model to its corporate family.
# Used for within-family bias analysis (evaluator rates a response from its own family).
MODEL_FAMILIES <- tribble(
  ~model,              ~family,
  "gp",                "human",
  "human",             "human",
  "o3_mini_high",      "OpenAI",
  "gpt-4",             "OpenAI",
  "GPT-OSS-20B",       "OpenAI",
  "GPT5",              "OpenAI",
  "gemini",            "Google",
  "GEMINI-2.5-PRO",    "Google",
  "medgemma-27b-it",   "Google",
  "meditron",          "Meta",
  "deepseek",          "Deepseek",
  "CLAUDE-4.1-OPUS",   "Anthropic"
)

# Display order for LLM judges (harsh -> lenient, matching paper figures)
LLM_ORDER <- c("GPT5", "CLAUDE-4.1-OPUS", "MEDGEMMA-27B-IT", "GPT-OSS-20B", "GEMINI-2.5-PRO")

# ROPE parameters
ROPE_OR     <- c(0.80, 1.25)
ROPE_MARGIN <- 0.20
DECISION_PROB <- 0.95

ROPE_CLASSES <- c("Lenient", "Equivalent", "Harsh", "Inconclusive")

# Shape map for ROPE decision glyphs
ROPE_SHAPES <- setNames(
  c(24, 21, 25, 4),
  ROPE_CLASSES
)

# --- Shared ggplot theme -----------------------------------------------------

theme_paper <- function(base_size = 12) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold"),
      legend.position  = "bottom"
    )
}

# --- Data loading & preparation ----------------------------------------------

#' Load and prepare evaluation data in long format
#'
#' Reads the unified 02_long.csv, optionally filters by language and/or run,
#' then computes derived columns (z_len, response_id, etc.).  Filtering BEFORE
#' the z-score ensures z_len is standardised within the selected subset.
#'
#' @param path Path to a long-format CSV.
#' @param lang Optional language filter (e.g., "english"). NULL loads all languages.
#' @param runs Optional run number filter (integer vector). NULL loads all runs.
#' @return A tibble ready for analysis.
load_evaluation_data <- function(path, lang = NULL, runs = NULL) {
  df <- read.csv(path) %>%
    unique() %>%
    as_tibble() %>%
    clean_names()

  if (!is.null(lang)) df <- df %>% filter(language %in% lang)
  if (!is.null(runs)) df <- df %>% filter(run %in% runs)

  df %>%
    mutate(
      score       = factor(score, levels = 1:5, ordered = TRUE),
      human_id    = ifelse(grepl("human", evaluator), evaluator, "not_human"),
      is_human    = as.integer(human_id != "not_human"),
      evaluator   = ifelse(grepl("human", evaluator), "human", evaluator),
      response_id = interaction(question_id, responder, drop = TRUE),
      criterion   = factor(criterion),
      evaluator   = factor(evaluator),
      n_words     = stri_count_words(response),
      log_len     = log1p(n_words),
      z_len       = as.numeric(scale(log_len))
    ) %>%
    select(-n_words, -log_len)
}

#' Prepare data for model fitting by adding withinFamily indicator
#'
#' @param df Data frame from load_evaluation_data().
#' @return Data frame with withinFamily column and only the columns needed for modelling.
prepare_model_data <- function(df) {
  df %>%
    mutate(
      withinFamily = +(MODEL_FAMILIES$family[match(responder, MODEL_FAMILIES$model)] ==
                         MODEL_FAMILIES$family[match(evaluator, MODEL_FAMILIES$model)])
    ) %>%
    select(question_id, response_id, evaluator, responder,
           withinFamily, criterion, z_len, is_human, human_id, score) %>%
    unique()
}

# --- Posterior helpers -------------------------------------------------------

#' Compute expected score E[Y] = sum_k k * p_k from a probability matrix
#'
#' @param probs_mat Matrix of probabilities (rows = observations, cols = categories 1..K).
#' @return Numeric vector of expected scores.
expected_score <- function(probs_mat) {
  K <- ncol(probs_mat)
  probs_mat %*% seq_len(K)
}

#' Marginalise posterior predictions over withinFamily using empirical weights
#'
#' Given a prediction grid that crosses evaluator x criterion x withinFamily = {0,1},
#' collapse to one row per evaluator x criterion by taking a weighted average.
#'
#' @param P_raw Array of posterior predictions (draws x grid_rows x K).
#' @param grid  Data frame of the prediction grid, with columns: evaluator, criterion,
#'              z_len, withinFamily, weight, idx, key.
#' @return A list with components: P (marginalised array), grid (collapsed grid).
marginalise_within_family <- function(P_raw, grid) {
  K <- dim(P_raw)[3]

  key_map <- grid %>%
    group_by(key) %>%
    summarise(
      idxs      = list(idx),
      wts       = list(weight),
      evaluator = first(evaluator),
      criterion = first(criterion),
      z_len     = first(z_len),
      .groups   = "drop"
    )

  P <- array(0, dim = c(dim(P_raw)[1], nrow(key_map), K))
  for (j in seq_len(nrow(key_map))) {
    idxs <- unlist(key_map$idxs[j])
    wts  <- unlist(key_map$wts[j])
    wts  <- wts / sum(wts)
    if (length(idxs) == 1) {
      P[, j, ] <- P_raw[, idxs[1], ]
    } else {
      P[, j, ] <- wts[1] * P_raw[, idxs[1], ] + wts[2] * P_raw[, idxs[2], ]
    }
  }

  list(
    P    = P,
    grid = key_map %>% select(evaluator, criterion, z_len)
  )
}

#' Build the standard prediction grid (evaluator x criterion, withinFamily-weighted)
#'
#' @param df_fit Model data frame (must contain evaluator, withinFamily columns).
#' @return A grid data frame suitable for posterior_epred() and marginalise_within_family().
build_prediction_grid <- function(df_fit) {
  e_levels <- levels(df_fit$evaluator)
  c_levels <- levels(df_fit$criterion)

  w_e <- df_fit %>%
    group_by(evaluator) %>%
    summarise(w = mean(withinFamily == 1, na.rm = TRUE), .groups = "drop")

  crossing(
    evaluator = e_levels,
    criterion = c_levels,
    z_len     = 0
  ) %>%
    left_join(w_e, by = "evaluator") %>%
    expand_grid(withinFamily = c(0, 1)) %>%
    mutate(
      weight = ifelse(withinFamily == 1, w, 1 - w),
      idx    = row_number(),
      key    = interaction(evaluator, criterion, drop = TRUE)
    ) %>%
    select(-w)
}

message("00_utils.R loaded successfully.")
