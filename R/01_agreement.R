# ============================================================================
# 01_agreement.R -- Inter-rater agreement and reliability analysis
# ============================================================================
# Produces: Figure 1 (pairwise agreement scatter)
#           sTable 1 (LOO alpha)
#           sTable 2 (per-criterion alpha)
#
# Inputs:   data/02_long.csv (unified long-format data with language + run columns)
#
# Outputs:  outputs/alpha_global.csv
#           outputs/alpha_by_criterion.csv
#           outputs/alpha_loo.csv
#           outputs/pairwise_agreement.csv
#           outputs/test_retest.csv
#           plots/figure_1_agreement.png

if (!exists("PATHS")) source("R/00_utils.R")

suppressPackageStartupMessages({
  library(irr)
  library(DescTools)
})

BOOTSTRAP_REPS <- 500

# --- Load data ---------------------------------------------------------------
# All data lives in a single file; filter by language and run as needed.

df_all <- read.csv(PATHS$data) %>%
  unique() %>% as_tibble() %>% clean_names() %>%
  mutate(
    score_num   = as.integer(score),
    score       = factor(score, levels = 1:5, ordered = TRUE),
    response_id = interaction(question_id, responder, criterion),
    human_id    = ifelse(grepl("human", evaluator), evaluator, "none")
  )

# Identify English runs (sorted) and select the first as the primary run
en_runs <- df_all %>% filter(language == "english") %>% pull(run) %>% unique() %>% sort()
primary_run <- en_runs[1]

df <- df_all %>% filter(language == "english", run == primary_run)

# Anonymise human evaluator IDs (human_1, human_2, ...)
is_human <- grepl("^human", df$human_id)
i <- match(df$human_id[is_human], unique(df$human_id[is_human]))
df$evaluator[is_human] <- paste0("human_", i)
df <- df %>% select(-human_id, -justification) %>% unique()

# Pivot to wide format (one column per evaluator)
df_wide <- df %>%
  select(response_id, evaluator, score_num) %>%
  unique() %>%
  pivot_wider(names_from = evaluator, values_from = score_num) %>%
  unique()

# =============================================================================
# 1. Krippendorff's Alpha
# =============================================================================

compute_alpha <- function(data_wide) {
  mat <- as.matrix(data_wide[, -1, drop = FALSE])
  res <- kripp.alpha(t(mat), method = "ordinal")
  list(alpha = unname(res$value), n = nrow(data_wide))
}

# NOTE: The paper states "95% bootstrap confidence intervals" so we use
# probs = c(0.025, 0.975). The original working script (agreement.R) used
# c(0.05, 0.95) (90% CIs), so exact CI bounds may differ from draft tables.
bootstrap_alpha_ci <- function(data_wide, reps = BOOTSTRAP_REPS) {
  responses <- data_wide$response_id
  alphas <- replicate(reps, {
    idx <- sample(seq_along(responses), replace = TRUE)
    compute_alpha(data_wide[idx, , drop = FALSE])$alpha
  })
  quantile(alphas, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
}

alpha_row <- function(data_wide, group_label) {
  a  <- compute_alpha(data_wide)$alpha
  ci <- bootstrap_alpha_ci(data_wide)
  tibble(group = group_label, alpha = a, alpha_lo = ci[1], alpha_hi = ci[2])
}

# Global alpha: all evaluators, AI only, human only
alpha_global <- bind_rows(
  alpha_row(df_wide, "all"),
  alpha_row(select(df_wide, -matches("human")), "AI"),
  alpha_row(select(df_wide, 1, matches("human")), "human")
)

# Leave-one-out alpha (which evaluator, when removed, changes alpha most?)
loo_alpha <- function(data_wide) {
  eval_cols <- colnames(data_wide)[-1]
  map(eval_cols, function(col) {
    w <- select(data_wide, -all_of(col))
    a <- tryCatch(compute_alpha(w)$alpha, error = function(e) NA_real_)
    tibble(left_out = col, alpha_loo = a)
  }) |> list_rbind()
}

alpha_loo_global <- bind_rows(
  loo_alpha(select(df_wide, -matches("human"))) %>% mutate(group = "AI"),
  loo_alpha(select(df_wide, 1, matches("human"))) %>% mutate(group = "human")
)

# Per-criterion alpha
criteria <- unique(df$criterion)
alpha_by_criterion <- map(criteria, function(cr) {
  sub <- df_wide %>% filter(str_detect(response_id, fixed(cr)))
  bind_rows(
    alpha_row(sub, "all"),
    alpha_row(select(sub, -matches("human")), "AI"),
    alpha_row(select(sub, 1, matches("human")), "human")
  ) %>% mutate(criterion = cr)
}) |> list_rbind()

# =============================================================================
# 2. Pairwise Agreement (Cohen's kappa & Kendall's tau-b)
# =============================================================================

compute_pairwise <- function(data_wide, id_col = "response_id",
                             kappa_weight = "squared") {
  scores <- data_wide[setdiff(names(data_wide), id_col)]
  eval_cols <- names(scores)[vapply(scores, is.numeric, logical(1))]
  pairs <- t(combn(eval_cols, 2))

  apply(pairs, 1, function(p) {
    a <- scores[[p[1]]]
    b <- scores[[p[2]]]
    keep <- !is.na(a) & !is.na(b)
    a <- a[keep]; b <- b[keep]
    n <- length(a)

    if (n < 2 || length(unique(a)) < 2 || length(unique(b)) < 2) {
      return(data.frame(evaluator1 = p[1], evaluator2 = p[2], n_overlap = n,
                        kappa_qw = NA_real_, kendall_tau_b = NA_real_,
                        stringsAsFactors = FALSE))
    }

    kappa_qw <- tryCatch(
      irr::kappa2(data.frame(a, b), weight = kappa_weight)$value,
      error = function(e) NA_real_
    )
    tau_b <- as.numeric(KendallTauB(a, b))

    data.frame(evaluator1 = p[1], evaluator2 = p[2], n_overlap = n,
               kappa_qw = kappa_qw, kendall_tau_b = tau_b,
               stringsAsFactors = FALSE)
  }) %>% bind_rows()
}

pairwise <- compute_pairwise(df_wide)

# =============================================================================
# 3. Test-Retest Reliability (same model across runs)
# =============================================================================

compute_test_retest <- function(data, run_a, run_b) {
  ai_evaluators <- data %>%
    filter(!grepl("^human", evaluator)) %>%
    pull(evaluator) %>% unique()

  map(ai_evaluators, function(ev) {
    s1 <- data %>% filter(run == run_a, evaluator == ev) %>% select(response_id, score_num)
    s2 <- data %>% filter(run == run_b, evaluator == ev) %>% select(response_id, score_num)
    joined <- inner_join(s1, s2, by = "response_id", suffix = c("_r1", "_r2")) %>%
      filter(!is.na(score_num_r1), !is.na(score_num_r2))

    n <- nrow(joined)
    if (n < 2 || length(unique(joined$score_num_r1)) < 2 ||
        length(unique(joined$score_num_r2)) < 2) {
      return(tibble(evaluator1 = paste0(ev, "_run", run_a),
                    evaluator2 = paste0(ev, "_run", run_b),
                    model = ev, n_overlap = n,
                    kappa_qw = NA_real_, kendall_tau_b = NA_real_))
    }

    kappa_qw <- tryCatch(
      irr::kappa2(data.frame(joined$score_num_r1, joined$score_num_r2),
                  weight = "squared")$value,
      error = function(e) NA_real_
    )
    tau_b <- as.numeric(KendallTauB(joined$score_num_r1, joined$score_num_r2))

    tibble(evaluator1 = paste0(ev, "_run", run_a),
           evaluator2 = paste0(ev, "_run", run_b),
           model = ev, n_overlap = n,
           kappa_qw = kappa_qw, kendall_tau_b = tau_b)
  }) |> list_rbind()
}

# Dynamically compare all pairs of English runs
df_en_all <- df_all %>% filter(language == "english")

if (length(en_runs) >= 2) {
  run_pairs <- combn(en_runs, 2, simplify = FALSE)
  test_retest <- map(run_pairs, function(pair) {
    compute_test_retest(df_en_all, pair[1], pair[2]) %>%
      mutate(comparison = paste0("run", pair[1], "_vs_run", pair[2]))
  }) |> list_rbind()
} else {
  test_retest <- tibble(
    evaluator1 = character(), evaluator2 = character(), model = character(),
    n_overlap = integer(), kappa_qw = double(), kendall_tau_b = double(),
    comparison = character()
  )
}

# =============================================================================
# 4. Figure 1 -- Pairwise agreement scatter plot
# =============================================================================

combined <- bind_rows(
  pairwise    %>% mutate(source = "within_run"),
  test_retest %>% select(evaluator1, evaluator2, n_overlap, kappa_qw, kendall_tau_b) %>%
    mutate(source = "test_retest")
) %>%
  filter(!is.na(kappa_qw), !is.na(kendall_tau_b)) %>%
  mutate(
    is_human1 = str_detect(evaluator1, "^human"),
    is_human2 = str_detect(evaluator2, "^human"),
    pair_type = case_when(
      source == "test_retest"        ~ "LLM-same LLM",
      !is_human1 & !is_human2       ~ "LLM-different LLM",
      xor(is_human1, is_human2)     ~ "LLM-Human",
      is_human1 & is_human2         ~ "Human-Human",
      TRUE                           ~ "Other"
    ),
    pair_type = factor(pair_type,
                       levels = c("LLM-same LLM", "LLM-different LLM",
                                  "Human-Human", "LLM-Human"))
  )

fig1 <- ggplot(combined, aes(x = kappa_qw, y = kendall_tau_b, colour = pair_type)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  geom_point(size = 2, alpha = 0.9) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  scale_x_continuous(name = "Quadratic-weighted Cohen's kappa", breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(name = "Kendall's tau-b", breaks = seq(0, 1, 0.2)) +
  labs(colour = "Pair type") +
  theme_paper()

ggsave(file.path(PATHS$plots, "figure_1_agreement.png"),
       fig1, dpi = 300, width = 8, height = 7)

# =============================================================================
# 5. Save outputs
# =============================================================================

write.csv(alpha_global,       file.path(PATHS$outputs, "alpha_global.csv"),       row.names = FALSE)
write.csv(alpha_by_criterion, file.path(PATHS$outputs, "alpha_by_criterion.csv"), row.names = FALSE)
write.csv(alpha_loo_global,   file.path(PATHS$outputs, "alpha_loo.csv"),          row.names = FALSE)
write.csv(pairwise,           file.path(PATHS$outputs, "pairwise_agreement.csv"), row.names = FALSE)
write.csv(test_retest,        file.path(PATHS$outputs, "test_retest.csv"),        row.names = FALSE)

message("01_agreement.R complete. Figure 1 and agreement tables saved.")
