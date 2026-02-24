# ============================================================================
# 06_language_comparison.R -- Cross-language analysis (English vs Kinyarwanda)
# ============================================================================
# Compares LLM-judge performance across English and Kinyarwanda evaluations.
# For each judge and jury, computes global severity (average E[Y] deviation
# from human) in both languages, then calculates the difference-in-differences
# to quantify language-related degradation.
#
# Produces: Figure 5  (Cost vs severity by language)
#
# Inputs:   fits/fit_en.rds, fits/fit_rw.rds
#           fits/df_en_fit.rds, fits/df_rw_fit.rds
#           fits/jury_weights.rds (from 04_jury_analysis.R)
#           data/02_long.csv (for cost data, filtered by language)
# Outputs:  outputs/diff_in_diff_en_vs_rw.csv
#           outputs/language_severity.csv
#           plots/figure_5_language_cost.png

if (!exists("PATHS")) source("R/00_utils.R")

# --- Load models and data ----------------------------------------------------

fit_en    <- readRDS(file.path(PATHS$fits, "fit_en.rds"))
fit_rw    <- readRDS(file.path(PATHS$fits, "fit_rw.rds"))
df_en_fit <- readRDS(file.path(PATHS$fits, "df_en_fit.rds"))
df_rw_fit <- readRDS(file.path(PATHS$fits, "df_rw_fit.rds"))

jury_weights <- readRDS(file.path(PATHS$fits, "jury_weights.rds"))

# Raw data (for cost column) -- load from unified file, filter by language
df_en_raw <- load_evaluation_data(PATHS$data, lang = "english")
df_rw_raw <- load_evaluation_data(PATHS$data, lang = "kinyarwanda")

# =============================================================================
# 1. Compute global severity for a given language fit
# =============================================================================

compute_severity <- function(fit, df_fit, jury_weights = NULL, ndraws = 5000) {
  e_levels <- levels(df_fit$evaluator)
  c_levels <- levels(df_fit$criterion)
  llms     <- setdiff(e_levels, "human")

  grid  <- build_prediction_grid(df_fit)
  P_raw <- posterior_epred(fit, newdata = grid, re_formula = NA, ndraws = ndraws)
  marg  <- marginalise_within_family(P_raw, grid)
  P     <- marg$P
  grd   <- marg$grid
  K     <- dim(P)[3]

  ES <- apply(P, c(1, 2), function(p) sum(p * (1:K)))
  row_id <- function(ev, cr) which(grd$evaluator == ev & grd$criterion == cr)

  gs <- function(ev) {
    m <- sapply(c_levels, function(cr) ES[, row_id(ev, cr)])
    rowMeans(m)
  }

  gs_human <- gs("human")

  # Individual LLMs
  res_llm <- map(llms, function(ev) {
    d <- gs(ev) - gs_human
    tibble(evaluator = toupper(ev), type = "LLM",
           d_med = median(d), d_l95 = quantile(d, 0.025), d_u95 = quantile(d, 0.975))
  }) |> list_rbind()

  # Juries (if weights provided)
  if (!is.null(jury_weights)) {
    jw <- jury_weights %>% mutate(model_up = toupper(model))
    map_llm <- tibble(evaluator = llms, model_up = toupper(llms)) %>%
      left_join(jw, by = "model_up")

    norm <- function(x) x / sum(x)
    W <- list(
      equal = norm(map_llm$equal),
      L1    = norm(map_llm$L1),
      L2    = norm(map_llm$L2)
    )

    res_jury <- imap(W, function(w, jury_name) {
      m <- sapply(c_levels, function(cr) {
        M_cr <- sapply(map_llm$evaluator, function(ev) ES[, row_id(ev, cr)])
        as.numeric(M_cr %*% w)
      })
      d <- rowMeans(m) - gs_human
      tibble(evaluator = paste0("JURY-", jury_name), type = "Jury",
             d_med = median(d), d_l95 = quantile(d, 0.025), d_u95 = quantile(d, 0.975))
    }) |> list_rbind()

    return(list(
      severity = bind_rows(res_llm, res_jury),
      diff_draws = c(
        setNames(map(llms, function(ev) gs(ev) - gs_human), toupper(llms)),
        setNames(map(names(W), function(nm) {
          m <- sapply(c_levels, function(cr) {
            M_cr <- sapply(map_llm$evaluator, function(ev) ES[, row_id(ev, cr)])
            as.numeric(M_cr %*% W[[nm]])
          })
          rowMeans(m) - gs_human
        }), paste0("JURY-", names(W)))
      )
    ))
  }

  list(
    severity   = res_llm,
    diff_draws = setNames(map(llms, function(ev) gs(ev) - gs_human), toupper(llms))
  )
}

# =============================================================================
# 2. Compute severity for both languages
# =============================================================================

message("Computing severity for English...")
en_res <- compute_severity(fit_en, df_en_fit, jury_weights)

message("Computing severity for Kinyarwanda...")
rw_res <- compute_severity(fit_rw, df_rw_fit, jury_weights)

severity_en <- en_res$severity %>% mutate(language = "English")
severity_rw <- rw_res$severity %>% mutate(language = "Kinyarwanda")

# =============================================================================
# 3. Difference-in-differences (|kinyarwanda_diff| - |english_diff|)
# =============================================================================

common <- intersect(names(en_res$diff_draws), names(rw_res$diff_draws))

did_df <- map(common, function(ev) {
  d_en <- en_res$diff_draws[[ev]]
  d_rw <- rw_res$diff_draws[[ev]]
  d_mag <- abs(d_rw) - abs(d_en)
  d_dir <- d_rw - d_en
  tibble(
    evaluator   = ev,
    did_mag_med = median(d_mag),
    did_mag_l95 = quantile(d_mag, 0.025),
    did_mag_u95 = quantile(d_mag, 0.975),
    did_dir_med = median(d_dir),
    did_dir_l95 = quantile(d_dir, 0.025),
    did_dir_u95 = quantile(d_dir, 0.975),
    type        = ifelse(startsWith(ev, "JURY-"), "Jury", "LLM")
  )
}) |> list_rbind()

# =============================================================================
# 4. Cost data
# =============================================================================

cost_en <- df_en_raw %>%
  filter(evaluator != "human") %>%
  group_by(evaluator) %>%
  summarise(avg_cost = mean(cost, na.rm = TRUE), .groups = "drop") %>%
  mutate(evaluator = toupper(evaluator))

cost_rw <- df_rw_raw %>%
  filter(evaluator != "human") %>%
  group_by(evaluator) %>%
  summarise(avg_cost = mean(cost, na.rm = TRUE), .groups = "drop") %>%
  mutate(evaluator = toupper(evaluator))

# Jury cost = sum of constituent model costs (only models with non-zero weight)
jury_cost <- function(cost_data, jw) {
  jw_up <- jw %>% mutate(model_up = toupper(model))
  mapped <- cost_data %>% rename(model_up = evaluator) %>%
    left_join(jw_up, by = "model_up")

  data.frame(
    evaluator = c("JURY-equal", "JURY-L1", "JURY-L2"),
    avg_cost  = c(
      sum(mapped$avg_cost * ceiling(mapped$equal)),
      sum(mapped$avg_cost * ceiling(mapped$L1)),
      sum(mapped$avg_cost * ceiling(mapped$L2))
    ),
    stringsAsFactors = FALSE
  )
}

jury_cost_en <- jury_cost(cost_en, jury_weights)
jury_cost_rw <- jury_cost(cost_rw, jury_weights)

# =============================================================================
# 5. Figure 5 -- Cost vs severity by language
# =============================================================================

plot_data <- bind_rows(
  severity_en %>% filter(type == "LLM") %>% left_join(cost_en, by = "evaluator"),
  severity_rw %>% filter(type == "LLM") %>% left_join(cost_rw, by = "evaluator"),
  severity_en %>% filter(type == "Jury") %>%
    left_join(jury_cost_en, by = "evaluator"),
  severity_rw %>% filter(type == "Jury") %>%
    left_join(jury_cost_rw, by = "evaluator")
) %>%
  mutate(
    evaluator = factor(evaluator),
    language  = factor(language, levels = c("English", "Kinyarwanda"))
  )

fig5 <- ggplot(
  plot_data %>% filter(evaluator != "MEDGEMMA-27B-IT"),
  aes(x = avg_cost, y = d_med, colour = evaluator, shape = language)
) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = d_l95, ymax = d_u95), width = 0) +
  geom_hline(yintercept = 0) +
  geom_line(aes(group = evaluator), alpha = 0.7) +
  scale_shape_manual(values = c("English" = 16, "Kinyarwanda" = 17)) +
  labs(
    x      = "Average cost per evaluation ($)",
    y      = "Median error (E[Y] AI - E[Y] Human)",
    colour = "Evaluator",
    shape  = "Language"
  ) +
  theme_paper() +
  theme(legend.box = "horizontal")

ggsave(file.path(PATHS$plots, "figure_5_language_cost.png"),
       fig5, dpi = 300, width = 12, height = 8)

# =============================================================================
# 6. Save outputs
# =============================================================================

write.csv(bind_rows(severity_en, severity_rw),
          file.path(PATHS$outputs, "language_severity.csv"), row.names = FALSE)
write.csv(did_df,
          file.path(PATHS$outputs, "diff_in_diff_en_vs_rw.csv"), row.names = FALSE)

message("06_language_comparison.R complete. Figure 5 and DiD table saved.")
