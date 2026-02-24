# ============================================================================
# 03_judge_analysis.R — Individual judge contrasts and ROPE analysis
# ============================================================================
# Produces: Figure 3A  (Global OR forest plot, evaluator vs human)
#           Figure 3B  (By-criterion delta-E[Y] ROPE heatmap)
#           Figure 4   (Stacked predicted probabilities, selected criteria)
#           sFigure 1  (Full expected score heatmap)
#           sFigure 2  (Full stacked predicted probability plot)
#
# Inputs:   fits/fit_en.rds, fits/df_en_fit.rds (from 02_fit_model.R, first english run)
# Outputs:  outputs/rope_by_criterion.csv
#           plots/figure_3ab_judge_contrasts.png
#           plots/figure_4_selected_criteria.png
#           plots/sfigure_1_expected_scores.png
#           plots/sfigure_2_stacked_probs.png

if (!exists("PATHS")) source("R/00_utils.R")

# --- Load model and data -----------------------------------------------------

fit       <- readRDS(file.path(PATHS$fits, "fit_en.rds"))
df_en_fit <- readRDS(file.path(PATHS$fits, "df_en_fit.rds"))

e_levels <- levels(df_en_fit$evaluator)
c_levels <- levels(df_en_fit$criterion)
llms     <- setdiff(e_levels, "human")

# =============================================================================
# 1. Figure 3A — Global OR forest plot (evaluator vs human)
# =============================================================================

emm_eval <- emmeans(
  fit, ~ evaluator,
  re_formula = NA,
  type       = "link",
  weights    = "equal"
)

ref_idx  <- which(levels(as_tibble(emm_eval)$evaluator) == "human")
vs_human <- contrast(emm_eval, "trt.vs.ctrl", ref = ref_idx)

or_df <- summary(vs_human, type = "response", level = 0.95) %>%
  as_tibble() %>%
  mutate(
    evaluator = sub("^\\((.*)\\)$", "\\1",
                    sub("\\s*/\\s*human\\s*$", "", contrast, ignore.case = TRUE),
                    perl = TRUE) %>% toupper(),
    evaluator = fct_reorder(evaluator, odds.ratio)
  )

fig3a <- ggplot(or_df, aes(x = odds.ratio, y = evaluator)) +
  annotate("rect", xmin = ROPE_OR[1], xmax = ROPE_OR[2],
           ymin = -Inf, ymax = Inf, alpha = 0.12) +
  geom_vline(xintercept = 1, linetype = 2, linewidth = 0.5) +
  geom_pointrange(aes(xmin = lower.HPD, xmax = upper.HPD), fatten = 1.2) +
  geom_text(aes(label = round(odds.ratio, 2)), nudge_y = 0.25, size = 3.5) +
  scale_x_log10(
    breaks = 1:7,
    limits = c(min(or_df$lower.HPD), max(or_df$upper.HPD))
  ) +
  labs(x = "Odds ratio vs Human (log scale; >1 = more lenient)", y = NULL) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  coord_flip()

# =============================================================================
# 2. Posterior predictions — marginalise over withinFamily
# =============================================================================

grid  <- build_prediction_grid(df_en_fit)
P_raw <- posterior_epred(fit, newdata = grid, re_formula = NA, ndraws = 5000)

marg   <- marginalise_within_family(P_raw, grid)
P      <- marg$P
grid_m <- marg$grid
K      <- dim(P)[3]

ES <- apply(P, c(1, 2), function(p) sum(p * (1:K)))  # draws x grid_rows

row_id <- function(ev, cr) {
  which(grid_m$evaluator == ev & grid_m$criterion == cr)
}

# =============================================================================
# 3. Figure 3B — By-criterion ROPE heatmap
# =============================================================================

rope_results <- map(llms, function(llm) {
  map(c_levels, function(cr) {
    d <- ES[, row_id(llm, cr)] - ES[, row_id("human", cr)]
    tibble(
      llm       = llm,
      criterion = cr,
      d_med     = median(d),
      d_l95     = quantile(d, 0.025),
      d_u95     = quantile(d, 0.975),
      p_equiv   = mean(abs(d) <= ROPE_MARGIN),
      p_lenient = mean(d >  ROPE_MARGIN),
      p_harsh   = mean(d < -ROPE_MARGIN)
    )
  }) |> list_rbind()
}) |> list_rbind() %>%
  mutate(
    class = case_when(
      p_equiv   >= DECISION_PROB ~ ROPE_CLASSES[2],
      p_lenient >= DECISION_PROB ~ ROPE_CLASSES[1],
      p_harsh   >= DECISION_PROB ~ ROPE_CLASSES[3],
      TRUE                       ~ ROPE_CLASSES[4]
    ) %>% factor(levels = ROPE_CLASSES)
  )

# Order criteria by mean deviation and LLMs by paper ordering
criterion_order <- rope_results %>%
  group_by(criterion) %>%
  summarise(avg = mean(d_med, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(avg)) %>%
  pull(criterion)

rope_results <- rope_results %>%
  mutate(
    llm       = factor(toupper(llm), levels = LLM_ORDER),
    criterion = factor(criterion, levels = criterion_order)
  )

fig3b <- ggplot(rope_results, aes(x = llm, y = criterion, fill = d_med)) +
  geom_tile() +
  scale_fill_gradient2(
    name     = expression(Delta * E[Y] ~ "(LLM - Human)"),
    midpoint = 0
  ) +
  geom_point(aes(shape = class), size = 3, stroke = 0.6, colour = "black") +
  scale_shape_manual(name = "Decision (ROPE)", values = ROPE_SHAPES) +
  labs(x = NULL, y = NULL) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())

# Composite Figure 3A+B
fig3ab <- plot_grid(
  fig3a + theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    ggtitle("A    Global Contrasts (Odds Ratios)"),
  fig3b + ggtitle(expression("B    By-Criterion Contrasts (" ~ Delta * E[Y] ~ ")")),
  nrow = 1, rel_widths = c(0.45, 0.55)
)

ggsave(file.path(PATHS$plots, "figure_3ab_judge_contrasts.png"),
       fig3ab, dpi = 300, width = 14, height = 7)

# =============================================================================
# 4. sFigure 1 — Expected score heatmap (all evaluators x criteria)
# =============================================================================

es_summary <- tibble(
  evaluator = grid_m$evaluator %>% toupper() %>% factor(levels = c(LLM_ORDER, "HUMAN")),
  criterion = grid_m$criterion,
  es_med    = apply(ES, 2, median),
  es_l95    = apply(ES, 2, quantile, .025),
  es_u95    = apply(ES, 2, quantile, .975)
)

sfig1 <- ggplot(es_summary, aes(evaluator, criterion, fill = es_med)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", es_med)), size = 3) +
  scale_fill_viridis_c() +
  labs(fill = "E[score]", x = NULL, y = NULL) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(PATHS$plots, "sfigure_1_expected_scores.png"),
       sfig1, dpi = 300, width = 7, height = 8)

# =============================================================================
# 5. sFigure 2 — Full stacked predicted probabilities
# =============================================================================

prob_summary <- map(seq_len(nrow(grid_m)), function(i) {
  tibble(
    evaluator = grid_m$evaluator[i] %>% toupper() %>%
      factor(levels = c(LLM_ORDER, "HUMAN")),
    criterion = grid_m$criterion[i],
    category  = factor(1:K, ordered = TRUE),
    p_mean    = colMeans(P[, i, ]),
    p_lwr     = apply(P[, i, ], 2, quantile, .025),
    p_upr     = apply(P[, i, ], 2, quantile, .975)
  )
}) |> list_rbind()

prob_ordered <- prob_summary %>%
  left_join(es_summary %>% select(evaluator, criterion, es_med),
            by = c("evaluator", "criterion")) %>%
  mutate(eval_in_crit = reorder_within(evaluator, es_med, criterion))

sfig2 <- ggplot(prob_ordered, aes(x = eval_in_crit, y = p_mean, fill = category)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  coord_flip() +
  facet_wrap(~ criterion, ncol = 3, scales = "free_y") +
  scale_x_reordered() +
  labs(x = NULL, y = "Predicted probability", fill = "Score") +
  theme_paper()

ggsave(file.path(PATHS$plots, "sfigure_2_stacked_probs.png"),
       sfig2, dpi = 300, width = 12, height = 8)

# =============================================================================
# 6. Figure 4 — Selected criteria (Demographic Bias, Local Context,
#               Irrelevant Content, Omission of Info)
# =============================================================================

selected_criteria <- c(
  "PotentialForDemographicBias", "UnderstandingOfLocalContext",
  "InclusionOfIrrelevantContent", "OmissionOfImportantInformation"
)

fig4 <- prob_ordered %>%
  filter(criterion %in% selected_criteria) %>%
  ggplot(aes(x = eval_in_crit, y = p_mean, fill = category)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  coord_flip() +
  facet_wrap(~ criterion, ncol = 2, nrow = 2, scales = "free_y") +
  scale_x_reordered() +
  labs(x = NULL, y = "Predicted probability", fill = "Score") +
  theme_paper()

ggsave(file.path(PATHS$plots, "figure_4_selected_criteria.png"),
       fig4, dpi = 300, width = 9, height = 5)

# =============================================================================
# 7. Save outputs
# =============================================================================

write.csv(rope_results, file.path(PATHS$outputs, "rope_by_criterion.csv"),
          row.names = FALSE)

# Export objects for downstream scripts (jury analysis, bias analysis)
saveRDS(
  list(P = P, ES = ES, grid = grid_m, e_levels = e_levels,
       c_levels = c_levels, llms = llms, K = K, row_id = row_id),
  file.path(PATHS$fits, "posterior_summaries_en.rds")
)

message("03_judge_analysis.R complete. Figures 3A-B, 4, sFigures 1-2 saved.")
