# ============================================================================
# 05_bias_analysis.R — Length bias and within-family bias
# ============================================================================
# Analyses two sources of evaluator bias:
#   A) Length bias: do evaluators systematically prefer longer responses?
#   B) Within-family bias: do evaluators prefer responses from their own
#      model family (e.g., GPT-5 rating GPT-4o responses more favourably)?
#
# Both are extracted from the evaluator-specific interaction terms in the
# fitted Bayesian ordinal model using emtrends on the link (logit) scale,
# then converted to odds ratios.
#
# Produces: Figure 2A (length bias forest plot)
#           Figure 2B (within-family bias forest plot)
#           Figure 2  (composite panel)
#
# Inputs:   fits/fit_en.rds, fits/df_en_fit.rds
# Outputs:  outputs/length_bias_or.csv
#           outputs/within_family_bias_or.csv
#           plots/figure_2_bias.png

if (!exists("PATHS")) source("R/00_utils.R")

suppressPackageStartupMessages(library(coda))

fit       <- readRDS(file.path(PATHS$fits, "fit_en.rds"))
df_en_fit <- readRDS(file.path(PATHS$fits, "df_en_fit.rds"))

e_levels <- levels(df_en_fit$evaluator)
llms     <- setdiff(e_levels, "human")

# Empirical probability of withinFamily == 1 per evaluator (for marginalisation)
w_e <- df_en_fit %>%
  group_by(evaluator) %>%
  summarise(w = mean(withinFamily == 1, na.rm = TRUE), .groups = "drop")

# =============================================================================
# A. Length Bias (evaluator x z_len interaction)
# =============================================================================
# emtrends extracts the slope of z_len (on the logit scale) for each evaluator,
# conditioning on withinFamily = 0 and withinFamily = 1 separately. We then
# marginalise over withinFamily using the empirical weights.

tr0 <- emtrends(fit, ~ evaluator, var = "z_len",
                at = list(withinFamily = 0), re_formula = NA)
tr1 <- emtrends(fit, ~ evaluator, var = "z_len",
                at = list(withinFamily = 1), re_formula = NA)

D0 <- as.matrix(as.mcmc(tr0))
D1 <- as.matrix(as.mcmc(tr1))

eval_order <- as_tibble(tr0)$evaluator
w_map <- w_e %>% mutate(evaluator = factor(evaluator, levels = eval_order)) %>%
  arrange(evaluator)
w_vec <- w_map$w

# Marginalised posterior draws on logit scale
beta_draws <- sweep(D0, 2, 1 - w_vec, `*`) + sweep(D1, 2, w_vec, `*`)

length_bias <- tibble(
  evaluator = toupper(eval_order),
  logOR     = apply(beta_draws, 2, median),
  logOR_l   = apply(beta_draws, 2, quantile, 0.025),
  logOR_u   = apply(beta_draws, 2, quantile, 0.975)
) %>%
  mutate(
    OR   = exp(logOR),
    OR_l = exp(logOR_l),
    OR_u = exp(logOR_u),
    evaluator = factor(evaluator, levels = c("HUMAN", LLM_ORDER))
  )

fig2a <- ggplot(length_bias, aes(y = evaluator, x = OR)) +
  geom_point() +
  geom_errorbarh(aes(xmin = OR_l, xmax = OR_u), height = 0) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(x = "Odds ratio per +1 SD in response length", y = NULL) +
  theme_paper()

# =============================================================================
# B. Within-Family Bias (evaluator x withinFamily interaction)
# =============================================================================
# emtrends extracts the slope of withinFamily (0 -> 1) for each evaluator,
# at the population level with z_len = 0.

tr_wf <- emtrends(fit, ~ evaluator, var = "withinFamily",
                  at = list(z_len = 0), re_formula = NA)

wf_summary <- summary(tr_wf)
wf_bias <- as.data.frame(wf_summary) %>%
  rename(logOR = withinFamily.trend, l = lower.HPD, u = upper.HPD) %>%
  mutate(
    OR        = exp(logOR),
    OR_l      = exp(l),
    OR_u      = exp(u),
    evaluator = factor(toupper(evaluator), levels = c("HUMAN", LLM_ORDER))
  )

fig2b <- ggplot(wf_bias, aes(y = evaluator, x = OR)) +
  geom_point() +
  geom_errorbarh(aes(xmin = OR_l, xmax = OR_u), height = 0) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(x = "Odds ratio for within-family responses", y = NULL) +
  theme_paper()

# =============================================================================
# Composite Figure 2
# =============================================================================

fig2 <- plot_grid(
  fig2a + ggtitle("A    Length Bias"),
  fig2b + ggtitle("B    Within-Family Bias"),
  nrow = 2
)

ggsave(file.path(PATHS$plots, "figure_2_bias.png"),
       fig2, dpi = 300, width = 7, height = 7)

# =============================================================================
# Save outputs
# =============================================================================

write.csv(length_bias, file.path(PATHS$outputs, "length_bias_or.csv"),
          row.names = FALSE)
write.csv(wf_bias, file.path(PATHS$outputs, "within_family_bias_or.csv"),
          row.names = FALSE)

message("05_bias_analysis.R complete. Figure 2 saved.")
