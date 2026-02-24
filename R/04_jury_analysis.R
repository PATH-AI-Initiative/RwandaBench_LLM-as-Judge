# ============================================================================
# 04_jury_analysis.R — Jury construction and jury vs human contrasts
# ============================================================================
# Constructs three LLM juries (equal-weight, L1-optimal, L2-optimal) and
# evaluates their alignment with human evaluators using the same ROPE
# framework applied to individual judges.
#
# Produces: Figure 3C  (Jury by-criterion ROPE heatmap)
#           Global severity forest plot (judges + juries vs human)
#
# Inputs:   fits/fit_en.rds, fits/df_en_fit.rds
#           fits/posterior_summaries_en.rds (from 03_judge_analysis.R)
# Outputs:  fits/jury_weights.rds
#           outputs/jury_rope_by_criterion.csv
#           outputs/global_severity.csv
#           plots/figure_3c_jury_contrasts.png
#           plots/figure_3_full.png (composite of 3A + 3B + 3C)
#           plots/global_severity.png

if (!exists("PATHS")) source("R/00_utils.R")

suppressPackageStartupMessages({
  library(quadprog)
  library(lpSolve)
})

# --- Load model outputs from 03 ----------------------------------------------

post <- readRDS(file.path(PATHS$fits, "posterior_summaries_en.rds"))

fit       <- readRDS(file.path(PATHS$fits, "fit_en.rds"))
df_en_fit <- readRDS(file.path(PATHS$fits, "df_en_fit.rds"))

ES       <- post$ES
grid_m   <- post$grid
e_levels <- post$e_levels
c_levels <- post$c_levels
llms     <- post$llms
K        <- post$K
row_id   <- post$row_id

# =============================================================================
# 1. Jury Weight Optimisation
# =============================================================================

# Posterior-mean expected scores per evaluator x criterion
EY_mean <- apply(ES, 2, mean)
ey_tbl  <- grid_m %>% mutate(ey = EY_mean)

y_target <- ey_tbl %>%
  filter(evaluator == "human") %>%
  arrange(criterion) %>%
  pull(ey)

X_pred <- map_dfc(llms, function(ev) {
  ey_tbl %>% filter(evaluator == ev) %>% arrange(criterion) %>% pull(ey)
}) %>% as.matrix()
colnames(X_pred) <- llms

J <- ncol(X_pred)
C <- nrow(X_pred)

# --- Equal weights ---
w_equal <- rep(1 / J, J)

# --- L2 (minimise sum of squared errors) ---
# min ||Xw - y||^2  s.t.  sum(w) = 1, w >= 0
# quadprog::solve.QP convention: first `meq` columns of Amat are equalities,
# so the sum-to-one constraint must come before the non-negativity constraints.
Dmat <- t(X_pred) %*% X_pred + 1e-8 * diag(J)
dvec <- as.vector(t(X_pred) %*% y_target)
Amat <- cbind(matrix(1, nrow = J, ncol = 1), diag(J))
bvec <- c(1, rep(0, J))

sol_qp <- tryCatch(
  quadprog::solve.QP(Dmat, dvec, Amat, bvec, meq = 1),
  error = function(e) NULL
)
w_l2 <- if (!is.null(sol_qp)) sol_qp$solution else w_equal
w_l2[w_l2 < 0] <- 0
w_l2 <- if (sum(w_l2) == 0) w_equal else w_l2 / sum(w_l2)

# --- L1 (minimise sum of absolute errors) ---
# LP formulation: min sum(r+ + r-)  s.t.  Xw - r+ + r- = y, sum(w)=1, all >= 0
n_vars <- J + 2 * C
obj    <- c(rep(0, J), rep(1, 2 * C))

const_mat <- matrix(0, nrow = C + 1, ncol = n_vars)
const_rhs <- c(y_target, 1)
const_dir <- rep("=", C + 1)

for (i in seq_len(C)) {
  const_mat[i, 1:J]         <- X_pred[i, ]
  const_mat[i, J + i]       <- -1   # r+
  const_mat[i, J + C + i]   <-  1   # r-
}
const_mat[C + 1, 1:J] <- 1

lp_sol <- lpSolve::lp("min", obj, const_mat, const_dir, const_rhs)
w_l1   <- if (lp_sol$status == 0) lp_sol$solution[1:J] else w_equal
w_l1[w_l1 < 0] <- 0
w_l1 <- if (sum(w_l1) == 0) w_equal else w_l1 / sum(w_l1)

# --- Assemble and save weights ---
jury_weights <- tibble(
  model = llms,
  equal = as.numeric(w_equal),
  L1    = as.numeric(w_l1),
  L2    = as.numeric(w_l2)
)
saveRDS(jury_weights, file.path(PATHS$fits, "jury_weights.rds"))

message("Jury weights:")
print(jury_weights)

# =============================================================================
# 2. Jury E[Y] by criterion and ROPE classification
# =============================================================================

W <- list(equal = w_equal, L1 = w_l1, L2 = w_l2)

# Map LLM evaluator levels to weight vector positions
map_llm <- tibble(evaluator = llms, model_up = toupper(llms)) %>%
  left_join(jury_weights %>% mutate(model_up = toupper(model)),
            by = "model_up")

jury_es_for_criterion <- function(cr, weights_vec) {
  M <- sapply(map_llm$evaluator, function(ev) ES[, row_id(ev, cr)])
  as.numeric(M %*% weights_vec)
}

jury_rope <- imap(W, function(w, jury_name) {
  map(c_levels, function(cr) {
    d <- jury_es_for_criterion(cr, w) - ES[, row_id("human", cr)]
    tibble(
      jury      = jury_name,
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
    ) %>% factor(levels = ROPE_CLASSES),
    jury      = factor(jury, levels = c("equal", "L1", "L2")),
    criterion = factor(criterion, levels = c_levels)
  )

# =============================================================================
# 3. Figure 3C — Jury by-criterion ROPE heatmap
# =============================================================================

fig3c <- ggplot(jury_rope, aes(x = jury, y = criterion, fill = d_med)) +
  geom_tile() +
  scale_fill_gradient2(
    name = expression(Delta * E[Y] ~ "(Jury - Human)"),
    midpoint = 0
  ) +
  geom_point(aes(shape = class), size = 3, stroke = 0.6, colour = "black") +
  scale_shape_manual(name = "Decision (ROPE)", values = ROPE_SHAPES) +
  labs(x = NULL, y = NULL) +
  theme_paper() +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), panel.grid = element_blank())

ggsave(file.path(PATHS$plots, "figure_3c_jury_contrasts.png"),
       fig3c, dpi = 300, width = 6, height = 7)

# =============================================================================
# 4. Global severity: judges + juries vs human (forest plot)
# =============================================================================

gs_eval_draws <- function(ev) {
  m <- sapply(c_levels, function(cr) ES[, row_id(ev, cr)])
  rowMeans(m)
}

gs_human <- gs_eval_draws("human")

# Individual LLM judges
gs_llm <- map(llms, function(ev) {
  d <- gs_eval_draws(ev) - gs_human
  tibble(label = toupper(ev), group = "LLM",
         d_med = median(d), d_l95 = quantile(d, 0.025), d_u95 = quantile(d, 0.975))
}) |> list_rbind()

# Juries
gs_jury <- imap(W, function(w, jury_name) {
  m <- sapply(c_levels, function(cr) {
    M_cr <- sapply(map_llm$evaluator, function(ev) ES[, row_id(ev, cr)])
    as.numeric(M_cr %*% w)
  })
  d <- rowMeans(m) - gs_human
  tibble(label = paste0("JURY-", jury_name), group = "Jury",
         d_med = median(d), d_l95 = quantile(d, 0.025), d_u95 = quantile(d, 0.975))
}) |> list_rbind()

gs_all <- bind_rows(gs_llm, gs_jury)

p_gs <- ggplot(gs_all, aes(y = reorder(label, d_med), x = d_med)) +
  geom_point() +
  geom_errorbarh(aes(xmin = d_l95, xmax = d_u95), height = 0) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(x = "Median difference in expected scores (AI - Human)", y = NULL) +
  theme_paper()

ggsave(file.path(PATHS$plots, "global_severity.png"),
       p_gs, dpi = 300, width = 7, height = 5)

# =============================================================================
# 5. Composite Figure 3 (A + B + C)
# =============================================================================

# Reload fig3a and fig3b objects — if running standalone, re-generate from 03
if (exists("fig3a") && exists("fig3b")) {
  fig3_full <- plot_grid(
    fig3a + theme(axis.text.x = element_text(angle = 45, hjust = 1)),
    fig3b, fig3c,
    nrow = 1, rel_widths = c(0.5, 1, 0.5),
    labels = c("A", "B", "C")
  )
  ggsave(file.path(PATHS$plots, "figure_3_full.png"),
         fig3_full, dpi = 300, width = 18, height = 6)
}

# =============================================================================
# 6. Save outputs
# =============================================================================

write.csv(jury_rope, file.path(PATHS$outputs, "jury_rope_by_criterion.csv"),
          row.names = FALSE)
write.csv(gs_all, file.path(PATHS$outputs, "global_severity.csv"),
          row.names = FALSE)

message("04_jury_analysis.R complete. Jury weights, Figure 3C, and severity plot saved.")
