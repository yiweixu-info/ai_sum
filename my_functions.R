# =============================================================================
# my_functions.R
# Helper functions used in data_analysis.Rmd.
# =============================================================================

library(dplyr)
library(emmeans)
library(sandwich)
library(lmtest)
library(car)

# -----------------------------------------------------------------------------
# One-way ANCOVA with planned contrasts (H1, H2 and RQ1; Table 1)
#
# Fits dv ~ iv + covariates, then, using HC3 robust standard errors:
#   * planned contrasts on the estimated marginal means (Holm-adjusted)
#   * a joint F test of the planned contrasts (the test of H1 / H2), with
#     partial eta squared
#   * the pairwise comparison of the two planned contrasts (RQ1), with Cohen's d
# -----------------------------------------------------------------------------
ancova_analysis <- function(data, dv, iv, covariates = NULL, planned_contrasts) {
  formula <- as.formula(paste(dv, "~", paste(c(iv, covariates), collapse = " + ")))
  model <- lm(formula, data = data)
  robust_vcov <- sandwich::vcovHC(model, type = "HC3")

  # Estimated marginal means with robust covariance
  emms <- emmeans(model, specs = iv, vcov. = robust_vcov)

  cat("=== Planned contrasts (Holm-Bonferroni adjusted, HC3 SEs) ===\n")
  planned <- contrast(emms, method = planned_contrasts, adjust = "holm")
  print(summary(planned))

  cat("\n=== Joint test of the planned contrasts ===\n")
  joint <- test(planned, joint = TRUE)
  print(joint)
  eta_sq_partial <- (joint$F.ratio * joint$df1) / (joint$F.ratio * joint$df1 + joint$df2)
  cat("Partial eta squared =", round(eta_sq_partial, 4), "\n")

  cat("\n=== Comparison of the planned contrasts (RQ1) ===\n")
  comparison <- contrast(planned, method = "pairwise")
  print(summary(comparison))
  comparison_d <- eff_size(planned, method = "pairwise",
                           sigma = sigma(model), edf = df.residual(model))
  print(comparison_d)

  invisible(list(model = model, emmeans = emms, planned = planned, joint = joint,
                 eta_sq_partial = eta_sq_partial, comparison = comparison,
                 comparison_d = comparison_d))
}

# -----------------------------------------------------------------------------
# Collect one outcome's ancova_analysis() results into rows of Table 1.
# `flip` names the contrasts that were coded in the "toward the stance"
# direction (e.g., control - harm); their sign is flipped for display so the
# rows read "harm vs control" as in the manuscript. Their p values, and the
# comparison of contrasts, are unaffected.
# -----------------------------------------------------------------------------
table1_rows <- function(res, outcome, flip = character(0)) {
  pc <- as.data.frame(summary(res$planned))
  sgn <- ifelse(pc$contrast %in% flip, -1, 1)
  cmp <- as.data.frame(summary(res$comparison))
  cmp_d <- as.data.frame(summary(res$comparison_d))
  data.frame(
    Outcome = outcome,
    Contrast = as.character(pc$contrast),
    Estimate = round(sgn * pc$estimate, 3),
    SE = round(pc$SE, 3),
    t = round(sgn * pc$t.ratio, 3),
    df = pc$df,
    p_holm = signif(pc$p.value, 3),
    d = round(sgn * pc$estimate / sigma(res$model), 3),
    `Contrast of contrasts (RQ1)` = c(sprintf("t(%d) = %.2f, p = %.3f, d = %.2f",
                                          cmp$df, cmp$t.ratio, cmp$p.value, cmp_d$effect.size), ""),
    `Joint test` = c(sprintf("F(%d, %d) = %.2f, p %s, partial eta sq = %.3f",
                             res$joint$df1, res$joint$df2, res$joint$F.ratio,
                             ifelse(res$joint$p.value < .001, "< .001",
                                    sprintf("= %.3f", res$joint$p.value)),
                             res$eta_sq_partial), ""),
    check.names = FALSE
  )
}

# -----------------------------------------------------------------------------
# Moderation model with robust SEs (RQ2A, RQ2B; Figures 3 and 4)
#
# Fits outcome ~ (dummies) * moderator + covariates, prints the HC3 coefficient
# table, and returns the interaction term for `pred` plus the Johnson-Neyman
# analysis of `pred` across the moderator range 1-6.
# -----------------------------------------------------------------------------
moderation_jn <- function(data, outcome, dummies, pred, moderator, covariates) {
  formula <- as.formula(paste0(outcome, " ~ (", paste(dummies, collapse = " + "), ") * ",
                               moderator, " + ", paste(covariates, collapse = " + ")))
  model <- lm(formula, data = data)
  robust_vcov <- sandwich::vcovHC(model, type = "HC3")
  coefs <- coeftest(model, vcov. = robust_vcov)

  term <- paste0(pred, ":", moderator)
  jn <- interactions::johnson_neyman(model, pred = !!pred, modx = !!moderator,
                                     vmat = robust_vcov, mod.range = c(1, 6),
                                     title = " ")
  list(model = model, coefs = coefs, jn = jn,
       interaction = data.frame(B = coefs[term, "Estimate"], SE = coefs[term, "Std. Error"],
                                t = coefs[term, "t value"], p = coefs[term, "Pr(>|t|)"]))
}

# Moderator values (within 1-6) at which the simple effect is significant,
# as text, e.g. "familiar < 4.77". The significant region is read from the
# confidence bands; where it starts or ends inside 1-6, the exact
# Johnson-Neyman bound is reported.
jn_region <- function(jn, moderator) {
  cb <- jn$cbands
  sig <- cb$Significance == "Significant"
  if (!any(sig)) return("none within 1-6")
  x <- cb[[moderator]]
  bounds <- unname(jn$bounds)
  exact <- function(a, b) {               # JN bound lying between grid points a and b
    hit <- bounds[bounds >= min(a, b) & bounds <= max(a, b)]
    if (length(hit)) hit[1] else a
  }
  runs <- rle(sig)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  pieces <- character(0)
  for (k in which(runs$values)) {
    lo <- if (starts[k] > 1) exact(x[starts[k] - 1], x[starts[k]]) else x[starts[k]]
    hi <- if (ends[k] < length(x)) exact(x[ends[k]], x[ends[k] + 1]) else x[ends[k]]
    pieces <- c(pieces,
                if (starts[k] == 1 && ends[k] == length(x)) "whole range 1-6"
                else if (starts[k] == 1) sprintf("%s < %.2f", moderator, hi)
                else if (ends[k] == length(x)) sprintf("%s > %.2f", moderator, lo)
                else sprintf("%.2f < %s < %.2f", lo, moderator, hi))
  }
  paste(pieces, collapse = "; ")
}

# -----------------------------------------------------------------------------
# 2 x 2 factorial ANCOVA (RQ3): Type III tests with HC3 robust SEs,
# partial eta squared, and Tukey-adjusted post hoc comparisons.
# Uses sum-to-zero contrasts so the Type III main effects are marginal effects.
# -----------------------------------------------------------------------------
factorial_ancova <- function(data, dv, iv1, iv2, covariates) {
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))

  data[[iv1]] <- droplevels(as.factor(data[[iv1]]))
  data[[iv2]] <- droplevels(as.factor(data[[iv2]]))
  formula <- as.formula(paste(dv, "~", iv1, "*", iv2, "+", paste(covariates, collapse = " + ")))
  model <- lm(formula, data = data)

  cat("=== ANCOVA (Type III, HC3) ===\n")
  anova_results <- car::Anova(model, type = "III", white.adjust = "hc3")
  print(anova_results)

  cat("\n=== Partial eta squared ===\n")
  a <- as.data.frame(anova_results)
  df_error <- a["Residuals", "Df"]
  rows <- setdiff(rownames(a), c("(Intercept)", "Residuals"))
  eta <- (a[rows, "F"] * a[rows, "Df"]) / (a[rows, "F"] * a[rows, "Df"] + df_error)
  print(data.frame(Effect = rows, Partial_Eta_Sq = round(eta, 4)))

  cat("\n=== Post hoc comparisons (Tukey, HC3) ===\n")
  emms <- emmeans(model, as.formula(paste("~", iv1, "*", iv2)),
                  vcov. = sandwich::vcovHC(model, type = "HC3"))
  print(pairs(emms, adjust = "tukey"))

  invisible(list(model = model, anova = anova_results))
}

# Cronbach's alpha for a set of items (complete cases)
cronbach_alpha <- function(items) {
  items <- na.omit(items)
  k <- ncol(items)
  k / (k - 1) * (1 - sum(apply(items, 2, var)) / var(rowSums(items)))
}
