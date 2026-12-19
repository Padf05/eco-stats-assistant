# stats_engine.R
# Assumption-first statistical decision tree (CLAUDE.md section 4).
#   Stage 0  : pre-flight gate (complete cases, sample size, response type)
#   Branch 1 : correlation
#   Branch 2 : group comparisons
#   Branch 3 : regression and count / occurrence models
#
# Every run_*() function returns the standardized list:
#   title, selected_method, assumptions_df, rationale, model_fit,
#   summary_table, plot_obj, r_code
# plus a few extras used by the app: method_key, n_used, n_dropped,
# posthoc_table, packages.
# Pure functions only: no reactivity, no `input$`.

# ---- Formatting helpers ------------------------------------------------------

fmt_p <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("NA")
  if (p < 0.001) "< 0.001" else sprintf("%.3f", p)
}

p_phrase <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)

fmt_num <- function(x, digits = 2) formatC(x, digits = digits, format = "f")

#' Validation error with its own class, so the app and tests can catch it.
#' `r_message` keeps the raw R error a plain message wraps, so the app can
#' translate it (translate_r_error()) and show it under the explanation.
validation_error <- function(msg, r_message = NULL) {
  stop(structure(class = c("eco_validation_error", "error", "condition"),
                 list(message = msg, call = NULL, r_message = r_message)))
}

assumption_row <- function(check, metric, p_value, status) {
  data.frame(Check = check, Metric = metric, P_Value = as.numeric(p_value),
             Status = status, stringsAsFactors = FALSE)
}

code_block <- function(...) paste(c(...), collapse = "\n")

# suppressWarnings: a first-time package load can warn (e.g. glmmTMB about its TMB build), which is
# not about any model, so it must not reach a fit's warning list or the convergence row.
has_pkg <- function(pkg) suppressWarnings(requireNamespace(pkg, quietly = TRUE))

#' TRUE when EMA runs inside a web browser (Shinylive / webR), where packages cannot be installed.
in_browser <- function() identical(R.version$os, "emscripten")

#' What a student can do about a missing package: install it on a computer, or use RStudio
#' when the app runs in the browser.
missing_pkg_hint <- function(pkg) {
  if (in_browser()) {
    sprintf("'%s' is not available in the browser version of EMA; run EMA in RStudio for this check", pkg)
  } else {
    sprintf("install '%s' for a proper test", pkg)
  }
}

#' Run an expression and keep any warnings it raised (for a convergence row).
capture_warnings <- function(expr) {
  msgs <- character(0)
  value <- withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = unique(msgs))
}

# ---- Stage 0: pre-flight gate ------------------------------------------------

#' Keep complete cases for the chosen columns and enforce n >= 3.
preflight <- function(df, cols) {
  cols <- unique(cols)
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    validation_error(paste0("Column(s) not found in the data: ", paste(missing_cols, collapse = ", ")))
  }
  df_clean <- stats::na.omit(df[, cols, drop = FALSE])
  attr(df_clean, "na.action") <- NULL
  rownames(df_clean) <- NULL
  n <- nrow(df_clean)
  if (n < 3) {
    validation_error(sprintf(
      "At least 3 complete observations are needed, but only %d row(s) have values for all of: %s.",
      n, paste(cols, collapse = ", ")))
  }
  for (cn in cols) {
    if (is.numeric(df_clean[[cn]]) && any(is.infinite(df_clean[[cn]]))) {
      validation_error(sprintf("'%s' contains infinite values (Inf/-Inf); remove or recode them first.", cn))
    }
  }
  list(df_clean = df_clean, n = n, n_dropped = nrow(df) - n)
}

preflight_code <- function(cols, n, n_dropped) {
  code_block(
    "# Keep only the rows where every variable used here has a value.",
    sprintf("df_clean <- na.omit(df[, c(%s)])", paste(r_str(cols), collapse = ", ")),
    sprintf("nrow(df_clean)   # %d complete rows used, %d dropped for missing values", n, n_dropped)
  )
}

sample_size_row <- function(n, n_dropped) {
  assumption_row("Sample size (complete cases)",
                 sprintf("n = %d (%d row%s with missing values dropped)", n, n_dropped,
                         if (n_dropped == 1) "" else "s"),
                 NA, "Pass")
}

#' Skewness, from `moments` when installed (same formula otherwise).
calc_skewness <- function(x) {
  if (has_pkg("moments")) return(moments::skewness(x))
  m <- mean(x)
  mean((x - m)^3) / mean((x - m)^2)^1.5
}

#' Normality check following Stage 0 sample-size rules.
#' Returns list(pass, metric, p_value, method).
normality_test <- function(x) {
  n <- length(x)
  if (n < 3) {
    return(list(pass = FALSE, metric = sprintf("n = %d (too few to test)", n), p_value = NA, method = "none"))
  }
  if (length(unique(x)) < 3) {
    return(list(pass = FALSE, metric = "Fewer than 3 distinct values", p_value = NA, method = "none"))
  }
  if (n <= 5000) {
    st <- stats::shapiro.test(x)
    return(list(pass = st$p.value >= 0.05, metric = sprintf("Shapiro-Wilk W = %.3f", st$statistic),
                p_value = st$p.value, method = "shapiro"))
  }
  sk <- calc_skewness(x)
  list(pass = abs(sk) <= 1, metric = sprintf("n > 5000: |skewness| = %.2f (limit 1.0)", abs(sk)),
       p_value = NA, method = "skewness")
}

#' `guard = TRUE` mirrors normality_test() for values that may have fewer than
#' 3 distinct values (shapiro.test() stops when all values are identical).
normality_code <- function(var_expr, n, guard = FALSE) {
  if (n <= 5000 && guard) {
    sprintf("if (length(unique(%s)) >= 3) shapiro.test(%s) else \"fewer than 3 distinct values: cannot be tested\"   # p >= 0.05 means 'looks normal'",
            var_expr, var_expr)
  } else if (n <= 5000) {
    sprintf("shapiro.test(%s)   # p >= 0.05 means 'looks normal'", var_expr)
  } else {
    sprintf("moments::skewness(%s)   # large sample: |skewness| <= 1 counts as normal enough", var_expr)
  }
}

#' Tag the response: Binary, Count, Continuous (or Categorical for text).
tag_response <- function(y) {
  v <- y[!is.na(y)]
  if (is.logical(v) || length(unique(v)) == 2) return("Binary")
  if (!is.numeric(v)) return("Categorical")
  if (all(v >= 0) && all(abs(v - round(v)) < 1e-8)) return("Count")
  "Continuous"
}

#' The two values of a binary response, lowest first; the second becomes 1.
#' Sorted by value (numbers numerically, factors by level, FALSE before TRUE):
#' sorting as text would put "10" before "9" and code 9 as the event.
binary_values <- function(yv) as.character(sort(unique(yv)))

#' Generated code for the VIF check. It mirrors vif_row(): car::vif() stops on
#' perfectly collinear predictors (shown as NA coefficients), so the script checks first.
vif_code <- function(fit_name, threshold_note) {
  c(sprintf("if (anyNA(coef(%s))) {", fit_name),
    "  # An NA coefficient means a predictor is an exact copy (or sum) of others: drop one; VIF cannot be computed.",
    sprintf("  names(coef(%s))[is.na(coef(%s))]", fit_name, fit_name),
    "} else {",
    sprintf("  car::vif(%s)   # %s", fit_name, threshold_note),
    "}")
}

#' Collinearity row from car::vif(). Perfectly collinear predictors (aliased
#' coefficients) make car::vif() stop, so report that as a Warning instead.
vif_row <- function(fit) {
  v <- tryCatch(car::vif(fit), error = function(e) NULL)
  if (is.null(v)) {
    return(assumption_row("Collinearity (VIF)", "Perfectly collinear predictors (aliased coefficients); drop one", NA, "Warning"))
  }
  if (is.matrix(v)) v <- v[, "GVIF^(1/(2*Df))"]^2
  assumption_row("Collinearity (VIF)", sprintf("max VIF = %.2f (%s); warn above 5", max(v), names(v)[which.max(v)]),
                 NA, if (max(v) > 5) "Warning" else "Pass")
}

#' Number of values outside [Q1 - 3*IQR, Q3 + 3*IQR].
count_extreme_outliers <- function(v) {
  q <- stats::quantile(v, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  sum(v < q[1] - 3 * iqr | v > q[2] + 3 * iqr)
}

OUTLIER_FUNCTION_CODE <- code_block(
  "# Count 'extreme' outliers: values more than 3 x IQR beyond the quartiles.",
  "count_extreme_outliers <- function(v) {",
  "  q <- quantile(v, c(0.25, 0.75), names = FALSE)",
  "  iqr <- q[2] - q[1]",
  "  sum(v < q[1] - 3 * iqr | v > q[2] + 3 * iqr)",
  "}"
)

require_numeric <- function(df_clean, col, role) {
  if (!is.numeric(df_clean[[col]])) {
    validation_error(sprintf("'%s' must be numeric to be used as %s.", col, role))
  }
}

#' A column with a single repeated value has no variation to analyse.
#' Number of coefficients (intercept included) a model with these predictors estimates;
#' each text / factor predictor adds one per category beyond the first.
n_model_coefficients <- function(d, x_vars) {
  mm <- tryCatch(stats::model.matrix(stats::as.formula(paste("~", paste(r_name(x_vars), collapse = " + "))), data = d),
                 error = function(e) NULL)
  if (is.null(mm)) length(x_vars) + 1 else ncol(mm)
}

too_many_coefficients_msg <- paste(
  "Only %d complete rows, but the model needs %d coefficients (each category of a text predictor counts as one),",
  "so it would fit the data perfectly and nothing could be checked. Use a grouping column with fewer categories, fewer predictors, or more data.")

require_variation <- function(df_clean, col, role) {
  if (length(unique(df_clean[[col]])) < 2) {
    validation_error(sprintf("'%s' has the same value in every complete row, so it cannot be used as %s.", col, role))
  }
}

# ---- Branch 1: correlation ---------------------------------------------------

#' Correlation between two numeric variables, choosing Pearson, Spearman or Kendall.
run_correlation <- function(df, x, y) {
  if (length(x) != 1 || length(y) != 1) validation_error("Pick one variable for x and one for y.")
  if (identical(x, y)) validation_error("Pick two different variables to correlate.")
  pf <- preflight(df, c(x, y))
  d <- pf$df_clean
  n <- pf$n
  require_numeric(d, x, "a correlation variable")
  require_numeric(d, y, "a correlation variable")
  require_variation(d, x, "a correlation variable")
  require_variation(d, y, "a correlation variable")

  nx <- normality_test(d[[x]])
  ny <- normality_test(d[[y]])
  ox <- count_extreme_outliers(d[[x]])
  oy <- count_extreme_outliers(d[[y]])
  normal_ok <- nx$pass && ny$pass
  outlier_ok <- ox == 0 && oy == 0

  tie_ratio <- c(length(unique(d[[x]])) / n, length(unique(d[[y]])) / n)
  heavy_ties <- n < 30 && any(tie_ratio < 0.80)

  method <- if (normal_ok && outlier_ok) {
    "pearson"
  } else if (!normal_ok && heavy_ties) {
    "kendall"
  } else {
    "spearman"
  }
  method_label <- c(pearson = "Pearson's r", spearman = "Spearman's rho", kendall = "Kendall's tau")[[method]]

  fit <- if (method == "pearson") {
    stats::cor.test(d[[x]], d[[y]], method = "pearson")
  } else {
    stats::cor.test(d[[x]], d[[y]], method = method, exact = FALSE)
  }

  # Assumptions table
  norm_status <- function(t) if (t$pass) "Pass" else "Fail"
  tie_rows <- if (n < 30) {
    rbind(
      assumption_row(paste("Ties:", x), sprintf("unique ratio = %.2f (limit 0.80)", tie_ratio[1]), NA,
                     if (tie_ratio[1] < 0.80) "Warning" else "Pass"),
      assumption_row(paste("Ties:", y), sprintf("unique ratio = %.2f (limit 0.80)", tie_ratio[2]), NA,
                     if (tie_ratio[2] < 0.80) "Warning" else "Pass")
    )
  } else {
    assumption_row("Ties", "n >= 30: ties have little influence", NA, "Pass")
  }
  assumptions_df <- rbind(
    sample_size_row(n, pf$n_dropped),
    assumption_row(paste("Normality:", x), nx$metric, nx$p_value, norm_status(nx)),
    assumption_row(paste("Normality:", y), ny$metric, ny$p_value, norm_status(ny)),
    assumption_row(paste("Extreme outliers:", x), sprintf("%d value(s) beyond 3 x IQR", ox), NA,
                   if (ox == 0) "Pass" else "Fail"),
    assumption_row(paste("Extreme outliers:", y), sprintf("%d value(s) beyond 3 x IQR", oy), NA,
                   if (oy == 0) "Pass" else "Fail"),
    tie_rows
  )

  est <- unname(fit$estimate)
  ci <- if (!is.null(fit$conf.int)) fit$conf.int else c(NA, NA)
  summary_table <- data.frame(
    Method = method_label, Estimate = round(est, 3),
    Statistic = sprintf("%s = %s", names(fit$statistic), fmt_num(fit$statistic, 2)),
    P_Value = fit$p.value, N = n,
    CI_95_Lower = round(ci[1], 3), CI_95_Upper = round(ci[2], 3),
    stringsAsFactors = FALSE
  )

  # Plain-English rationale
  why <- switch(method,
    pearson = "Both variables looked normally distributed with no extreme outliers, so Pearson's r (which measures a straight-line relationship) was used.",
    spearman = sprintf("%s, so the rank-based Spearman's rho was used because it does not assume normality and is not pulled around by extreme values.",
                       if (!normal_ok && !outlier_ok) "At least one variable was not normally distributed and extreme outliers were present"
                       else if (!normal_ok) "At least one variable was not normally distributed"
                       else "Extreme outliers were present"),
    kendall = "At least one variable was not normally distributed and the small sample has many tied values, so Kendall's tau was used because it handles ties better than Spearman's rho."
  )
  strength <- if (abs(est) < 0.1) "negligible" else if (abs(est) < 0.3) "weak" else if (abs(est) < 0.5) "moderate" else "strong"
  direction <- if (est > 0) "positive" else "negative"
  trend <- if (est > 0) "higher" else "lower"
  finding <- if (fit$p.value < 0.05) {
    sprintf("There is a %s %s association between %s and %s (%s = %.2f, %s): sampling points with higher %s tend to have %s %s.",
            strength, direction, x, y, method_label, est, p_phrase(fit$p.value), x, trend, y)
  } else {
    sprintf("There is no clear evidence of an association between %s and %s (%s = %.2f, %s).",
            x, y, method_label, est, p_phrase(fit$p.value))
  }
  rationale <- paste(why, finding, "Remember that correlation alone does not show that one variable causes the other.")
  es <- effect_size(
    method_label, est, EFFECT_CUTS$r,
    switch(method,
      pearson = sprintf("The coefficient is itself the effect size: r-squared = %s, so the two variables share about %s of their variation.",
                        fmt_num(est^2), pct(est^2)),
      spearman = sprintf("The coefficient is itself the effect size: rho-squared = %s, so the ranks of the two variables share about %s of their variation.",
                         fmt_num(est^2), pct(est^2)),
      kendall = "The coefficient is itself the effect size. Kendall's tau is usually smaller than r or rho for the same relationship, so treat the size label as a rough guide."
    ),
    c("# The correlation coefficient is itself the effect size. |r| 0.1 small, 0.3 medium, 0.5 large.",
      "unname(result$estimate)")
  )

  subtitle <- sprintf("%s = %.2f, %s, n = %d", method_label, est, p_phrase(fit$p.value), n)
  plot_code <- plot_code_correlation(x, y, method, subtitle)
  plot_obj <- build_plot_from_code(plot_code, d)
  diag <- run_diagnostics(list(
    note = QQ_NOTE,
    chunks = c(diag_chunk_qq(sprintf("df_clean$%s", r_name(x)), paste("Normal Q-Q plot of", x), paste("Is", x, "normally distributed?")),
               diag_chunk_qq(sprintf("df_clean$%s", r_name(y)), paste("Normal Q-Q plot of", y), paste("Is", y, "normally distributed?")))
  ), diag_env(d))

  test_line <- if (method == "pearson") {
    sprintf("result <- cor.test(df_clean$%s, df_clean$%s, method = \"pearson\")", r_name(x), r_name(y))
  } else {
    sprintf("result <- cor.test(df_clean$%s, df_clean$%s, method = \"%s\", exact = FALSE)", r_name(x), r_name(y), method)
  }
  r_code <- code_block(
    sprintf("# ==== Correlation: %s vs %s ====", x, y),
    "",
    "# ---- Step 1: complete cases ----",
    preflight_code(c(x, y), n, pf$n_dropped),
    "",
    "# ---- Step 2: is each variable normally distributed? ----",
    normality_code(sprintf("df_clean$%s", r_name(x)), n),
    normality_code(sprintf("df_clean$%s", r_name(y)), n),
    "",
    "# ---- Step 3: any extreme outliers? ----",
    OUTLIER_FUNCTION_CODE,
    sprintf("count_extreme_outliers(df_clean$%s)", r_name(x)),
    sprintf("count_extreme_outliers(df_clean$%s)", r_name(y)),
    "",
    "# ---- Step 4: ties (only matter when n < 30) ----",
    "# Share of distinct values; below 0.80 means many tied values.",
    sprintf("length(unique(df_clean$%s)) / nrow(df_clean)", r_name(x)),
    sprintf("length(unique(df_clean$%s)) / nrow(df_clean)", r_name(y)),
    "",
    sprintf("# ---- Step 5: run the chosen test: %s ----", method_label),
    test_line,
    "result",
    effect_size_code(es, 6),
    "",
    "# ---- Step 7: plot ----",
    "library(ggplot2)",
    plot_code,
    "",
    diag$code
  )

  list(
    title = sprintf("Correlation: %s vs %s", x, y),
    selected_method = method_label,
    assumptions_df = assumptions_df,
    rationale = rationale,
    model_fit = fit,
    summary_table = summary_table,
    plot_obj = plot_obj,
    r_code = r_code,
    method_key = method,
    n_used = n,
    n_dropped = pf$n_dropped,
    posthoc_table = NULL,
    effect_size = es,
    diag_plots = diag$plots,
    diag_note = diag$note
  )
}

# ---- Effect sizes: "How big is the effect?" ----------------------------------
# A p-value says whether there is evidence of an effect; an effect size says how
# big it is. Rule-of-thumb cut-offs (small / medium / large):
#   Cohen's d 0.2 / 0.5 / 0.8 and r 0.1 / 0.3 / 0.5 (Cohen 1988)
#   eta-squared 0.01 / 0.06 / 0.14 and R-squared 0.02 / 0.13 / 0.26 (Cohen 1988)
#   epsilon-squared (an eta-squared of the ranks): the same cut-offs as eta-squared
EFFECT_CUTS <- list(
  d = c(0.2, 0.5, 0.8),
  r = c(0.1, 0.3, 0.5),
  eta2 = c(0.01, 0.06, 0.14),
  eps2 = c(0.01, 0.06, 0.14),
  r2 = c(0.02, 0.13, 0.26)
)

#' "negligible", "small", "medium" or "large" for |value| against three cut-offs.
effect_size_label <- function(value, cuts) {
  v <- abs(value)
  if (is.null(cuts) || length(v) != 1 || !is.finite(v)) return(NA_character_)
  if (v < cuts[1]) "negligible" else if (v < cuts[2]) "small" else if (v < cuts[3]) "medium" else "large"
}

#' One effect size for the app: what was measured, its value, a size label (NA when
#' the measure has no standard cut-offs), a plain-English sentence and the R code.
#' Returns NULL when the value cannot be computed (e.g. zero spread).
effect_size <- function(measure, value, cuts, sentence, code) {
  if (length(value) != 1 || !is.finite(value)) return(NULL)
  list(measure = measure, value = unname(value), size = effect_size_label(value, cuts),
       sentence = sentence, code = code)
}

#' Short form for the app, e.g. "Cohen's d = 0.84 (large)".
effect_size_text <- function(es) {
  if (is.null(es)) return("")
  sprintf("%s = %s%s", es$measure, fmt_num(es$value, 2), if (is.na(es$size)) "" else sprintf(" (%s)", es$size))
}

#' The R code that computes the effect size, as a numbered step of the script.
effect_size_code <- function(es, step) {
  if (is.null(es)) return(NULL)
  c("", sprintf("# ---- Step %s: how big is the effect? ----", step), es$code)
}

pct <- function(x) sprintf("%.0f%%", 100 * x)

#' Effect size for two independent groups: Cohen's d (t-tests) or rank-biserial r (Mann-Whitney).
two_group_effect <- function(key, yv, gv, y, g, fit) {
  lev <- levels(gv)
  a <- yv[gv == lev[1]]
  b <- yv[gv == lev[2]]
  pick <- c(sprintf("group_1 <- df_clean$%s[df_clean$%s == %s]", r_name(y), r_name(g), r_str(lev[1])),
            sprintf("group_2 <- df_clean$%s[df_clean$%s == %s]", r_name(y), r_name(g), r_str(lev[2])))
  if (key == "mann_whitney") {
    rb <- 2 * unname(fit$statistic) / (length(a) * length(b)) - 1
    hi <- if (rb >= 0) lev[1] else lev[2]
    lo <- if (rb >= 0) lev[2] else lev[1]
    return(effect_size(
      "rank-biserial r", rb, EFFECT_CUTS$r,
      sprintf("A value picked at random from %s is higher than one picked from %s in about %s of pairs (tied pairs count as half; 50%% would mean no difference).",
              hi, lo, pct((abs(rb) + 1) / 2)),
      c("# Rank-biserial r: from -1 to 1; 0 = no difference. |r| 0.1 small, 0.3 medium, 0.5 large.",
        "# W (the test statistic) counts the pairs where group 1 is higher, plus half the tied pairs.",
        pick,
        "2 * unname(result$statistic) / (length(group_1) * length(group_2)) - 1")
    ))
  }
  if (key == "student_t") {
    sd_used <- sqrt(((length(a) - 1) * stats::var(a) + (length(b) - 1) * stats::var(b)) / (length(a) + length(b) - 2))
    sd_code <- "sd_pooled <- sqrt(((length(group_1) - 1) * var(group_1) + (length(group_2) - 1) * var(group_2)) / (length(group_1) + length(group_2) - 2))"
    sd_words <- "pooled standard deviations"
  } else {
    # Welch: the groups have different spreads, so use the average of the two variances.
    sd_used <- sqrt((stats::var(a) + stats::var(b)) / 2)
    sd_code <- "sd_pooled <- sqrt((var(group_1) + var(group_2)) / 2)   # average of the two variances (spreads differ)"
    sd_words <- "standard deviations (averaged over the two groups)"
  }
  d <- (mean(a) - mean(b)) / sd_used
  effect_size(
    "Cohen's d", d, EFFECT_CUTS$d,
    sprintf("The mean of %s is %s %s %s than the mean of %s.", lev[1], fmt_num(abs(d)), sd_words,
            if (d >= 0) "higher" else "lower", lev[2]),
    c("# Cohen's d: difference in means measured in standard deviations. |d| 0.2 small, 0.5 medium, 0.8 large.",
      pick, sd_code,
      "(mean(group_1) - mean(group_2)) / sd_pooled")
  )
}

#' Effect size for two paired groups: Cohen's d of the differences (d_z) or the
#' matched-pairs rank-biserial r. `diffs` are group 1 minus group 2, unit by unit.
paired_effect <- function(key, diffs, lev) {
  if (key == "paired_t") {
    dz <- mean(diffs) / stats::sd(diffs)
    return(effect_size(
      "Cohen's d (paired)", dz, EFFECT_CUTS$d,
      sprintf("On average, units were %s standard deviations of the differences %s in %s than in %s.",
              fmt_num(abs(dz)), if (dz >= 0) "higher" else "lower", lev[1], lev[2]),
      c("# Cohen's d for paired data (d_z): mean difference / SD of the differences.",
        "# |d| 0.2 small, 0.5 medium, 0.8 large.",
        "mean(differences) / sd(differences)")
    ))
  }
  nz <- diffs[diffs != 0]
  rk <- rank(abs(nz))
  rb <- (sum(rk[nz > 0]) - sum(rk[nz < 0])) / sum(rk)
  effect_size(
    "rank-biserial r (paired)", rb, EFFECT_CUTS$r,
    if (abs(rb) < 0.1) {
      sprintf("There is no consistent change between %s and %s. The scale runs from -1 (every unit higher in %s) to +1 (every unit higher in %s).",
              lev[1], lev[2], lev[2], lev[1])
    } else {
      sprintf("Units tend to be higher in %s. The scale runs from -1 (every unit higher in %s) to +1 (every unit higher in %s).",
              if (rb >= 0) lev[1] else lev[2], lev[2], lev[1])
    },
    c("# Matched-pairs rank-biserial r: from -1 to 1; 0 = no consistent change. |r| 0.1 small, 0.3 medium, 0.5 large.",
      "nonzero <- differences[differences != 0]   # the signed-rank test ignores zero differences",
      "ranks <- rank(abs(nonzero))",
      "(sum(ranks[nonzero > 0]) - sum(ranks[nonzero < 0])) / sum(ranks)")
  )
}

#' Effect size for 3+ independent groups: eta-squared (ANOVAs) or epsilon-squared (Kruskal-Wallis).
many_group_effect <- function(key, d, y, g, fml_text, fit) {
  if (key == "kruskal") {
    n <- nrow(d)
    if (n <= nlevels(factor(d[[g]]))) return(NULL)   # one value per group: the size cannot be judged
    e2 <- unname(fit$statistic) / (n - 1)
    return(effect_size(
      "epsilon-squared", e2, EFFECT_CUTS$eps2,
      sprintf("The groups explain about %s of the variation in the ranks of %s.", pct(e2), y),
      c("# Epsilon-squared: share of the variation in the ranks explained by the groups (0 to 1).",
        "# 0.01 small, 0.06 medium, 0.14 large (the eta-squared rules of thumb, applied to ranks).",
        "unname(result$statistic) / (nrow(df_clean) - 1)   # H / (n - 1)")
    ))
  }
  aov_fit <- if (key == "anova") fit else stats::aov(stats::as.formula(fml_text), data = d)
  ss <- summary(aov_fit)[[1]][["Sum Sq"]]
  e2 <- ss[1] / sum(ss)
  effect_size(
    "eta-squared", e2, EFFECT_CUTS$eta2,
    sprintf("The groups explain about %s of the variation in %s.", pct(e2), y),
    c("# Eta-squared: share of the total variation explained by the groups (0 to 1).",
      "# 0.01 small, 0.06 medium, 0.14 large.",
      if (key == "anova") "ss <- summary(fit)[[1]][[\"Sum Sq\"]]"
      else sprintf("ss <- summary(aov(%s, data = df_clean))[[1]][[\"Sum Sq\"]]   # sums of squares, used only to describe the size", fml_text),
      "ss[1] / sum(ss)   # between-group / total sum of squares")
  )
}

#' Effect size for a regression without random effects.
regression_effect <- function(key, fit, d, y) {
  if (key %in% c("ols", "ols_hc3")) {
    s <- summary(fit)
    return(effect_size(
      "R-squared", s$r.squared, EFFECT_CUTS$r2,
      sprintf("The predictors explain %s of the variation in %s (adjusted R-squared = %s, which accounts for the number of predictors).",
              pct(s$r.squared), y, fmt_num(s$adj.r.squared)),
      c("# R-squared: share of the variation in the response explained by the predictors (0 to 1).",
        "# 0.02 small, 0.13 medium, 0.26 large.",
        "summary(fit)$r.squared",
        "summary(fit)$adj.r.squared   # adjusted for the number of predictors")
    ))
  }
  if (key == "rlm") {
    r2 <- stats::cor(stats::fitted(fit), d[[y]])^2
    return(effect_size(
      "pseudo R-squared", r2, EFFECT_CUTS$r2,
      sprintf("The fitted values and the observed %s share about %s of their variation (squared correlation; robust regression has no ordinary R-squared).",
              y, pct(r2)),
      c("# Pseudo R-squared: squared correlation between fitted and observed values (0 to 1).",
        "# Robust regression has no ordinary R-squared. 0.02 small, 0.13 medium, 0.26 large (rough guide).",
        sprintf("cor(fitted(fit), df_clean$%s)^2", r_name(y)))
    ))
  }
  if (key %in% c("gamma", "poisson", "negbin", "logistic")) {
    de <- max(0, 1 - fit$deviance / fit$null.deviance)
    ratio <- switch(key, gamma = "multipliers", logistic = "odds ratios", "rate ratios")
    return(effect_size(
      "deviance explained", de, NULL,
      sprintf("The predictors explain %s of the deviance (a pseudo R-squared for GLMs). It has no standard small/medium/large cut-offs: judge each predictor's effect from the %s and their 95%% confidence intervals in the table.",
              pct(de), ratio),
      c("# Deviance explained: a pseudo R-squared for GLMs (0 to 1), with no standard size cut-offs.",
        "1 - fit$deviance / fit$null.deviance")
    ))
  }
  NULL
}

#' Add 95% Wald confidence intervals on the ratio scale (exp of the coefficient
#' interval) next to a GLM's rate ratios, odds ratios or multipliers.
add_ratio_ci <- function(tab, fit) {
  ci <- exp(stats::confint.default(fit))
  idx <- match(tab$Term, rownames(ci))
  tab$CI_95_Lower <- round(ci[idx, 1], 4)
  tab$CI_95_Upper <- round(ci[idx, 2], 4)
  tab
}

RATIO_CI_CODE <- "exp(confint.default(fit))   # 95% confidence intervals for the ratios (Wald); an interval that includes 1 means 'no clear effect'"

# ---- Branch 2: group comparisons ---------------------------------------------

htest_table <- function(fit, label) {
  df_val <- if (!is.null(fit$parameter)) paste(fmt_num(fit$parameter, 1), collapse = ", ") else NA
  data.frame(
    Test = label,
    Statistic = sprintf("%s = %s", names(fit$statistic), fmt_num(fit$statistic, 3)),
    DF = df_val,
    P_Value = fit$p.value,
    stringsAsFactors = FALSE
  )
}

group_stats_table <- function(y, g) {
  data.frame(
    Group = levels(g),
    N = as.integer(tapply(y, g, length)),
    Mean = round(as.numeric(tapply(y, g, mean)), 2),
    SD = round(as.numeric(tapply(y, g, stats::sd)), 2),
    Median = round(as.numeric(tapply(y, g, stats::median)), 2),
    stringsAsFactors = FALSE
  )
}

#' Compare a numeric response between groups (2+ levels), optionally paired.
run_group_comparison <- function(df, y, g, paired_id = NULL) {
  if (length(y) != 1 || length(g) != 1) validation_error("Pick one response variable and one grouping variable.")
  if (!is.null(paired_id) && (identical(paired_id, "") || identical(paired_id, "None"))) paired_id <- NULL
  if (identical(y, g)) validation_error("The response and the grouping variable must be different columns.")
  if (!is.null(paired_id) && paired_id %in% c(y, g)) {
    validation_error("The pairing ID must be a different column from the response and the group.")
  }
  cols <- c(y, g, paired_id)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  n <- pf$n
  require_numeric(d, y, "the response")
  require_variation(d, y, "the response")
  d[[g]] <- factor(d[[g]])
  k <- nlevels(d[[g]])
  if (k < 2) validation_error(sprintf("'%s' has only one group after removing missing values; at least 2 are needed.", g))
  if (k > 20) validation_error(sprintf("'%s' has %d groups; pick a grouping variable with 20 or fewer categories.", g, k))

  fml <- stats::as.formula(paste(r_name(y), "~", r_name(g)))
  fml_text <- paste(r_name(y), "~", r_name(g))
  yv <- d[[y]]
  gv <- d[[g]]
  lev <- levels(gv)
  group_n <- as.integer(table(gv))
  group_stats <- group_stats_table(yv, gv)

  setup_code <- code_block(
    "# ---- Step 1: complete cases ----",
    preflight_code(cols, n, pf$n_dropped),
    sprintf("df_clean$%s <- factor(df_clean$%s)   # treat the groups as categories", r_name(g), r_name(g)),
    sprintf("table(df_clean$%s)   # observations per group", r_name(g))
  )

  if (!is.null(paired_id) && k == 2) {
    res <- paired_two_groups(d, y, g, paired_id, lev, pf, setup_code)
  } else if (!is.null(paired_id)) {
    res <- paired_many_groups(d, y, g, paired_id, fml_text, pf, setup_code, group_stats)
  } else {
    res <- independent_groups(d, y, g, fml, fml_text, k, pf, setup_code, group_stats)
  }

  subtitle <- sprintf("%s, %s", res$selected_method, p_phrase(res$p_value))
  plot_code <- plot_code_groups(y, g, subtitle, paired_id)
  res$plot_obj <- build_plot_from_code(plot_code, d)
  diag <- run_diagnostics(res$diag_spec, diag_env(d, res$model_fit, differences = res$differences))
  res$diag_plots <- diag$plots
  res$diag_note <- diag$note
  res$r_code <- code_block(res$r_code, "", "# ---- Plot ----", "library(ggplot2)", plot_code, "", diag$code)
  res$title <- sprintf("Group comparison: %s by %s%s", y, g, if (is.null(paired_id)) "" else " (paired)")
  res$n_used <- n
  res$n_dropped <- pf$n_dropped
  res$p_value <- NULL
  if (is.null(res$effect_size)) res["effect_size"] <- list(NULL)   # repeated measures with 3+ groups: none
  res[c("title", "selected_method", "assumptions_df", "rationale", "model_fit", "summary_table",
        "plot_obj", "r_code", "method_key", "n_used", "n_dropped", "posthoc_table", "group_stats",
        "effect_size", "diag_plots", "diag_note")]
}

#' Pick the highest/lowest group for the interpretation sentence.
describe_group_difference <- function(group_stats, y, use_median, p_value) {
  stat <- if (use_median) group_stats$Median else group_stats$Mean
  label <- if (use_median) "median" else "mean"
  hi <- which.max(stat)
  lo <- which.min(stat)
  if (p_value < 0.05) {
    sprintf("The groups differ in %s (%s): %s had the highest %s (%s) and %s the lowest (%s).",
            y, p_phrase(p_value), group_stats$Group[hi], label, fmt_num(stat[hi]),
            group_stats$Group[lo], fmt_num(stat[lo]))
  } else {
    sprintf("There is no clear evidence that %s differs between the groups (%s); %s values ranged from %s (%s) to %s (%s).",
            y, p_phrase(p_value), label, fmt_num(stat[lo]), group_stats$Group[lo], fmt_num(stat[hi]), group_stats$Group[hi])
  }
}

levene_check <- function(d, fml, fml_text) {
  if (has_pkg("car")) {
    lt <- car::leveneTest(fml, data = d)
    p <- lt[1, "Pr(>F)"]
    # p is NA when every group has zero spread (F = 0/0): treat as not equal-variance.
    list(pass = isTRUE(p >= 0.05),
         row = assumption_row("Equal variances (Levene)", sprintf("F = %.2f", lt[1, "F value"]), p,
                              if (isTRUE(p >= 0.05)) "Pass" else "Fail"),
         code = sprintf("car::leveneTest(%s, data = df_clean)   # p >= 0.05 means variances are similar", fml_text))
  } else {
    ft <- stats::fligner.test(fml, data = d)
    list(pass = isTRUE(ft$p.value >= 0.05),
         row = assumption_row("Equal variances (Fligner-Killeen; install 'car' for Levene)",
                              sprintf("chi-squared = %.2f", ft$statistic), ft$p.value,
                              if (isTRUE(ft$p.value >= 0.05)) "Pass" else "Fail"),
         code = sprintf("fligner.test(%s, data = df_clean)   # p >= 0.05 means variances are similar", fml_text))
  }
}

group_normality <- function(yv, gv) {
  lev <- levels(gv)
  tests <- lapply(lev, function(l) normality_test(yv[gv == l]))
  sizes <- as.integer(table(gv))
  skews <- vapply(lev, function(l) {
    v <- yv[gv == l]
    if (length(unique(v)) < 3) NA_real_ else calc_skewness(v)
  }, numeric(1))
  all_pass <- all(vapply(tests, function(t) t$pass, logical(1)))
  large_ok <- all(sizes >= 30) && all(!is.na(skews)) && all(abs(skews) < 2)
  overall <- all_pass || large_ok
  rows <- do.call(rbind, lapply(seq_along(lev), function(i) {
    status <- if (tests[[i]]$pass) "Pass" else if (large_ok) "Warning" else "Fail"
    assumption_row(sprintf("Normality within '%s' (n = %d)", lev[i], sizes[i]),
                   tests[[i]]$metric, tests[[i]]$p_value, status)
  }))
  if (!all_pass && large_ok) {
    rows <- rbind(rows, assumption_row("Large-sample allowance",
                                       "All groups n >= 30 and |skewness| < 2", NA, "Pass"))
  }
  list(pass = overall, rows = rows, large_ok = large_ok && !all_pass)
}

group_normality_code <- function(y, g, n_max) {
  if (n_max <= 5000) {
    sprintf("tapply(df_clean$%s, df_clean$%s, function(v) if (length(unique(v)) >= 3) shapiro.test(v) else 'fewer than 3 distinct values: cannot be tested')   # one test per group; p >= 0.05 means 'looks normal'", r_name(y), r_name(g))
  } else {
    # Mirrors normality_test() group by group: smaller groups still get Shapiro-Wilk.
    sprintf("tapply(df_clean$%s, df_clean$%s, function(v) if (length(unique(v)) < 3) 'fewer than 3 distinct values: cannot be tested' else if (length(v) > 5000) moments::skewness(v) else shapiro.test(v))   # groups over 5000: |skewness| <= 1 counts as normal; smaller groups: Shapiro-Wilk p >= 0.05",
            r_name(y), r_name(g))
  }
}

independent_groups <- function(d, y, g, fml, fml_text, k, pf, setup_code, group_stats) {
  yv <- d[[y]]
  gv <- d[[g]]
  norm <- group_normality(yv, gv)
  lev_chk <- levene_check(d, fml, fml_text)
  normal_ok <- norm$pass
  var_ok <- lev_chk$pass
  skew_note <- "# Large-sample allowance: every group has n >= 30 and |skewness| < 2."

  posthoc <- NULL
  if (k == 2) {
    if (normal_ok && var_ok) {
      key <- "student_t"; label <- "Student's t-test"
      fit <- stats::t.test(fml, data = d, var.equal = TRUE)
      test_code <- sprintf("result <- t.test(%s, data = df_clean, var.equal = TRUE)\nresult", fml_text)
      why <- "Both groups looked normally distributed and had similar variances, so Student's t-test was used."
    } else if (normal_ok) {
      key <- "welch_t"; label <- "Welch's t-test"
      fit <- stats::t.test(fml, data = d, var.equal = FALSE)
      test_code <- sprintf("result <- t.test(%s, data = df_clean, var.equal = FALSE)\nresult", fml_text)
      why <- "Both groups looked normally distributed but their variances differed, so Welch's t-test (which does not assume equal variances) was used."
    } else {
      key <- "mann_whitney"; label <- "Mann-Whitney U (Wilcoxon rank-sum)"
      fit <- stats::wilcox.test(fml, data = d, exact = FALSE)
      test_code <- sprintf("result <- wilcox.test(%s, data = df_clean, exact = FALSE)\nresult", fml_text)
      why <- "At least one group was not normally distributed, so the rank-based Mann-Whitney U test was used because it compares the groups without assuming normality."
    }
    summary_table <- htest_table(fit, label)
    p_value <- fit$p.value
  } else {
    if (normal_ok && var_ok) {
      key <- "anova"; label <- "One-Way ANOVA + Tukey HSD"
      fit <- stats::aov(fml, data = d)
      tab <- summary(fit)[[1]]
      summary_table <- data.frame(
        Term = trimws(rownames(tab)), DF = tab[["Df"]], Sum_Sq = round(tab[["Sum Sq"]], 3),
        Mean_Sq = round(tab[["Mean Sq"]], 3), F_Value = round(tab[["F value"]], 3),
        P_Value = tab[["Pr(>F)"]], stringsAsFactors = FALSE
      )
      p_value <- tab[["Pr(>F)"]][1]
      # TukeyHSD() fails on group names that are not valid R names (e.g. "g-1"), so refit on a tidy copy.
      tk <- tryCatch(stats::TukeyHSD(fit)[[1]], error = function(e) {
        tidy <- data.frame(y = yv, g = gv)
        stats::TukeyHSD(stats::aov(y ~ g, data = tidy))[[1]]
      })
      posthoc <- data.frame(Comparison = rownames(tk), Difference = round(tk[, "diff"], 3),
                            CI_95_Lower = round(tk[, "lwr"], 3), CI_95_Upper = round(tk[, "upr"], 3),
                            P_Adjusted = tk[, "p adj"], row.names = NULL, stringsAsFactors = FALSE)
      test_code <- code_block(
        sprintf("fit <- aov(%s, data = df_clean)", fml_text),
        "summary(fit)",
        "TukeyHSD(fit)   # which pairs of groups differ?"
      )
      why <- "All groups looked normally distributed with similar variances, so a one-way ANOVA was used, followed by Tukey's HSD to find which pairs of groups differ."
    } else if (normal_ok) {
      key <- "welch_anova"; label <- "Welch's ANOVA"
      fit <- stats::oneway.test(fml, data = d, var.equal = FALSE)
      summary_table <- htest_table(fit, label)
      p_value <- fit$p.value
      test_code <- sprintf("result <- oneway.test(%s, data = df_clean, var.equal = FALSE)\nresult", fml_text)
      why <- "All groups looked normally distributed but their variances differed, so Welch's ANOVA (which does not assume equal variances) was used."
    } else {
      key <- "kruskal"; label <- "Kruskal-Wallis + pairwise Wilcoxon (BH)"
      fit <- stats::kruskal.test(fml, data = d)
      summary_table <- htest_table(fit, label)
      p_value <- fit$p.value
      pw <- stats::pairwise.wilcox.test(yv, gv, p.adjust.method = "BH", exact = FALSE)
      pm <- pw$p.value
      idx <- which(!is.na(pm), arr.ind = TRUE)
      posthoc <- data.frame(Comparison = paste(rownames(pm)[idx[, 1]], "-", colnames(pm)[idx[, 2]]),
                            P_Adjusted = pm[idx], row.names = NULL, stringsAsFactors = FALSE)
      test_code <- code_block(
        sprintf("result <- kruskal.test(%s, data = df_clean)", fml_text),
        "result",
        "# Which pairs differ? Benjamini-Hochberg (BH) adjustment controls false discoveries.",
        sprintf("pairwise.wilcox.test(df_clean$%s, df_clean$%s, p.adjust.method = \"BH\", exact = FALSE)",
                r_name(y), r_name(g))
      )
      why <- "At least one group was not normally distributed, so the rank-based Kruskal-Wallis test was used, followed by pairwise Wilcoxon tests with a Benjamini-Hochberg correction."
    }
  }
  if (norm$large_ok) why <- paste(why, "(Some groups failed the Shapiro-Wilk test, but every group has at least 30 observations and only mild skew, so the parametric test is still reliable.)")

  use_median <- key %in% c("mann_whitney", "kruskal")
  rationale <- paste(why, describe_group_difference(group_stats, y, use_median, p_value))
  es <- if (k == 2) two_group_effect(key, yv, gv, y, g, fit) else many_group_effect(key, d, y, g, fml_text, fit)

  r_code <- code_block(
    sprintf("# ==== Group comparison: %s by %s ====", y, g),
    "",
    setup_code,
    "",
    "# ---- Step 2: is the response normal within each group? ----",
    group_normality_code(y, g, max(table(gv))),
    if (norm$large_ok) skew_note else NULL,
    "",
    "# ---- Step 3: are the group variances similar? ----",
    lev_chk$code,
    "",
    sprintf("# ---- Step 4: run the chosen test: %s ----", label),
    test_code,
    effect_size_code(es, 5)
  )

  list(selected_method = label, method_key = key,
       assumptions_df = rbind(sample_size_row(pf$n, pf$n_dropped), norm$rows, lev_chk$row),
       rationale = rationale, model_fit = fit, summary_table = summary_table,
       posthoc_table = posthoc, group_stats = group_stats, r_code = r_code, p_value = p_value,
       effect_size = es, diag_spec = diag_spec_groups(y, g))
}

#' Normal Q-Q plot for each group (the within-group normality check, drawn).
diag_spec_groups <- function(y, g) {
  list(note = paste(QQ_NOTE, "There is one panel per group, because normality was checked within each group."),
       chunks = paste(c(
         "# Normal Q-Q plot for each group: is the response normal within every group?",
         sprintf("ggplot(df_clean, aes(sample = %s)) +", r_name(y)),
         sprintf("  stat_qq(alpha = 0.7, size = 2, colour = \"%s\") +", ECO_GREEN),
         sprintf("  stat_qq_line(colour = \"%s\") +", ECO_BLUE),
         sprintf("  facet_wrap(~ %s, scales = \"free\") +   # one panel per group", r_name(g)),
         sprintf("  labs(title = %s, subtitle = \"Look for points close to the line in every panel\", x = \"Theoretical quantiles (normal)\", y = \"Sample quantiles\") +",
                 r_str(paste("Normal Q-Q plot of", y, "within each group"))),
         DIAG_THEME
       ), collapse = "\n"))
}

paired_two_groups <- function(d, y, g, paired_id, lev, pf, setup_code) {
  a <- d[d[[g]] == lev[1], ]
  b <- d[d[[g]] == lev[2], ]
  if (anyDuplicated(a[[paired_id]]) || anyDuplicated(b[[paired_id]])) {
    validation_error(sprintf("Each '%s' must appear at most once per group for a paired test.", paired_id))
  }
  b <- b[match(a[[paired_id]], b[[paired_id]]), ]
  keep <- !is.na(b[[y]])
  a <- a[keep, ]
  b <- b[keep, ]
  n_pairs <- nrow(a)
  if (n_pairs < 3) validation_error(sprintf("Only %d complete pair(s) found; a paired test needs at least 3.", n_pairs))

  diffs <- a[[y]] - b[[y]]
  if (all(diffs == 0)) {
    validation_error(sprintf("Every unit has the same '%s' in both groups (all paired differences are 0), so there is no difference to test.", y))
  }
  nd <- normality_test(diffs)
  if (nd$pass) {
    key <- "paired_t"; label <- "Paired t-test"
    fit <- stats::t.test(a[[y]], b[[y]], paired = TRUE)
    test_line <- "result <- t.test(group_1$%s, group_2$%s, paired = TRUE)"
    why <- "The same units were measured in both groups, and the paired differences looked normally distributed, so a paired t-test was used."
  } else {
    key <- "paired_wilcoxon"; label <- "Wilcoxon signed-rank (paired)"
    fit <- stats::wilcox.test(a[[y]], b[[y]], paired = TRUE, exact = FALSE)
    test_line <- "result <- wilcox.test(group_1$%s, group_2$%s, paired = TRUE, exact = FALSE)"
    why <- "The same units were measured in both groups, but the paired differences were not normally distributed, so the Wilcoxon signed-rank test was used."
  }
  md <- mean(diffs)
  finding <- if (fit$p.value < 0.05) {
    sprintf("On average %s was %s higher in %s than in %s for the same unit (%s).",
            y, fmt_num(abs(md)), if (md > 0) lev[1] else lev[2], if (md > 0) lev[2] else lev[1], p_phrase(fit$p.value))
  } else {
    sprintf("There is no clear evidence of a within-unit difference in %s between %s and %s (mean difference = %s, %s).",
            y, lev[1], lev[2], fmt_num(md), p_phrase(fit$p.value))
  }
  gs <- group_stats_table(c(a[[y]], b[[y]]), factor(rep(lev, each = n_pairs), levels = lev))
  es <- paired_effect(key, diffs, lev)

  r_code <- code_block(
    sprintf("# ==== Paired comparison: %s, %s vs %s (pairs matched by %s) ====", y, lev[1], lev[2], paired_id),
    "",
    setup_code,
    "",
    "# ---- Step 2: line up the pairs ----",
    sprintf("group_1 <- df_clean[df_clean$%s == %s, ]", r_name(g), r_str(lev[1])),
    sprintf("group_2 <- df_clean[df_clean$%s == %s, ]", r_name(g), r_str(lev[2])),
    sprintf("group_2 <- group_2[match(group_1$%s, group_2$%s), ]   # same unit on the same row", r_name(paired_id), r_name(paired_id)),
    sprintf("keep <- !is.na(group_2$%s)   # drop units measured only once", r_name(y)),
    "group_1 <- group_1[keep, ]",
    "group_2 <- group_2[keep, ]",
    "",
    "# ---- Step 3: are the paired differences normal? ----",
    sprintf("differences <- group_1$%s - group_2$%s", r_name(y), r_name(y)),
    normality_code("differences", n_pairs, guard = TRUE),
    "",
    sprintf("# ---- Step 4: run the chosen test: %s ----", label),
    sprintf(test_line, r_name(y), r_name(y)),
    "result",
    effect_size_code(es, 5)
  )

  list(selected_method = label, method_key = key,
       assumptions_df = rbind(
         sample_size_row(pf$n, pf$n_dropped),
         assumption_row("Complete pairs", sprintf("%d units measured in both groups", n_pairs), NA, "Pass"),
         assumption_row("Normality of paired differences", nd$metric, nd$p_value, if (nd$pass) "Pass" else "Fail")
       ),
       rationale = paste(why, finding), model_fit = fit,
       summary_table = cbind(htest_table(fit, label), Mean_Difference = round(md, 3), N_Pairs = n_pairs),
       posthoc_table = NULL, group_stats = gs, r_code = r_code, p_value = fit$p.value,
       differences = diffs, effect_size = es,
       diag_spec = list(note = paste(QQ_NOTE, "A paired test only needs the differences within each unit to be normal."),
                        chunks = diag_chunk_qq("differences", "Normal Q-Q plot of the paired differences",
                                               "Are the paired differences normally distributed?")))
}

paired_many_groups <- function(d, y, g, paired_id, fml_text, pf, setup_code, group_stats) {
  d[[paired_id]] <- factor(d[[paired_id]])
  if (nlevels(d[[paired_id]]) < 2) {
    validation_error(sprintf("'%s' has only one value in the rows used, so there are no separate units to pair. Choose 'None' for the paired ID, or pick the column that identifies the repeatedly measured units.", paired_id))
  }
  # Mixed models stop unless at least one unit was measured more than once.
  if (nlevels(d[[paired_id]]) >= nrow(d)) {
    validation_error(sprintf("Every '%s' value appears only once, so there are no repeated measurements to pair. Choose 'None' for the paired ID, or pick the column that identifies the repeatedly measured units.", paired_id))
  }
  # A 0/1 or count response is not normal, so a Gaussian mixed model would be the
  # wrong model: use a generalized linear mixed model (GLMM) instead.
  y_type <- tag_response(d[[y]])
  if (y_type %in% c("Binary", "Count")) {
    return(paired_many_groups_glmm(d, y, g, paired_id, fml_text, pf, setup_code, group_stats, y_type))
  }
  if (!has_pkg("lme4")) {
    validation_error("Repeated measures with 3+ groups need the 'lme4' package. Install it with install.packages(\"lme4\").")
  }
  norm <- group_normality(d[[y]], d[[g]])
  fml_full <- stats::as.formula(paste(fml_text, "+ (1 |", r_name(paired_id), ")"))
  fml_null <- stats::as.formula(paste(r_name(y), "~ 1 + (1 |", r_name(paired_id), ")"))
  full <- capture_warnings(lme4::lmer(fml_full, data = d, REML = FALSE))
  null <- capture_warnings(lme4::lmer(fml_null, data = d, REML = FALSE))
  fit <- full$value
  lrt <- lr_test(null$value, fit)
  p_value <- lrt$p
  fe <- summary(fit)$coefficients
  summary_table <- rbind(
    data.frame(Term = rownames(fe), Estimate = round(fe[, "Estimate"], 3), Std_Error = round(fe[, "Std. Error"], 3),
               Statistic = round(fe[, "t value"], 3), P_Value = NA_real_, row.names = NULL, stringsAsFactors = FALSE),
    data.frame(Term = sprintf("Likelihood-ratio test for %s (Chisq, df = %d)", g, lrt$df),
               Estimate = NA, Std_Error = NA, Statistic = round(lrt$chisq, 3), P_Value = p_value,
               stringsAsFactors = FALSE)
  )
  # A singular fit is reported in its own row, so it is not repeated as a convergence warning.
  warns <- unique(c(full$warnings, null$warnings))
  warns <- warns[!grepl("singular", warns, ignore.case = TRUE)]
  warn_rows <- if (length(warns) > 0) {
    assumption_row("Model convergence", paste(warns, collapse = "; "), NA, "Warning")
  } else {
    assumption_row("Model convergence", "Mixed model converged", NA, "Pass")
  }
  why <- sprintf("Each %s was measured in several groups, so a linear mixed model with a random intercept for %s was used; it accounts for repeated measurements on the same unit.", paired_id, paired_id)
  rationale <- paste(why, describe_group_difference(group_stats, y, FALSE, p_value),
                     "The p-value comes from a likelihood-ratio test comparing the model with and without the group effect.")
  r_code <- code_block(
    sprintf("# ==== Repeated-measures comparison: %s by %s (units: %s) ====", y, g, paired_id),
    "",
    setup_code,
    sprintf("df_clean$%s <- factor(df_clean$%s)", r_name(paired_id), r_name(paired_id)),
    "",
    "# ---- Step 2: within-group normality (for information) ----",
    group_normality_code(y, g, max(table(d[[g]]))),
    "",
    "# ---- Step 3: mixed model with a random intercept per unit ----",
    "library(lme4)",
    sprintf("# (1 | %s) = each %s gets its own baseline, so repeated measurements are not treated as independent.", r_name(paired_id), paired_id),
    sprintf("fit <- lmer(%s + (1 | %s), data = df_clean, REML = FALSE)", fml_text, r_name(paired_id)),
    sprintf("fit_null <- lmer(%s ~ 1 + (1 | %s), data = df_clean, REML = FALSE)", r_name(y), r_name(paired_id)),
    "summary(fit)",
    "isSingular(fit)   # TRUE = the units barely differ: the random effect collapsed to 0",
    "anova(fit_null, fit)   # likelihood-ratio test: does the group matter?"
  )
  list(selected_method = "Linear mixed model (lme4::lmer)", method_key = "lmm",
       assumptions_df = rbind(sample_size_row(pf$n, pf$n_dropped), norm$rows, re_groups_row(d, paired_id),
                              re_variance_row(fit, paired_id), warn_rows),
       rationale = rationale, model_fit = fit, summary_table = summary_table,
       posthoc_table = NULL, group_stats = group_stats, r_code = r_code, p_value = p_value,
       diag_spec = diag_spec_residuals())
}

#' Repeated measures with a 0/1 or count response: a GLMM (glmmTMB) with a random
#' intercept per unit. Counts start as Poisson and switch to negative binomial
#' when overdispersed; the group effect is tested with a likelihood-ratio test.
paired_many_groups_glmm <- function(d, y, g, paired_id, fml_text, pf, setup_code, group_stats, y_type) {
  if (!has_pkg("glmmTMB")) {
    validation_error(sprintf("A repeated-measures comparison of a %s response needs the 'glmmTMB' package. Install it with install.packages(\"glmmTMB\").",
                             if (y_type == "Binary") "0/1" else "count"))
  }
  recode <- NULL
  if (y_type == "Binary") {
    yv <- d[[y]]
    if (!(is.numeric(yv) && all(yv %in% c(0, 1)))) {
      vals <- binary_values(yv)
      d[[y]] <- as.integer(as.character(yv) == vals[2])
      recode <- sprintf("df_clean$%s <- as.integer(df_clean$%s == %s)   # 1 = %s, 0 = %s",
                        r_name(y), r_name(y), r_str(vals[2]), vals[2], vals[1])
    }
  }
  re_term <- sprintf("(1 | %s)", r_name(paired_id))
  fml_full_text <- paste(fml_text, "+", re_term)
  fml_null_text <- paste(r_name(y), "~ 1 +", re_term)
  fit_glmm <- function(fml, fam) {
    tryCatch(capture_warnings(glmmTMB::glmmTMB(stats::as.formula(fml), family = fam, data = d)),
             error = function(e) validation_error(paste("The mixed model could not be fitted:", conditionMessage(e)),
                                                  r_message = conditionMessage(e)))
  }
  rows <- NULL
  if (y_type == "Binary") {
    fam_code <- "binomial(link = \"logit\")"
    full <- fit_glmm(fml_full_text, stats::binomial(link = "logit"))
    null <- fit_glmm(fml_null_text, stats::binomial(link = "logit"))
    key <- "glmm_binomial"; label <- "Binomial GLMM (glmmTMB, logit link)"
    scale <- "logit"; exp_label <- "Odds_Ratio"
    rows <- assumption_row("Response type", sprintf("%s is 0/1: binomial family", y), NA, "Pass")
    why <- sprintf("The response is 0/1 and each %s was measured in several groups, so a binomial generalized linear mixed model (GLMM) with a random intercept for %s was used. A linear mixed model would treat 0/1 values as normal, which they are not.",
                   paired_id, paired_id)
    fam_note <- "# Binomial GLMM: models the probability that the response is 1."
  } else {
    full <- fit_glmm(fml_full_text, stats::poisson(link = "log"))
    phi <- pearson_dispersion(full$value)
    over <- phi > 1.5
    rows <- rbind(
      assumption_row("Response type", sprintf("%s holds counts: Poisson family to start", y), NA, "Pass"),
      assumption_row("Overdispersion of Poisson GLMM (Pearson chi2 / df)", sprintf("phi = %.2f (switch to negative binomial above 1.5)", phi), NA,
                     if (over) "Fail" else "Pass")
    )
    if (over) {
      nb_full <- tryCatch(fit_glmm(fml_full_text, glmmTMB::nbinom2), eco_validation_error = function(e) NULL)
      if (is.null(nb_full)) {
        over <- FALSE
        rows <- rbind(rows, assumption_row("Negative binomial GLMM fit", "Could not be fitted to these counts; Poisson GLMM kept (p-values too optimistic)", NA, "Warning"))
      } else {
        full <- nb_full
      }
    }
    if (over) {
      null <- fit_glmm(fml_null_text, glmmTMB::nbinom2)
      key <- "glmm_nb"; label <- "Negative binomial GLMM (glmmTMB)"
      fam_code <- "glmmTMB::nbinom2"
      fam_note <- "# Negative binomial GLMM: the counts were more variable than a Poisson model allows (clumped organisms)."
    } else {
      null <- fit_glmm(fml_null_text, stats::poisson(link = "log"))
      key <- "glmm_poisson"; label <- "Poisson GLMM (glmmTMB)"
      fam_code <- "poisson(link = \"log\")"
      fam_note <- "# Poisson GLMM: the variance of the counts equals their mean."
    }
    scale <- "log"; exp_label <- "Rate_Ratio"
    why <- sprintf("The response is a count and each %s was measured in several groups, so a %s with a random intercept for %s was used%s. A linear mixed model would treat counts as normal, which they are not.",
                   paired_id, if (key == "glmm_nb") "negative binomial generalized linear mixed model (GLMM)" else "Poisson generalized linear mixed model (GLMM)",
                   paired_id, if (key == "glmm_nb") sprintf(" (the Poisson GLMM was overdispersed, phi = %.2f)", phi) else "")
  }
  fit <- full$value
  lrt <- lr_test(null$value, fit)
  p_value <- lrt$p
  tab <- glmmtmb_coef_table(fit, exp_label = exp_label)
  summary_table <- rbind(
    tab,
    stats::setNames(data.frame(sprintf("Likelihood-ratio test for %s (Chisq, df = %d)", g, lrt$df), NA, NA, round(lrt$chisq, 3), p_value, NA,
                               stringsAsFactors = FALSE), names(tab))
  )
  warns <- glmmtmb_warnings(null$value, glmmtmb_warnings(fit, c(full$warnings, null$warnings)))
  rows <- rbind(
    sample_size_row(pf$n, pf$n_dropped),
    rows,
    re_groups_row(d, paired_id),
    re_variance_row(fit, paired_id, if (scale == "logit") " (log-odds scale)" else " (log scale)"),
    dharma_rows(fit),
    assumption_row("Model convergence", if (length(warns) == 0) "Mixed model converged" else paste(warns, collapse = "; "),
                   NA, if (length(warns) == 0) "Pass" else "Warning")
  )
  finding <- describe_group_difference(group_stats, y, FALSE, p_value)
  rationale <- paste(why, finding,
                     "The p-value comes from a likelihood-ratio test comparing the model with and without the group effect.")
  r_code <- code_block(
    sprintf("# ==== Repeated-measures comparison: %s by %s (units: %s) ====", y, g, paired_id),
    "",
    setup_code,
    recode,
    sprintf("df_clean$%s <- factor(df_clean$%s)", r_name(paired_id), r_name(paired_id)),
    "",
    "# ---- Step 2: generalized linear mixed model (GLMM) with a random intercept per unit ----",
    sprintf("# (1 | %s) = each %s gets its own baseline, so repeated measurements are not treated as independent.", r_name(paired_id), paired_id),
    fam_note,
    if (y_type == "Count") c(
      sprintf("fit_poisson <- glmmTMB::glmmTMB(%s, family = poisson(link = \"log\"), data = df_clean)", fml_full_text),
      "sum(residuals(fit_poisson, type = \"pearson\")^2) / df.residual(fit_poisson)   # above 1.5 = overdispersed: use negative binomial"
    ),
    sprintf("fit <- glmmTMB::glmmTMB(%s, family = %s, data = df_clean)", fml_full_text, fam_code),
    sprintf("fit_null <- glmmTMB::glmmTMB(%s, family = %s, data = df_clean)", fml_null_text, fam_code),
    "summary(fit)   # fixed effects (the groups) and the random-effect variance",
    "glmmTMB::VarCorr(fit)   # SD between units: about 0 = singular fit (the units barely differ)",
    "fit$sdr$pdHess   # FALSE = convergence problem: standard errors unreliable",
    sprintf("exp(glmmTMB::fixef(fit)$cond)   # %s", if (scale == "logit") "odds ratios" else "rate ratios"),
    "anova(fit_null, fit)   # likelihood-ratio test: does the group matter?",
    "",
    "# ---- Step 3: check the model ----",
    dharma_code("fit")
  )
  list(selected_method = label, method_key = key,
       assumptions_df = rows,
       rationale = rationale, model_fit = fit, summary_table = summary_table,
       posthoc_table = NULL, group_stats = group_stats, r_code = r_code, p_value = p_value,
       diag_spec = diag_spec_glm())
}

# ---- Branch 3: regression ----------------------------------------------------

coef_table <- function(coefs, est_col = 1, se_col = 2, stat_col = 3, p_col = 4, exp_label = NULL) {
  out <- data.frame(
    Term = rownames(coefs),
    Estimate = round(coefs[, est_col], 4),
    Std_Error = round(coefs[, se_col], 4),
    Statistic = round(coefs[, stat_col], 3),
    P_Value = if (is.na(p_col)) NA_real_ else coefs[, p_col],
    row.names = NULL, stringsAsFactors = FALSE
  )
  if (!is.null(exp_label)) out[[exp_label]] <- round(exp(coefs[, est_col]), 4)
  out
}

#' Sentence interpreting the first predictor term.
interpret_term <- function(tab, y, scale) {
  rows <- tab[tab$Term != "(Intercept)" & !grepl("^Zero-inflation", tab$Term), ]
  if (nrow(rows) == 0) return("")
  r <- rows[1, ]
  sig <- if (!is.na(r$P_Value) && r$P_Value < 0.05) "a clear effect" else "no clear effect"
  pp <- if (is.na(r$P_Value)) "" else paste0(", ", p_phrase(r$P_Value))
  switch(scale,
    identity = sprintf("For '%s', each 1-unit increase changes the expected %s by %s (%s%s).",
                       r$Term, y, fmt_num(r$Estimate, 3), sig, pp),
    log = sprintf("For '%s', each 1-unit increase multiplies the expected %s by %s, i.e. a %s%% change (%s%s).",
                  r$Term, y, fmt_num(exp(r$Estimate), 3), fmt_num(100 * (exp(r$Estimate) - 1), 1), sig, pp),
    logit = sprintf("For '%s', each 1-unit increase multiplies the odds that %s = 1 by %s (odds ratio; %s%s).",
                    r$Term, y, fmt_num(exp(r$Estimate), 3), sig, pp)
  )
}

#' Regression with automatic family choice from the response type.
run_regression <- function(df, y, x_vars, random_id = NULL) {
  if (length(y) != 1) validation_error("Pick one response variable.")
  if (!is.null(random_id) && (identical(random_id, "") || identical(random_id, "None"))) random_id <- NULL
  x_vars <- setdiff(unique(x_vars), c(y, random_id))
  if (length(x_vars) == 0) validation_error("Pick at least one predictor that is different from the response.")
  if (identical(random_id, y)) validation_error("The random-effect column must be different from the response.")
  pf <- preflight(df, c(y, x_vars, random_id))
  d <- pf$df_clean
  n <- pf$n
  for (xv in x_vars) if (is.character(d[[xv]]) || is.logical(d[[xv]])) d[[xv]] <- factor(d[[xv]])
  # A constant response has nothing to model; a constant predictor (or a single
  # category) cannot be estimated and makes lm()/rlm() stop.
  require_variation(d, y, "the response")
  for (xv in x_vars) require_variation(d, xv, "a predictor")
  if (n <= length(x_vars) + 1) validation_error(sprintf("Only %d complete rows for %d predictors; collect more data or use fewer predictors.", n, length(x_vars)))
  # A text predictor adds one coefficient per category: with as many coefficients as rows
  # the model fits perfectly, its residuals are all 0 and the checks below break.
  n_coef <- n_model_coefficients(d, x_vars)
  if (n <= n_coef) validation_error(sprintf(too_many_coefficients_msg, n, n_coef))

  y_type <- tag_response(d[[y]])
  fml_text <- paste(r_name(y), "~", paste(r_name(x_vars), collapse = " + "))
  fml <- stats::as.formula(fml_text)
  factor_code <- unlist(lapply(x_vars, function(xv) {
    if (is.factor(d[[xv]])) sprintf("df_clean$%s <- factor(df_clean$%s)   # categorical predictor", r_name(xv), r_name(xv))
  }))
  if (!is.null(random_id)) {
    d <- prepare_random_effect(d, random_id, c(y, x_vars))
    factor_code <- c(factor_code, random_effect_factor_code(random_id))
  }
  setup <- code_block("# ---- Step 1: complete cases ----", preflight_code(c(y, x_vars, random_id), n, pf$n_dropped), factor_code)

  res <- if (!is.null(random_id) && y_type %in% c("Continuous", "Count", "Binary")) regression_mixed(d, y, y_type, x_vars, random_id, fml_text) else switch(y_type,
    Continuous = regression_continuous(d, y, x_vars, fml, fml_text),
    Count = regression_count(d, y, fml, fml_text),
    Binary = regression_binary(d, y, fml, fml_text),
    validation_error(sprintf("'%s' is text with more than two categories; pick a numeric or 0/1 response.", y))
  )

  x_is_numeric <- length(x_vars) == 1 && is.numeric(d[[x_vars]])
  subtitle <- sprintf("%s, n = %d", res$selected_method, n)
  plot_code <- plot_code_regression(y, x_vars, res$method_key, subtitle, x_is_numeric)
  plot_d <- if (!is.null(res$df_model)) res$df_model else d
  res$plot_obj <- build_plot_from_code(plot_code, plot_d, res$model_fit)
  diag_spec <- if (y_type == "Continuous") diag_spec_residuals() else diag_spec_glm()
  diag <- run_diagnostics(diag_spec, diag_env(plot_d, res$model_fit))
  res$diag_plots <- diag$plots
  res$diag_note <- diag$note

  res$r_code <- code_block(
    sprintf("# ==== Regression: %s%s ====", fml_text, if (is.null(random_id)) "" else sprintf(" + (1 | %s)", r_name(random_id))),
    sprintf("# Response type detected: %s", y_type),
    "",
    setup,
    "",
    res$r_code,
    "",
    "# ---- Plot ----",
    "library(ggplot2)",
    plot_code,
    "",
    diag$code
  )
  res$title <- if (is.null(random_id)) sprintf("Regression: %s", fml_text) else sprintf("Mixed-model regression: %s + (1 | %s)", fml_text, r_name(random_id))
  res$assumptions_df <- rbind(
    sample_size_row(n, pf$n_dropped),
    assumption_row("Response type", sprintf("%s is %s", y, y_type), NA, "Pass"),
    res$assumptions_df
  )
  res$n_used <- n
  res$n_dropped <- pf$n_dropped
  res$posthoc_table <- NULL
  if (is.null(res$effect_size)) res["effect_size"] <- list(NULL)   # mixed and zero-inflated models: none
  res[c("title", "selected_method", "assumptions_df", "rationale", "model_fit", "summary_table",
        "plot_obj", "r_code", "method_key", "n_used", "n_dropped", "posthoc_table",
        "effect_size", "diag_plots", "diag_note")]
}

# Mixed-model regression: the same response types as below, plus a random
# intercept for repeatedly sampled units (glmmTMB for every family, so the
# code reads the same for continuous, count and 0/1 responses).
regression_mixed <- function(d, y, y_type, x_vars, random_id, fml_text) {
  if (!has_pkg("glmmTMB")) {
    validation_error("A regression with a random effect needs the 'glmmTMB' package. Install it with install.packages(\"glmmTMB\"), or choose 'None' for the random effect.")
  }
  k <- nlevels(d[[random_id]])
  re_term <- sprintf("(1 | %s)", r_name(random_id))
  mixed_fml <- paste(fml_text, "+", re_term)
  code <- character(0)
  if (y_type == "Binary") {
    yv <- d[[y]]
    if (!(is.numeric(yv) && all(yv %in% c(0, 1)))) {
      vals <- binary_values(yv)
      d[[y]] <- as.integer(as.character(yv) == vals[2])
      code <- c(code, sprintf("df_clean$%s <- as.integer(df_clean$%s == %s)   # 1 = %s, 0 = %s",
                              r_name(y), r_name(y), r_str(vals[2]), vals[2], vals[1]), "")
    }
  }
  fit_one <- function(fam, zi = FALSE) {
    tryCatch(capture_warnings(if (zi) glmmTMB::glmmTMB(stats::as.formula(mixed_fml), ziformula = ~1, family = fam, data = d)
                              else glmmTMB::glmmTMB(stats::as.formula(mixed_fml), family = fam, data = d)),
             error = function(e) NULL)
  }
  code <- c(code, "# ---- Step 2: mixed model with a random intercept ----",
            sprintf("# %s = each '%s' gets its own baseline, so repeated samples of the same unit are not treated as independent.", re_term, random_id))
  rows <- NULL
  scale_note <- ""
  if (y_type == "Continuous") {
    cw <- fit_one(stats::gaussian())
    if (is.null(cw)) validation_error("The linear mixed model could not be fitted to these columns. Try fewer predictors, or check the random-effect column.")
    fit <- cw$value
    warns <- cw$warnings
    key <- "lmm_reg"; label <- "Linear mixed model (glmmTMB, Gaussian)"; scale <- "identity"; exp_label <- NULL
    rn <- normality_test(stats::residuals(fit))
    rows <- assumption_row("Normality of residuals", rn$metric, rn$p_value, if (rn$pass) "Pass" else "Fail")
    code <- c(code, sprintf("fit <- glmmTMB::glmmTMB(%s, family = gaussian(), data = df_clean)", mixed_fml),
              "summary(fit)   # fixed effects (predictors) and the random-effect variance",
              "glmmTMB::VarCorr(fit)   # SD between groups: about 0 = singular fit",
              "", "# ---- Step 3: check the model ----", normality_code("residuals(fit)", nrow(d)))
    why <- "The response is continuous, so a linear mixed model was used."
    if (!rn$pass) why <- paste(why, "The residuals did not look normal, so treat the p-values with some caution; a log-transformed response, or a Gamma model on the Regression tab without the random effect, may fit better.")
  } else if (y_type == "Count") {
    pois <- fit_one(stats::poisson(link = "log"))
    if (is.null(pois)) validation_error("The Poisson mixed model could not be fitted to these counts. Try fewer predictors, or check the random-effect column.")
    phi <- pearson_dispersion(pois$value)
    over <- phi > 1.5
    rows <- assumption_row("Overdispersion of Poisson GLMM (Pearson chi2 / df)", sprintf("phi = %.2f (switch to negative binomial above 1.5)", phi), NA,
                           if (over) "Fail" else "Pass")
    code <- c(code, "# Start with a Poisson GLMM and check overdispersion.",
              sprintf("fit_poisson <- glmmTMB::glmmTMB(%s, family = poisson(link = \"log\"), data = df_clean)", mixed_fml),
              "sum(residuals(fit_poisson, type = \"pearson\")^2) / df.residual(fit_poisson)   # above 1.5 = overdispersed")
    cw <- pois; key <- "glmm_poisson"; label <- "Poisson GLMM (glmmTMB)"; fit_name <- "fit_poisson"
    if (over) {
      nb <- fit_one(glmmTMB::nbinom2)
      if (is.null(nb)) {
        rows <- rbind(rows, assumption_row("Negative binomial GLMM fit", "Could not be fitted to these counts; Poisson GLMM kept (p-values too optimistic)", NA, "Warning"))
      } else {
        cw <- nb; key <- "glmm_nb"; label <- "Negative binomial GLMM (glmmTMB)"; fit_name <- "fit_nb"
        code <- c(code, "", "# Overdispersed, so switch to a negative binomial GLMM.",
                  sprintf("fit_nb <- glmmTMB::glmmTMB(%s, family = glmmTMB::nbinom2, data = df_clean)", mixed_fml))
      }
    }
    fit <- cw$value
    warns <- cw$warnings
    # More zeros than the chosen model predicts? Then add a zero-inflation part.
    obs0 <- sum(d[[y]] == 0)
    mu <- stats::fitted(fit)
    pred0 <- if (key == "glmm_nb") sum(stats::dnbinom(0, size = stats::sigma(fit), mu = mu)) else sum(stats::dpois(0, mu))
    ratio <- if (obs0 == 0) 0 else obs0 / max(pred0, 1e-8)
    zi <- ratio > 1.2
    code <- c(code, "", "# ---- Step 3: more zeros than the model expects? ----",
              sprintf("observed_zeros <- sum(df_clean$%s == 0)", r_name(y)),
              if (key == "glmm_nb") sprintf("predicted_zeros <- sum(dnbinom(0, size = sigma(%s), mu = fitted(%s)))", fit_name, fit_name)
              else sprintf("predicted_zeros <- sum(dpois(0, lambda = fitted(%s)))", fit_name),
              "observed_zeros / predicted_zeros   # above 1.2 = zero-inflated")
    zmetric <- sprintf("observed %d vs predicted %.1f zeros (ratio %.2f, limit 1.2)", obs0, pred0, ratio)
    zrow <- assumption_row("Zero-inflation", zmetric, NA, if (zi) "Fail" else "Pass")
    if (zi) {
      zfam <- if (key == "glmm_nb") glmmTMB::nbinom2 else stats::poisson(link = "log")
      zcw <- fit_glmmtmb_robust(stats::as.formula(mixed_fml), zfam, d, ziformula = ~1)
      zfam_code <- if (key == "glmm_nb") "glmmTMB::nbinom2" else "poisson(link = \"log\")"
      # A few extra zeros happen by chance, so the zero-inflated model must also
      # fit clearly better: its AIC must be more than 2 units below the simpler model's.
      aic_simple <- stats::AIC(fit)
      aic_zi <- if (is.null(zcw)) NA_real_ else stats::AIC(zcw$value)
      if (!is.null(zcw) && isTRUE(zcw$value$sdr$pdHess)) {
        code <- c(code,
                  if (isTRUE(zcw$bfgs)) {
                    c(sprintf("fit_zi <- glmmTMB::glmmTMB(%s, ziformula = ~1, family = %s, data = df_clean,", mixed_fml, zfam_code),
                      sprintf("  %s)   # second optimiser: the default one could not finish cleanly", ZI_BFGS_CONTROL_CODE))
                  } else {
                    sprintf("fit_zi <- glmmTMB::glmmTMB(%s, ziformula = ~1, family = %s, data = df_clean)", mixed_fml, zfam_code)
                  },
                  sprintf("AIC(%s, fit_zi)   # use the zero-inflated model only if its AIC is more than 2 lower", fit_name))
      }
      if (is.null(zcw) || !isTRUE(zcw$value$sdr$pdHess)) {
        rows <- rbind(rows, zrow, assumption_row("Zero-inflated model fit", sprintf("A zero-inflated mixed model could not be fitted reliably, even with a second optimiser; %s kept", label), NA, "Warning"))
      } else if (!is.finite(aic_zi) || aic_zi >= aic_simple - 2) {
        zrow <- assumption_row("Zero-inflation",
                               sprintf("%s; but a zero-inflated model did not fit better (AIC %.1f vs %.1f, needs to be more than 2 lower), so the extra zeros are likely chance",
                                       zmetric, aic_zi, aic_simple), NA, "Warning")
        rows <- rbind(rows, zrow)
      } else {
        zrow <- assumption_row("Zero-inflation", sprintf("%s; zero-inflated model AIC %.1f vs %.1f", zmetric, aic_zi, aic_simple), NA, "Fail")
        rows <- rbind(rows, zrow)
        cw <- zcw; fit <- zcw$value; warns <- zcw$warnings
        key <- if (key == "glmm_nb") "glmm_zinb" else "glmm_zip"
        label <- if (key == "glmm_zinb") "Zero-inflated negative binomial GLMM (glmmTMB)" else "Zero-inflated Poisson GLMM (glmmTMB)"
        code <- c(code, "", "# Zero-inflated, and the zero-inflated model fitted clearly better (AIC more than 2 lower):",
                  "# it adds a part that creates 'structural' zeros (for example unsuitable habitat).")
        fit_name <- "fit_zi"
      }
    } else {
      rows <- rbind(rows, zrow)
    }
    code <- c(code, "", sprintf("# ---- Step 4: chosen model: %s ----", label), sprintf("fit <- %s", fit_name),
              "summary(fit)   # fixed effects (predictors) and the random-effect variance",
              "glmmTMB::VarCorr(fit)   # SD between groups: about 0 = singular fit",
              "exp(glmmTMB::fixef(fit)$cond)   # rate ratios: multiplicative effect on the expected count")
    scale <- "log"; exp_label <- "Rate_Ratio"; scale_note <- " (log scale)"
    why <- sprintf("The response is a count, so a %s was used%s.", sub("^(Negative|Zero)", "\\L\\1", sub(" \\(glmmTMB\\)$", "", label), perl = TRUE),
                   if (key %in% c("glmm_nb", "glmm_zinb")) sprintf(" (the Poisson GLMM was overdispersed, phi = %.2f)", phi) else "")
  } else {
    cw <- fit_one(stats::binomial(link = "logit"))
    if (is.null(cw)) validation_error("The binomial mixed model could not be fitted to these 0/1 data. Try fewer predictors, or check the random-effect column.")
    fit <- cw$value
    warns <- cw$warnings
    key <- "glmm_binomial"; label <- "Binomial GLMM (glmmTMB, logit link)"; scale <- "logit"; exp_label <- "Odds_Ratio"
    scale_note <- " (log-odds scale)"
    ses <- summary(fit)$coefficients$cond[, "Std. Error"]
    max_se <- max(abs(ses), na.rm = TRUE)
    rows <- rbind(
      assumption_row("Separation (largest standard error)", sprintf("max |SE| = %.2f (warn above 10)", max_se), NA, if (max_se > 10) "Warning" else "Pass"),
      assumption_row("Events available", sprintf("%d ones and %d zeros", sum(d[[y]] == 1), sum(d[[y]] == 0)), NA,
                     if (min(sum(d[[y]] == 1), sum(d[[y]] == 0)) >= 10) "Pass" else "Warning")
    )
    code <- c(code, "# Binomial GLMM: models the probability that the response is 1.",
              sprintf("fit <- glmmTMB::glmmTMB(%s, family = binomial(link = \"logit\"), data = df_clean)", mixed_fml),
              "summary(fit)   # fixed effects (predictors) and the random-effect variance",
              "glmmTMB::VarCorr(fit)   # SD between groups: about 0 = singular fit",
              "exp(glmmTMB::fixef(fit)$cond)   # odds ratios")
    why <- "The response has only two values (0/1), so a binomial GLMM (logistic regression with a random effect) was used."
    if (max_se > 10) why <- paste(why, "Warning: some standard errors are very large, which suggests a predictor almost perfectly separates 0s from 1s; treat those estimates with caution.")
  }
  warns <- glmmtmb_warnings(fit, warns)
  if (y_type != "Continuous") code <- c(code, "", "# ---- Check the model ----", dharma_code("fit"))
  rows <- rbind(
    rows,
    re_groups_row(d, random_id),
    re_variance_row(fit, random_id, scale_note),
    if (y_type != "Continuous") dharma_rows(fit),
    assumption_row("Model convergence", if (length(warns) == 0) "Model fitted without warnings" else paste(warns, collapse = "; "),
                   NA, if (length(warns) == 0) "Pass" else "Warning")
  )
  tab <- glmmtmb_coef_table(fit, exp_label = exp_label)
  why <- paste(why, re_rationale(random_id, k))
  list(selected_method = label, method_key = key, assumptions_df = rows,
       rationale = paste(why, interpret_term(tab, y, scale)),
       model_fit = fit, summary_table = tab, r_code = code_block(code), df_model = d)
}

# Path A: continuous response
regression_continuous <- function(d, y, x_vars, fml, fml_text) {
  fit_lm <- stats::lm(fml, data = d)
  rn <- normality_test(stats::residuals(fit_lm))
  rows <- assumption_row("Normality of residuals", rn$metric, rn$p_value, if (rn$pass) "Pass" else "Fail")
  code <- c("# ---- Step 2: fit an ordinary linear model and check its residuals ----",
            sprintf("fit_lm <- lm(%s, data = df_clean)", fml_text),
            normality_code("residuals(fit_lm)", nrow(d)))

  if (has_pkg("lmtest")) {
    bp <- lmtest::bptest(fit_lm)
    homo_ok <- bp$p.value >= 0.05
    rows <- rbind(rows, assumption_row("Equal residual variance (Breusch-Pagan)", sprintf("BP = %.2f", bp$statistic),
                                       bp$p.value, if (homo_ok) "Pass" else "Fail"))
    code <- c(code, "lmtest::bptest(fit_lm)   # p >= 0.05 means the spread of residuals is constant")
  } else {
    homo_ok <- TRUE
    rows <- rbind(rows, assumption_row("Equal residual variance", "Package 'lmtest' not installed: not checked", NA, "Warning"))
  }

  if (length(x_vars) >= 2) {
    if (has_pkg("car")) {
      rows <- rbind(rows, vif_row(fit_lm))
      code <- c(code, vif_code("fit_lm", "values above 5 mean predictors overlap strongly"))
    } else {
      rows <- rbind(rows, assumption_row("Collinearity (VIF)", "Package 'car' not installed: not checked", NA, "Warning"))
    }
  }

  # Extreme residual outliers (3 x IQR rule, as in the correlation branch).
  # For a positive response they are measured on the log scale: right skew
  # that a log-link Gamma model absorbs is not an outlier, but points that
  # stay extreme after logging are, and those need robust regression.
  all_pos <- all(d[[y]] > 0)
  code <- c(code, OUTLIER_FUNCTION_CODE)
  if (all_pos) {
    log_fml_text <- sub("^[^~]+~", paste0("log(", r_name(y), ") ~"), fml_text)
    fit_log <- stats::lm(stats::as.formula(log_fml_text), data = d)
    n_out <- count_extreme_outliers(stats::residuals(fit_log))
    out_metric <- sprintf("%d residual(s) beyond 3 x IQR on the log scale", n_out)
    code <- c(code, "# Outliers that remain after a log transform cannot be handled by a Gamma (log-link) model.",
              sprintf("fit_log <- lm(%s, data = df_clean)", log_fml_text),
              "count_extreme_outliers(residuals(fit_log))")
  } else {
    n_out <- count_extreme_outliers(stats::residuals(fit_lm))
    out_metric <- sprintf("%d residual(s) beyond 3 x IQR", n_out)
    code <- c(code, "count_extreme_outliers(residuals(fit_lm))")
  }
  rows <- rbind(rows, assumption_row("Extreme outliers (residuals)", out_metric, NA,
                                     if (n_out == 0) "Pass" else if (rn$pass) "Warning" else "Fail"))
  if (!rn$pass) {
    rows <- rbind(rows, assumption_row("Response strictly positive", sprintf("min %s = %s", y, fmt_num(min(d[[y]]), 3)), NA,
                                       if (all_pos) "Pass" else "Fail"))
    code <- c(code, sprintf("min(df_clean$%s)   # all values above 0 allow a Gamma model", r_name(y)))
  }

  # A Gamma log-link fit can fail to converge on extremely skewed data; if so, fall back to rlm below.
  gamma_cw <- if (!rn$pass && all_pos && n_out == 0) {
    tryCatch(capture_warnings(stats::glm(fml, family = stats::Gamma(link = "log"), data = d)),
             error = function(e) NULL)
  }
  df_model <- NULL
  if (rn$pass && homo_ok) {
    key <- "ols"; label <- "Linear regression (OLS)"
    fit <- fit_lm
    tab <- coef_table(summary(fit)$coefficients)
    code <- c(code, "", "# ---- Step 3: chosen model: ordinary least squares ----", "fit <- fit_lm", "summary(fit)")
    why <- "The residuals looked normally distributed with constant spread, so an ordinary linear regression (OLS) was used."
    scale <- "identity"
  } else if (rn$pass) {
    key <- "ols_hc3"; label <- "OLS with HC3 robust standard errors"
    fit <- fit_lm
    ct <- lmtest::coeftest(fit, vcov = sandwich::vcovHC(fit, type = "HC3"))
    tab <- coef_table(unclass(ct))
    code <- c(code, "", "# ---- Step 3: chosen model: OLS with robust (HC3) standard errors ----", "fit <- fit_lm",
              "lmtest::coeftest(fit, vcov = sandwich::vcovHC(fit, type = \"HC3\"))")
    why <- "The residuals looked normal but their spread changed along the fitted values, so OLS was kept with HC3 robust standard errors, which give trustworthy p-values despite the uneven spread."
    scale <- "identity"
  } else if (!is.null(gamma_cw)) {
    key <- "gamma"; label <- "Gamma GLM (log link)"
    fit <- gamma_cw$value
    tab <- coef_table(summary(fit)$coefficients, exp_label = "Multiplier")
    code <- c(code, "", "# ---- Step 3: chosen model: Gamma GLM with a log link ----",
              sprintf("fit <- glm(%s, family = Gamma(link = \"log\"), data = df_clean)", fml_text),
              "summary(fit)", "exp(coef(fit))   # multiplicative effect of each predictor")
    why <- "The residuals were not normally distributed and the response is always positive, so a Gamma GLM with a log link was used; it suits right-skewed positive measurements such as biomass or concentrations."
    scale <- "log"
  } else {
    key <- "rlm"; label <- "Robust regression (MASS::rlm)"
    if (all_pos && n_out == 0) {
      rows <- rbind(rows, assumption_row("Gamma GLM convergence", "The Gamma model could not be fitted to these data", NA, "Warning"))
    }
    fit <- tryCatch(MASS::rlm(fml, data = d), error = function(e) {
      validation_error(sprintf("Robust regression (MASS::rlm) could not be fitted (%s). This usually means a predictor is an exact copy (or sum) of others: drop one of them.",
                               conditionMessage(e)), r_message = conditionMessage(e))
    })
    coefs <- summary(fit)$coefficients
    pv <- 2 * stats::pt(abs(coefs[, "t value"]), df = nrow(d) - nrow(coefs), lower.tail = FALSE)
    tab <- coef_table(cbind(coefs, pv))
    code <- c(code, "", "# ---- Step 3: chosen model: robust regression (down-weights outliers) ----",
              sprintf("fit <- MASS::rlm(%s, data = df_clean)", fml_text),
              "coefs <- summary(fit)$coefficients",
              "p_values <- 2 * pt(abs(coefs[, \"t value\"]), df = nrow(df_clean) - nrow(coefs), lower.tail = FALSE)",
              "cbind(coefs, p_value = p_values)")
    why <- sprintf("The residuals were not normally distributed and %s, so robust regression (MASS::rlm) was used; it down-weights unusual points instead of letting them dominate the fit.",
                   if (!all_pos) "the response includes zero or negative values" else if (n_out == 0) "a Gamma GLM could not be fitted to these data" else "the response has extreme outliers")
    scale <- "identity"
  }
  if (key == "gamma") {
    tab <- add_ratio_ci(tab, fit)
    code <- c(code, RATIO_CI_CODE)
  }
  es <- regression_effect(key, fit, d, y)
  code <- c(code, effect_size_code(es, 4))
  list(selected_method = label, method_key = key, assumptions_df = rows,
       rationale = paste(why, interpret_term(tab, y, scale)),
       model_fit = fit, summary_table = tab, r_code = code_block(code), df_model = df_model,
       effect_size = es)
}

# Path B: count response
regression_count <- function(d, y, fml, fml_text) {
  pois <- capture_warnings(stats::glm(fml, family = stats::poisson(link = "log"), data = d))
  fit <- pois$value
  phi <- stats::deviance(fit) / stats::df.residual(fit)
  over <- phi > 1.5
  rows <- assumption_row("Overdispersion (deviance / df)", sprintf("phi = %.2f (upgrade above 1.5)", phi), NA,
                         if (over) "Fail" else "Pass")
  code <- c("# ---- Step 2: start with a Poisson model and check overdispersion ----",
            sprintf("fit_poisson <- glm(%s, family = poisson(link = \"log\"), data = df_clean)", fml_text),
            "deviance(fit_poisson) / df.residual(fit_poisson)   # above 1.5 = counts more variable than Poisson allows")
  key <- "poisson"; label <- "Poisson GLM"
  fit_name <- "fit_poisson"
  warns <- pois$warnings
  # MASS::glm.nb() can stop on extreme data (e.g. almost all zeros); then keep Poisson.
  nb <- if (over) tryCatch(capture_warnings(MASS::glm.nb(fml, data = d)), error = function(e) NULL)
  if (over && is.null(nb)) {
    rows <- rbind(rows, assumption_row("Negative binomial fit", "MASS::glm.nb() could not be fitted to these counts; Poisson kept", NA, "Warning"))
    code <- c(code, "", "# Overdispersed, but a negative binomial model (glm.nb from the MASS package) stops with an error on these counts,",
              "# so the Poisson model is kept: its p-values are too optimistic.")
  } else if (over) {
    fit <- nb$value
    warns <- nb$warnings   # only the chosen model's warnings, not those of the Poisson it replaces
    key <- "negbin"; label <- "Negative binomial GLM (MASS::glm.nb)"
    fit_name <- "fit_nb"
    code <- c(code, "", "# Overdispersed, so switch to a negative binomial model.",
              sprintf("fit_nb <- MASS::glm.nb(%s, data = df_clean)", fml_text))
  }
  nb_ok <- key == "negbin"

  observed_zeros <- sum(d[[y]] == 0)
  mu <- stats::fitted(fit)
  predicted_zeros <- if (key == "negbin") sum(stats::dnbinom(0, size = fit$theta, mu = mu)) else sum(stats::dpois(0, mu))
  zi_ratio <- if (observed_zeros == 0) 0 else observed_zeros / max(predicted_zeros, 1e-8)
  zi <- zi_ratio > 1.2
  zero_code <- if (key == "negbin") {
    sprintf("predicted_zeros <- sum(dnbinom(0, size = %s$theta, mu = fitted(%s)))", fit_name, fit_name)
  } else {
    sprintf("predicted_zeros <- sum(dpois(0, lambda = fitted(%s)))", fit_name)
  }
  code <- c(code, "", "# ---- Step 3: more zeros than the model expects? ----",
            sprintf("observed_zeros <- sum(df_clean$%s == 0)", r_name(y)), zero_code,
            "observed_zeros / predicted_zeros   # above 1.2 = zero-inflated")
  zi_metric <- sprintf("observed %d vs predicted %.1f zeros (ratio %.2f, limit 1.2)", observed_zeros, predicted_zeros, zi_ratio)
  if (zi && !has_pkg("glmmTMB")) zi_metric <- paste(zi_metric, "- install 'glmmTMB' to fit a zero-inflated model")

  # fit_glmmtmb_robust() retries with a second optimiser and returns NULL when no fit can be trusted.
  zcw <- if (zi && has_pkg("glmmTMB")) fit_glmmtmb_robust(fml, glmmTMB::nbinom2, d, ziformula = ~1)
  # A few extra zeros happen by chance, so the zero-inflated model must also
  # fit clearly better: its AIC must be more than 2 units below the simpler model's.
  zi_rejected <- FALSE
  if (!is.null(zcw)) {
    aic_simple <- stats::AIC(fit)
    aic_zi <- stats::AIC(zcw$value)
    code <- c(code, "fit_zinb <- glmmTMB::glmmTMB(",
              if (isTRUE(zcw$bfgs)) {
                c(sprintf("  %s, ziformula = ~1, family = glmmTMB::nbinom2, data = df_clean,", fml_text),
                  sprintf("  %s)   # second optimiser: the default one could not finish cleanly", ZI_BFGS_CONTROL_CODE))
              } else {
                sprintf("  %s, ziformula = ~1, family = glmmTMB::nbinom2, data = df_clean)", fml_text)
              },
              sprintf("AIC(%s, fit_zinb)   # use the zero-inflated model only if its AIC is more than 2 lower", fit_name))
    if (!is.finite(aic_zi) || aic_zi >= aic_simple - 2) {
      zi_rejected <- TRUE
      zcw <- NULL
      zi_metric <- sprintf("%s; but a zero-inflated model did not fit better (AIC %.1f vs %.1f, needs to be more than 2 lower), so the extra zeros are likely chance",
                           zi_metric, aic_zi, aic_simple)
    } else {
      zi_metric <- sprintf("%s; zero-inflated model AIC %.1f vs %.1f", zi_metric, aic_zi, aic_simple)
    }
  }
  zi_status <- if (!zi) "Pass" else if (zi_rejected || !has_pkg("glmmTMB")) "Warning" else "Fail"
  rows <- rbind(rows, assumption_row("Zero-inflation", zi_metric, NA, zi_status))
  if (zi && has_pkg("glmmTMB") && is.null(zcw) && !zi_rejected) {
    rows <- rbind(rows, assumption_row("Zero-inflated model fit", sprintf("glmmTMB could not fit a zero-inflated model, even with a second optimiser; %s kept", label), NA, "Warning"))
    code <- c(code, "# Zero-inflated, but glmmTMB::glmmTMB() could not fit a zero-inflated model to these counts",
              "# (not even with a second optimiser), so the model above is kept.")
  }
  if (!is.null(zcw)) {
    fit <- zcw$value
    warns <- zcw$warnings   # only the chosen model's warnings, not those of the models it replaced
    key <- "zinb"; label <- "Zero-inflated negative binomial (glmmTMB)"
    cf <- summary(fit)$coefficients
    tab <- rbind(coef_table(cf$cond, exp_label = "Rate_Ratio"),
                 within(coef_table(cf$zi, exp_label = "Rate_Ratio"), Term <- paste("Zero-inflation:", Term)))
    code <- c(code, "", "# ---- Step 4: chosen model: zero-inflated negative binomial ----",
              "fit <- fit_zinb",
              "summary(fit)")
    why <- sprintf("The counts were %sand there were more zeros than %s model predicts (ratio %.2f), and a zero-inflated negative binomial model fitted clearly better (lower AIC), so it was used; it treats some zeros as 'structural' (for example unsuitable habitat).",
                   if (over) sprintf("overdispersed (phi = %.2f) ", phi) else "not strongly overdispersed ",
                   if (nb_ok) "a negative binomial" else "a Poisson", zi_ratio)
  } else {
    tab <- coef_table(summary(fit)$coefficients, exp_label = "Rate_Ratio")
    code <- c(code, "", sprintf("# ---- Step 4: chosen model: %s ----", label), sprintf("fit <- %s", fit_name), "summary(fit)",
              "exp(coef(fit))   # rate ratios: multiplicative effect on the expected count")
    why <- if (nb_ok) {
      sprintf("The response is a count and was overdispersed (phi = %.2f > 1.5), so a negative binomial GLM was used; it allows the clumped, highly variable counts typical of field surveys.", phi)
    } else if (over) {
      sprintf("The response is a count and was overdispersed (phi = %.2f > 1.5), but a negative binomial GLM could not be fitted to these counts, so the Poisson GLM was kept; its standard errors are likely too small, so treat the p-values with caution.", phi)
    } else {
      sprintf("The response is a count with no overdispersion (phi = %.2f) or excess zeros, so a Poisson GLM was used.", phi)
    }
    if (zi_rejected) {
      why <- sub("or excess zeros, ", "", why, fixed = TRUE)
      why <- paste(why, "There were slightly more zeros than expected, but a zero-inflated model did not fit clearly better (AIC not more than 2 lower), so the simpler model was kept.")
    }
  }
  rows <- rbind(rows, assumption_row("Model convergence",
                                     if (length(warns) == 0) "Model fitted without warnings" else paste(unique(warns), collapse = "; "),
                                     NA, if (length(warns) == 0) "Pass" else "Warning"))
  es <- NULL
  if (key %in% c("poisson", "negbin")) {
    tab <- add_ratio_ci(tab, fit)
    code <- c(code, RATIO_CI_CODE)
    es <- regression_effect(key, fit, d, y)
    code <- c(code, effect_size_code(es, 5))
  }
  list(selected_method = label, method_key = key, assumptions_df = rows,
       rationale = paste(why, interpret_term(tab, y, "log")),
       model_fit = fit, summary_table = tab, r_code = code_block(code), df_model = NULL,
       effect_size = es)
}

# Path C: binary response
regression_binary <- function(d, y, fml, fml_text) {
  code <- character(0)
  yv <- d[[y]]
  if (!(is.numeric(yv) && all(yv %in% c(0, 1)))) {
    vals <- binary_values(yv)
    event <- vals[2]
    d[[y]] <- as.integer(as.character(yv) == event)
    code <- c(code, sprintf("df_clean$%s <- as.integer(df_clean$%s == %s)   # 1 = %s, 0 = %s",
                            r_name(y), r_name(y), r_str(event), event, vals[1]), "")
  }
  cw <- capture_warnings(stats::glm(fml, family = stats::binomial(link = "logit"), data = d))
  fit <- cw$value
  coefs <- summary(fit)$coefficients
  max_se <- max(abs(coefs[, "Std. Error"]))
  sep <- max_se > 10
  rows <- rbind(
    assumption_row("Separation (largest standard error)", sprintf("max |SE| = %.2f (warn above 10)", max_se), NA,
                   if (sep) "Warning" else "Pass"),
    assumption_row("Events available", sprintf("%d ones and %d zeros", sum(d[[y]] == 1), sum(d[[y]] == 0)), NA,
                   if (min(sum(d[[y]] == 1), sum(d[[y]] == 0)) >= 10) "Pass" else "Warning"),
    assumption_row("Model convergence",
                   if (length(cw$warnings) == 0) "Model fitted without warnings" else paste(cw$warnings, collapse = "; "),
                   NA, if (length(cw$warnings) == 0) "Pass" else "Warning")
  )
  tab <- add_ratio_ci(coef_table(coefs, exp_label = "Odds_Ratio"), fit)
  es <- regression_effect("logistic", fit, d, y)
  code <- c(code, "# ---- Step 2: chosen model: logistic regression for a 0/1 response ----",
            sprintf("fit <- glm(%s, family = binomial(link = \"logit\"), data = df_clean)", fml_text),
            "summary(fit)",
            "max(abs(summary(fit)$coefficients[, \"Std. Error\"]))   # above 10 suggests separation",
            "exp(coef(fit))   # odds ratios",
            RATIO_CI_CODE,
            effect_size_code(es, 3))
  why <- "The response has only two values (0/1), so logistic regression was used; it models the probability of the outcome, for example the chance a species is present."
  if (sep) why <- paste(why, "Warning: some standard errors are very large, which suggests a predictor almost perfectly separates 0s from 1s; treat those estimates with caution.")
  list(selected_method = "Logistic regression (binomial GLM)", method_key = "logistic", assumptions_df = rows,
       rationale = paste(why, interpret_term(tab, y, "logit")),
       model_fit = fit, summary_table = tab, r_code = code_block(code), df_model = d,
       effect_size = es)
}

# ---- Dispatcher --------------------------------------------------------------

TEST_FAMILIES <- c("Correlation", "Group Comparisons", "Regression")

#' Run one test family with named variables. Used by the app.
run_stat_test <- function(family, df, y, x = NULL, g = NULL, x_vars = NULL, paired_id = NULL, random_id = NULL) {
  switch(family,
    "Correlation" = run_correlation(df, x = x, y = y),
    "Group Comparisons" = run_group_comparison(df, y = y, g = g, paired_id = paired_id),
    "Regression" = run_regression(df, y = y, x_vars = x_vars, random_id = random_id),
    validation_error(paste("Unknown test family:", family))
  )
}
