# plot_builder.R
# ggplot2 visualisations for each statistical test.
#
# Glass-box design: every plot is written first as plain R code (a string),
# and the plot object is produced by evaluating exactly that string. The code
# the student sees is therefore the code that drew the plot.
# Pure functions only: no reactivity, no `input$`.

ECO_GREEN <- "#2E7D5B"
ECO_BLUE <- "#1B4F72"
# Okabe-Ito colours: told apart with every common type of colour blindness.
# Used whenever colour separates two or more series, together with shapes or line types.
OI_BLUE <- "#0072B2"
OI_VERMILLION <- "#D55E00"
OI_GREEN <- "#009E73"
OKABE_ITO_CODE <- "c(\"#E69F00\", \"#56B4E9\", \"#009E73\", \"#0072B2\", \"#D55E00\", \"#CC79A7\", \"#F0E442\", \"#000000\")"

# One plot theme, written as plain ggplot2 code (no helper function, no extra
# package), so the code a student sees and exports draws exactly what the app shows.
ECO_THEME_CODE <- paste(c(
  "  theme_minimal(base_size = 13) +",
  "  theme(",
  "    plot.title = element_text(face = \"bold\", size = 15),",
  "    plot.subtitle = element_text(colour = \"grey35\", margin = margin(b = 8)),",
  "    panel.grid.minor = element_blank(),",
  "    panel.grid.major = element_line(colour = \"grey90\"),",
  "    axis.title = element_text(colour = \"grey25\"),",
  "    axis.text = element_text(colour = \"grey30\"),",
  "    legend.position = \"bottom\",",
  "    plot.margin = margin(10, 14, 10, 10)",
  "  )"
), collapse = "\n")

# ---- Small helpers shared by the R/ files ------------------------------------

#' Column name as it must appear in R code (backticks only if needed).
r_name <- function(x) {
  ifelse(make.names(x) == x, x, paste0("`", x, "`"))
}

#' Quote a string for inclusion in generated code.
r_str <- function(x) encodeString(x, quote = "\"")

#' Evaluate a plot code string against the cleaned data (and model, if any).
build_plot_from_code <- function(code, df_clean, fit = NULL) {
  env <- new.env(parent = asNamespace("ggplot2"))
  env$df_clean <- df_clean
  env$fit <- fit
  eval(parse(text = code), envir = env)
}

# ---- Diagnostic plots --------------------------------------------------------
# A diagnostic spec is list(note = <what to look for>, chunks = <code strings>).
# Each chunk is plain R code whose last expression is a ggplot; chunks run in
# order in one environment, so later chunks can reuse `diag_data`. The same
# chunks are appended to the student's script.

DIAG_THEME <- ECO_THEME_CODE

#' Residuals vs fitted and a normal Q-Q plot (lm, Gamma GLM, rlm, lmer).
diag_spec_residuals <- function(fit_name = "fit") {
  list(
    note = paste(
      "Residuals vs fitted: the points should form an even, flat band around 0. A curve means the relationship is not a straight line;",
      "a funnel (spread growing with the fitted value) means unequal variance.",
      "Normal Q-Q: the points should lie close to the line. Ends bending away from it mean skewed residuals or heavy tails (outliers)."
    ),
    chunks = c(
      paste(c(
        "# Residuals vs fitted: look for an even, flat band around 0 (no curve, no funnel).",
        sprintf("diag_data <- data.frame(fitted = fitted(%s), residual = residuals(%s))", fit_name, fit_name),
        "ggplot(diag_data, aes(x = fitted, y = residual)) +",
        "  geom_hline(yintercept = 0, linetype = \"dashed\", colour = \"grey40\") +",
        sprintf("  geom_point(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  geom_smooth(method = \"loess\", formula = y ~ x, se = FALSE, colour = \"%s\") +   # trend line: should stay flat", ECO_BLUE),
        "  labs(title = \"Residuals vs fitted\", subtitle = \"Look for an even, flat band around 0\", x = \"Fitted value\", y = \"Residual\") +",
        DIAG_THEME
      ), collapse = "\n"),
      paste(c(
        "# Normal Q-Q plot: residuals from a normal distribution fall on the line.",
        "ggplot(diag_data, aes(sample = residual)) +",
        sprintf("  stat_qq(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  stat_qq_line(colour = \"%s\") +", ECO_BLUE),
        "  labs(title = \"Normal Q-Q plot of residuals\", subtitle = \"Look for points close to the line\", x = \"Theoretical quantiles (normal)\", y = \"Residual quantiles\") +",
        DIAG_THEME
      ), collapse = "\n")
    )
  )
}

#' Simulated (DHARMa) residuals for count and 0/1 models, or Pearson residuals without DHARMa.
diag_spec_glm <- function(seed = 2026, fit_name = "fit") {
  if (!requireNamespace("DHARMa", quietly = TRUE)) {
    return(list(
      note = paste("Pearson residuals vs fitted: the spread should stay roughly even. For counts and 0/1 data, ordinary residual plots",
                   if (identical(R.version$os, "emscripten"))
                     "always look patterned. Simulated (DHARMa) residuals are not available in the browser version of EMA; run EMA in RStudio for them."
                   else "always look patterned; install the 'DHARMa' package for simulated residuals and a proper Q-Q plot."),
      chunks = paste(c(
        "# Pearson residuals vs fitted (install the DHARMa package for a better check).",
        sprintf("diag_data <- data.frame(fitted = fitted(%s), residual = residuals(%s, type = \"pearson\"))", fit_name, fit_name),
        "ggplot(diag_data, aes(x = fitted, y = residual)) +",
        "  geom_hline(yintercept = 0, linetype = \"dashed\", colour = \"grey40\") +",
        sprintf("  geom_point(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        "  labs(title = \"Pearson residuals vs fitted\", x = \"Fitted value\", y = \"Pearson residual\") +",
        DIAG_THEME
      ), collapse = "\n")
    ))
  }
  list(
    note = paste(
      "For counts and 0/1 data, ordinary residuals always look patterned, so these plots use simulated (DHARMa) residuals,",
      "which should be spread evenly between 0 and 1 when the model fits.",
      "Uniform Q-Q: the points should lie close to the diagonal line.",
      "Residuals vs predicted: the points should fill the band evenly, with the trend line near 0.5."
    ),
    chunks = c(
      paste(c(
        "# Simulated (DHARMa) residuals: if the model fits, they are spread evenly (uniformly) between 0 and 1.",
        sprintf("set.seed(%d)", seed),
        sprintf("sim_res <- DHARMa::simulateResiduals(%s, n = 250)", fit_name),
        sprintf("diag_data <- data.frame(predicted_rank = rank(fitted(%s)) / length(fitted(%s)), residual = residuals(sim_res))",
                fit_name, fit_name),
        "ggplot(diag_data, aes(sample = residual)) +",
        sprintf("  stat_qq(distribution = stats::qunif, alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  geom_abline(slope = 1, intercept = 0, colour = \"%s\") +", ECO_BLUE),
        "  labs(title = \"Uniform Q-Q plot of simulated residuals\", subtitle = \"Look for points close to the line\", x = \"Expected (uniform)\", y = \"Simulated residual\") +",
        DIAG_THEME
      ), collapse = "\n"),
      paste(c(
        "# Simulated residuals vs predicted value (as a rank from 0 to 1): no trend expected.",
        "ggplot(diag_data, aes(x = predicted_rank, y = residual)) +",
        "  geom_hline(yintercept = c(0.25, 0.5, 0.75), linetype = \"dashed\", colour = \"grey50\") +",
        sprintf("  geom_point(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  geom_smooth(method = \"loess\", formula = y ~ x, se = FALSE, colour = \"%s\") +   # trend line: should stay near 0.5", ECO_BLUE),
        "  scale_y_continuous(limits = c(0, 1)) +",
        "  labs(title = \"Simulated residuals vs predicted\", subtitle = \"Look for an even band with no trend\", x = \"Predicted value (rank, 0 to 1)\", y = \"Simulated residual\") +",
        DIAG_THEME
      ), collapse = "\n")
    )
  )
}

#' Normal Q-Q plot of one numeric vector, written as `vec_expr` in the script.
diag_chunk_qq <- function(vec_expr, title, comment) {
  paste(c(
    sprintf("# %s", comment),
    sprintf("ggplot(data.frame(value = %s), aes(sample = value)) +", vec_expr),
    sprintf("  stat_qq(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
    sprintf("  stat_qq_line(colour = \"%s\") +", ECO_BLUE),
    sprintf("  labs(title = %s, subtitle = \"Look for points close to the line\", x = \"Theoretical quantiles (normal)\", y = \"Sample quantiles\") +",
            r_str(title)),
    DIAG_THEME
  ), collapse = "\n")
}

QQ_NOTE <- "Normal Q-Q: if the values come from a normal distribution, the points lie close to the line. Ends bending away from it mean skew or heavy tails; steps mean many tied values."

#' Run the chunks of a diagnostic spec in `env`; a chunk that fails is left out.
run_diagnostics <- function(spec, env) {
  if (is.null(spec)) return(list(plots = list(), note = NULL, code = NULL))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  plots <- lapply(spec$chunks, function(code) {
    tryCatch(suppressWarnings(eval(parse(text = code), envir = env)), error = function(e) NULL)
  })
  ok <- !vapply(plots, is.null, logical(1))
  list(plots = plots[ok], note = spec$note,
       code = paste(c("# ---- Diagnostic plots ----", spec$chunks[ok]), collapse = "\n\n"))
}

#' Environment holding the cleaned data, the model and any extra objects.
diag_env <- function(df_clean, fit = NULL, ...) {
  env <- new.env(parent = asNamespace("ggplot2"))
  env$df_clean <- df_clean
  env$fit <- fit
  extras <- list(...)
  for (nm in names(extras)) assign(nm, extras[[nm]], envir = env)
  env
}

# ---- Correlation -------------------------------------------------------------

plot_code_correlation <- function(x, y, method, subtitle) {
  smooth <- if (method == "pearson") {
    sprintf("  geom_smooth(method = \"lm\", formula = y ~ x, colour = \"%s\", fill = \"%s\", alpha = 0.15, linewidth = 1.1) +   # straight line: Pearson measures linear association", ECO_BLUE, ECO_BLUE)
  } else {
    sprintf("  geom_smooth(method = \"loess\", formula = y ~ x, colour = \"%s\", fill = \"%s\", alpha = 0.15, linewidth = 1.1) +   # flexible curve: rank methods measure monotonic association", ECO_BLUE, ECO_BLUE)
  }
  paste(c(
    sprintf("ggplot(df_clean, aes(x = %s, y = %s)) +", r_name(x), r_name(y)),
    sprintf("  geom_point(alpha = 0.7, size = 2.5, colour = \"%s\") +", ECO_GREEN),
    smooth,
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +",
            r_str(paste(y, "vs", x)), r_str(subtitle), r_str(x), r_str(y)),
    ECO_THEME_CODE
  ), collapse = "\n")
}

# ---- Group comparisons -------------------------------------------------------

plot_code_groups <- function(y, g, subtitle, paired_id = NULL) {
  points <- if (is.null(paired_id)) {
    "  geom_jitter(width = 0.15, alpha = 0.6, size = 2) +"
  } else {
    sprintf(paste0("  geom_line(aes(group = %s), colour = \"grey60\", alpha = 0.5) +   # one line per paired unit\n",
                   "  geom_point(alpha = 0.7, size = 2) +"), r_name(paired_id))
  }
  paste(c(
    sprintf("ggplot(df_clean, aes(x = %s, y = %s)) +", r_name(g), r_name(y)),
    sprintf("  geom_boxplot(aes(fill = %s), alpha = 0.5, outlier.shape = NA) +", r_name(g)),
    "  scale_fill_brewer(palette = \"Set2\") +   # colour-blind-friendly group colours",
    points,
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +",
            r_str(paste(y, "by", g)), r_str(subtitle), r_str(g), r_str(y)),
    paste0(ECO_THEME_CODE, " +"),
    "  theme(legend.position = \"none\")"
  ), collapse = "\n")
}

# ---- Regression --------------------------------------------------------------

# geom_smooth() settings that reproduce each regression method on a 1-predictor plot.
smooth_for_method <- function(method_key) {
  switch(method_key,
    ols = "method = \"lm\"",
    ols_hc3 = "method = \"lm\"",
    gamma = "method = \"glm\", method.args = list(family = Gamma(link = \"log\"))",
    rlm = "method = MASS::rlm",
    poisson = "method = \"glm\", method.args = list(family = poisson(link = \"log\"))",
    negbin = "method = MASS::glm.nb",
    logistic = "method = \"glm\", method.args = list(family = binomial(link = \"logit\"))",
    NULL
  )
}

plot_code_regression <- function(y, x_vars, method_key, subtitle, x_is_numeric) {
  smooth <- smooth_for_method(method_key)
  single_numeric <- length(x_vars) == 1 && isTRUE(x_is_numeric) && !is.null(smooth)

  if (single_numeric) {
    point_layer <- if (method_key == "logistic") {
      sprintf("  geom_jitter(height = 0.03, width = 0, alpha = 0.6, colour = \"%s\") +   # 0/1 points, nudged so they do not overlap", ECO_GREEN)
    } else {
      sprintf("  geom_point(alpha = 0.7, size = 2.5, colour = \"%s\") +", ECO_GREEN)
    }
    return(paste(c(
      sprintf("ggplot(df_clean, aes(x = %s, y = %s)) +", r_name(x_vars), r_name(y)),
      point_layer,
      sprintf("  geom_smooth(%s, formula = y ~ x, colour = \"%s\", fill = \"%s\", alpha = 0.15, linewidth = 1.1) +   # the fitted model", smooth, ECO_BLUE, ECO_BLUE),
      sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +",
              r_str(paste(y, "vs", x_vars)), r_str(subtitle), r_str(x_vars), r_str(y)),
      ECO_THEME_CODE
    ), collapse = "\n"))
  }

  # Several predictors (or a model geom_smooth cannot draw): observed vs fitted.
  paste(c(
    "# With several predictors, compare what the model predicts with what was observed.",
    "df_clean$fitted_value <- predict(fit, type = \"response\")",
    sprintf("ggplot(df_clean, aes(x = fitted_value, y = %s)) +", r_name(y)),
    sprintf("  geom_point(alpha = 0.7, size = 2.5, colour = \"%s\") +", ECO_GREEN),
    "  geom_abline(slope = 1, intercept = 0, linetype = \"dashed\", colour = \"grey40\") +   # perfect-prediction line",
    sprintf("  labs(title = %s, subtitle = %s, x = \"Fitted value from the model\", y = %s) +",
            r_str(paste("Observed vs fitted:", y)), r_str(subtitle), r_str(y)),
    ECO_THEME_CODE
  ), collapse = "\n")
}
