# eco_models.R
# Ecological model recommender, preview runner and R code generator (Phase 2).
#   a) Community ordination  : NMDS (vegan::metaMDS) and CCA / RDA (vegan::cca, vegan::rda)
#   b) Species distribution  : binomial GLM (logit link) with occurrence curves
#   c) Abundance / counts    : Poisson vs negative binomial vs zero-inflated NB
#   d) Population dynamics   : logistic growth or Lotka-Volterra ODE (deSolve::ode)
#
# Glass-box design: each builder writes the analysis as plain R code (the code
# the student sees and downloads) and then *runs exactly that code* in a fresh
# environment holding `df`. Decisions (which method, Pass/Fail) are read from
# the objects that code created, so the code and the result cannot drift.
#
# Every run_*() function returns the standardized list from CLAUDE.md:
#   title, selected_method, assumptions_df, rationale, model_fit,
#   summary_table, plot_obj, r_code
# plus extras used by the app: method_key, n_used, n_dropped, posthoc_table,
# extra_table, extra_table_title, headline.
# Pure functions only: no reactivity, no `input$`.
# Helpers used from other files: preflight(), preflight_code(), assumption_row(),
# code_block(), capture_warnings(), validation_error(), has_pkg(), coef_table(),
# interpret_term(), fmt_num(), p_phrase() (stats_engine.R); r_name(), r_str(),
# ECO_GREEN, ECO_BLUE (plot_builder.R); find_species_columns(), time_columns(),
# is_binary01(), is_count_column() (data_profiler.R).

ECO_RED <- "#D55E00"
ECO_SEED <- 2026

ECO_MODELS <- c(
  nmds = "NMDS ordination",
  constrained = "Constrained ordination (CCA / RDA)",
  sdm = "Species distribution model (binomial GLM)",
  count = "Abundance model (Poisson / NB / zero-inflated NB)",
  ode = "Population dynamics ODE (logistic / Lotka-Volterra)",
  lm = "Simple linear model (lm)",
  gam = "Smooth curves: GAM / GAMM (mgcv)"
)

ECO_MODEL_HELP <- c(
  nmds = "Draws a map of sites where similar communities sit close together (Bray-Curtis dissimilarity). Optional environmental variables are fitted onto the map as arrows.",
  constrained = "Asks how much of the community pattern the environmental variables explain. Picks CCA (unimodal species responses) or RDA (linear responses) from the gradient length.",
  sdm = "Models the probability that a species is present (0/1) from habitat variables and draws occurrence probability curves with 95% confidence ribbons.",
  count = "Fits Poisson, negative binomial and zero-inflated negative binomial models to a count, checks dispersion and extra zeros, and keeps the model with the best AIC.",
  ode = "Fits a differential-equation model to populations through time: logistic growth for one population, Lotka-Volterra predator-prey cycles for two (first = prey, second = predator).",
  lm = "Fits a straight-line relationship by least squares: the baseline model of ecology. Easy to read, but it assumes a continuous response with normal residuals and constant spread, so compare its diagnostics with the specialised models.",
  gam = "Lets a response bend along a gradient (for example a temperature optimum) instead of forcing a straight line, and shows how curved it is (edf). Works for continuous, count and 0/1 responses. Add a random effect for repeatedly sampled sites to make it a GAMM."
)

# ---- Shared helpers ----------------------------------------------------------

#' c("a", "b") as it must appear in generated code.
cols_vec <- function(cols) sprintf("c(%s)", paste(r_str(cols), collapse = ", "))

#' Format a number so it survives a round trip through the generated code.
num_lit <- function(x) format(signif(x, 6), scientific = FALSE, trim = TRUE)

require_pkg <- function(pkg, what) {
  if (!has_pkg(pkg)) {
    if (in_browser()) {
      validation_error(sprintf(
        "%s needs the R package '%s', which is not available in the browser version of EMA. Run EMA in RStudio to use this model.",
        what, pkg))
    }
    validation_error(sprintf(
      "%s needs the R package '%s', which is not installed. Close the app, run install.packages(\"%s\") in R, then start the app again.",
      what, pkg, pkg))
  }
}

#' Fresh environment in which generated code runs, holding the raw data as `df`.
new_code_env <- function(df) {
  env <- new.env(parent = globalenv())
  env$df <- df
  env
}

#' Run a chunk of generated code in `env`; return the warnings it raised.
run_code <- function(env, code) {
  res <- tryCatch(
    capture_warnings(eval(parse(text = code), envir = env)),
    error = function(e) validation_error(paste("The model could not be fitted with these columns:", conditionMessage(e)),
                                         r_message = conditionMessage(e))
  )
  res$warnings
}

#' Evaluate plot code in `env` and return the ggplot it produces.
run_plot_code <- function(env, code) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  p <- tryCatch(eval(parse(text = code), envir = env),
                error = function(e) validation_error(paste("The plot could not be drawn:", conditionMessage(e)),
                                                    r_message = conditionMessage(e)))
  p
}

warnings_row <- function(warns) {
  warns <- unique(warns)
  assumption_row("Model convergence",
                 if (length(warns) == 0) "Fitted without warnings" else paste(warns, collapse = "; "),
                 NA, if (length(warns) == 0) "Pass" else "Warning")
}

#' Text / logical columns among `cols`, which become factors.
factor_columns <- function(d, cols) {
  cols[vapply(cols, function(cl) is.character(d[[cl]]) || is.logical(d[[cl]]) || is.factor(d[[cl]]), logical(1))]
}

factor_code <- function(cols) {
  if (length(cols) == 0) return(NULL)
  sprintf("df_clean$%s <- factor(df_clean$%s)   # categorical variable", r_name(cols), r_name(cols))
}

setup_code <- function(cols, pf, fac_cols = character(0)) {
  code_block("# ---- Step 1: complete cases ----", preflight_code(cols, pf$n, pf$n_dropped), factor_code(fac_cols))
}

eco_result <- function(title, selected_method, assumptions_df, rationale, model_fit, summary_table,
                       plot_obj, r_code, method_key, n_used, n_dropped, extra_table = NULL,
                       extra_table_title = NULL, headline = NULL, diag = NULL) {
  rownames(assumptions_df) <- NULL
  rownames(summary_table) <- NULL
  # Diagnostic plot code goes at the end of the script, after the main plot.
  if (!is.null(diag$code)) r_code <- code_block(r_code, "", diag$code)
  list(title = title, selected_method = selected_method, assumptions_df = assumptions_df,
       rationale = rationale, model_fit = model_fit, summary_table = summary_table,
       plot_obj = plot_obj, r_code = r_code, method_key = method_key, n_used = n_used,
       n_dropped = n_dropped, posthoc_table = NULL, extra_table = extra_table,
       extra_table_title = extra_table_title, headline = headline,
       diag_plots = if (is.null(diag)) list() else diag$plots, diag_note = diag$note)
}

#' Shepard plot for NMDS: how well map distances follow the community dissimilarities.
diag_spec_nmds <- function() {
  list(
    note = paste("Shepard plot: each point is a pair of sites. Distances on the NMDS map (y) should rise steadily with the",
                 "Bray-Curtis dissimilarity between the communities (x), with the points close to the red step line.",
                 "Wide scatter around the line means the 2-D map distorts the real differences (high stress)."),
    chunks = code_block(
      "# Shepard plot: do distances on the map follow the real community dissimilarities?",
      "shepard <- data.frame(dissimilarity = fit$diss, map_distance = fit$dist, monotone_fit = fit$dhat)",
      "shepard <- shepard[order(shepard$dissimilarity), ]",
      "ggplot(shepard, aes(x = dissimilarity, y = map_distance)) +",
      sprintf("  geom_point(alpha = 0.4, size = 1.6, colour = \"%s\") +", ECO_GREEN),
      sprintf("  geom_step(aes(y = monotone_fit), colour = \"%s\", linewidth = 1) +   # the best rising (monotone) fit", ECO_RED),
      "  labs(title = \"Shepard plot (NMDS)\",",
      "       subtitle = sprintf(\"Non-metric fit R-squared = %.3f (1 - stress^2)\", 1 - fit$stress^2),",
      "       x = \"Observed Bray-Curtis dissimilarity\", y = \"Distance on the NMDS map\") +",
      DIAG_THEME
    )
  )
}

#' Residuals over time for the population ODEs: runs above or below 0 mean the model misses a trend.
diag_spec_ode <- function(pops = NULL) {
  data_line <- if (is.null(pops)) {
    "diag_data <- data.frame(time = times, residual = observed - predicted, population = \"Population\")"
  } else {
    code_block(
      "diag_data <- rbind(",
      sprintf("  data.frame(time = times, residual = observed_prey - predicted[, \"prey\"], population = %s),", r_str(pops[1])),
      sprintf("  data.frame(time = times, residual = observed_predator - predicted[, \"predator\"], population = %s)", r_str(pops[2])),
      ")"
    )
  }
  list(
    note = paste("Residuals over time (observed minus model): they should bounce randomly around 0.",
                 "Long runs above or below 0, or waves, mean the model misses a systematic pattern",
                 "(the lag-1 autocorrelation in the Assumptions tab measures this)."),
    chunks = code_block(
      "# Residuals over time: observed minus model, should bounce randomly around 0.",
      data_line,
      "ggplot(diag_data, aes(x = time, y = residual, colour = population, shape = population)) +",
      "  geom_hline(yintercept = 0, linetype = \"dashed\", colour = \"grey40\") +",
      "  geom_line(alpha = 0.6) +",
      "  geom_point(size = 2) +",
      if (is.null(pops)) sprintf("  scale_colour_manual(values = \"%s\", guide = \"none\") +", ECO_GREEN)
      else sprintf("  scale_colour_manual(values = c(%s = \"%s\", %s = \"%s\")) +   # colour-blind-safe pair", r_str(pops[1]), OI_BLUE, r_str(pops[2]), OI_VERMILLION),
      if (is.null(pops)) "  guides(shape = \"none\") +",
      "  labs(title = \"Residuals over time\", subtitle = \"Look for random scatter around 0, with no runs or waves\",",
      "       x = \"Time\", y = \"Observed - model\", colour = NULL, shape = NULL) +",
      DIAG_THEME
    )
  )
}

none_to_null <- function(x) if (is.null(x) || length(x) == 0 || identical(x, "") || identical(x, "None")) NULL else x

# ---- Recommender -------------------------------------------------------------

#' Continuous (non-binary, non-time) numeric columns, in data order.
continuous_columns <- function(df, exclude = character(0)) {
  nm <- setdiff(names(df), c(exclude, time_columns(df)))
  nm[vapply(df[nm], function(x) is.numeric(x) && !is_binary01(x) && length(unique(x[!is.na(x)])) > 2, logical(1))]
}

#' Text columns with 2-10 levels: natural groups to colour an ordination by.
group_columns <- function(df) {
  names(df)[vapply(df, function(x) {
    k <- length(unique(x[!is.na(x)]))
    (is.character(x) || is.factor(x) || is.logical(x)) && k >= 2 && k <= 10
  }, logical(1))]
}

#' Columns that could be population sizes (positive numbers), best guesses first.
population_columns <- function(df) {
  nm <- setdiff(names(df), time_columns(df))
  pos <- nm[vapply(df[nm], function(x) is.numeric(x) && !is_binary01(x) && all(x[!is.na(x)] > 0) &&
                     length(unique(x[!is.na(x)])) > 2, logical(1))]
  prey <- grepl("prey|host|hare|resource", pos, ignore.case = TRUE)
  pred <- grepl("predator|parasit|lynx|consumer", pos, ignore.case = TRUE)
  popish <- grepl("density|abund|pop|count|biomass|^n_|size", pos, ignore.case = TRUE)
  rank <- ifelse(prey & popish, 1, ifelse(pred, 2, ifelse(popish, 3, 4)))
  pos[order(rank, seq_along(pos))]
}

#' Count columns, most overdispersed first, with their variance/mean ratio and zero share.
count_candidates <- function(df) {
  nm <- setdiff(names(df), time_columns(df))
  cnt <- nm[vapply(df[nm], is_count_column, logical(1))]
  if (length(cnt) == 0) return(data.frame(col = character(0), vm = numeric(0), zeros = numeric(0)))
  out <- data.frame(
    col = cnt,
    vm = vapply(cnt, function(cl) { x <- df[[cl]][!is.na(df[[cl]])]; if (mean(x) == 0) 0 else stats::var(x) / mean(x) }, numeric(1)),
    zeros = vapply(cnt, function(cl) mean(df[[cl]] == 0, na.rm = TRUE), numeric(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  out[order(-out$vm), , drop = FALSE]
}

#' Rank the ecological model families by how well they fit the data's shape.
#' Returns list(table = data.frame(Key, Model, Score, Suited, Evidence), defaults = named list).
recommend_eco_models <- function(df) {
  species <- find_species_columns(df)
  tcols <- time_columns(df)
  groups <- group_columns(df)
  rows <- list()
  defaults <- list()
  add <- function(key, score, evidence) {
    rows[[length(rows) + 1]] <<- data.frame(Key = key, Model = ECO_MODELS[[key]], Score = score,
                                            Suited = score >= 50, Evidence = evidence, stringsAsFactors = FALSE)
  }

  # a) Ordination
  env_num <- continuous_columns(df, exclude = species)
  env_num <- c(env_num, setdiff(names(df)[vapply(df, is_count_column, logical(1))], c(species, tcols, env_num)))
  env_num <- intersect(names(df), env_num)
  if (length(species) >= 3) {
    named <- all(grepl("^(sp|spp|species|taxon)", species, ignore.case = TRUE))
    add("nmds", if (named) 95 else 85,
        sprintf("%d species abundance columns (%s) form a community matrix", length(species),
                paste(utils::head(species, 5), collapse = ", ")))
    if (length(env_num) + length(groups) > 0) {
      add("constrained", if (named) 90 else 80,
          sprintf("Community matrix plus environmental variables (%s)",
                  paste(utils::head(c(env_num, groups), 4), collapse = ", ")))
    } else {
      add("constrained", 20, "Community matrix found, but no environmental variables to constrain it")
    }
  } else {
    add("nmds", 5, "Needs 3 or more species abundance columns (e.g. Sp_A, Sp_B, Sp_C)")
    add("constrained", 5, "Needs 3 or more species abundance columns plus environmental variables")
  }
  # Students may run any model, so a poorly matched one still gets runnable
  # guesses: every non-negative numeric column stands in for "species".
  ord_species <- species
  ord_env <- env_num
  if (length(ord_species) < 3) {
    ord_species <- setdiff(names(df)[vapply(df, function(x) is.numeric(x) && !is_binary01(x) && all(x >= 0, na.rm = TRUE), logical(1))], tcols)
    ord_env <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], ord_species)
  }
  defaults$nmds <- list(species_cols = ord_species, env_cols = utils::head(ord_env, 3),
                        group_col = if (length(groups)) groups[1] else NULL)
  defaults$constrained <- list(species_cols = ord_species,
                               env_cols = utils::head(if (length(ord_env)) ord_env else groups, 3), method = "auto")

  # b) Species distribution model
  binaries <- names(df)[vapply(df, is_binary01, logical(1))]
  if (length(binaries) > 0) {
    preds <- continuous_columns(df, exclude = c(binaries, species))
    add("sdm", if (length(preds) > 0) 90 else 30,
        if (length(preds) > 0) {
          sprintf("'%s' is 0/1 presence-absence; continuous habitat predictors: %s", binaries[1],
                  paste(utils::head(preds, 3), collapse = ", "))
        } else {
          sprintf("'%s' is 0/1, but there is no continuous habitat predictor", binaries[1])
        })
    defaults$sdm <- list(response = binaries[1], predictors = utils::head(preds, 2))
  } else {
    add("sdm", 5, "Needs a 0/1 presence-absence column")
    two_valued <- names(df)[vapply(df, function(x) length(unique(x[!is.na(x)])) == 2, logical(1))]
    resp <- if (length(two_valued)) two_valued[1] else NULL
    defaults$sdm <- list(response = resp, predictors = utils::head(continuous_columns(df, exclude = c(resp, species)), 2))
  }

  # Repeatedly sampled units (sites, plots, individuals) suggest a random effect.
  re_cols <- random_effect_columns(df)
  re_col <- if (length(re_cols)) re_cols[1] else NULL
  re_evidence <- if (is.null(re_col)) "" else {
    sprintf("; '%s' marks %d repeatedly sampled units, so add it as a random effect", re_col, length(unique(stats::na.omit(df[[re_col]]))))
  }

  # c) Counts
  cc <- count_candidates(df[, setdiff(names(df), species), drop = FALSE])
  if (nrow(cc) > 0) {
    top <- cc[1, ]
    preds <- continuous_columns(df, exclude = c(top$col, species, binaries))
    over <- top$vm > 1.5
    zi <- top$zeros >= 0.2
    score <- if (over && zi) 92 else if (over) 88 else if (zi) 65 else 55
    if (length(preds) == 0) score <- min(score, 30)
    add("count", score,
        sprintf("'%s' is a count: variance/mean = %.1f, %.0f%% zeros%s%s", top$col, top$vm, 100 * top$zeros,
                if (over) " (overdispersed)" else "", re_evidence))
    defaults$count <- list(response = top$col, predictors = utils::head(preds, 2), group_col = re_col)
  } else {
    add("count", 5, "Needs a column of whole-number counts")
    nonneg <- continuous_columns(df, exclude = species)
    nonneg <- nonneg[vapply(df[nonneg], function(x) all(x >= 0, na.rm = TRUE), logical(1))]
    resp <- if (length(nonneg)) nonneg[1] else NULL
    defaults$count <- list(response = resp, predictors = utils::head(continuous_columns(df, exclude = c(resp, species)), 2))
  }

  # d) Population dynamics
  pops <- population_columns(df[, setdiff(names(df), species), drop = FALSE])
  if (length(tcols) > 0 && length(pops) > 0) {
    two <- length(pops) >= 2
    add("ode", if (two) 95 else 85,
        sprintf("'%s' is a steadily increasing time column; population columns: %s", tcols[1],
                paste(utils::head(pops, 3), collapse = ", ")))
    defaults$ode <- list(time_col = tcols[1], pop_cols = utils::head(pops, if (two) 2 else 1))
  } else {
    add("ode", 5, "Needs a time column (time, day, year, ...) that increases, plus population sizes")
    nums <- names(df)[vapply(df, is.numeric, logical(1))]
    increasing <- nums[vapply(df[nums], function(x) { v <- x[!is.na(x)]; length(v) >= 3 && !is.unsorted(v, strictly = TRUE) }, logical(1))]
    tcol <- c(tcols, increasing, nums)[1]
    tcol <- if (is.na(tcol)) NULL else tcol
    pops <- setdiff(pops, tcol)
    defaults$ode <- list(time_col = tcol, pop_cols = utils::head(if (length(pops)) pops else setdiff(nums, tcol), 2))
  }

  # e) Simple linear model: the baseline for a continuous response.
  drivers <- "temp|moist|elev|alt|^ph$|precip|rain|depth|light|canopy|slope|day|time|year|month|week"
  cont <- continuous_columns(df, exclude = c(species, binaries))
  numeric_cols <- names(df)[vapply(df, function(x) is.numeric(x) && length(unique(x[!is.na(x)])) > 1, logical(1))]
  is_driver <- grepl(drivers, cont, ignore.case = TRUE)
  is_cnt <- vapply(df[cont], is_count_column, logical(1))
  resp <- c(cont[!is_driver & !is_cnt], cont[!is_cnt], cont)[1]   # prefer a measured, non-count response
  if (!is.na(resp)) {
    others <- setdiff(numeric_cols, c(resp, species, binaries))
    others <- c(others[grepl(drivers, others, ignore.case = TRUE)], others[!grepl(drivers, others, ignore.case = TRUE)])
    add("lm", if (length(others)) 60 else 20,
        if (length(others)) {
          sprintf("'%s' is continuous: a straight-line baseline to compare the specialised models against", resp)
        } else {
          sprintf("'%s' is continuous, but there is no numeric predictor", resp)
        })
    defaults$lm <- list(response = resp, predictors = utils::head(others, 2))
  } else {
    resp <- setdiff(numeric_cols, species)[1]
    add("lm", if (is.na(resp)) 5 else 35,
        if (is.na(resp)) "Needs a numeric response" else "No continuous response: counts and 0/1 data break a straight-line model's assumptions")
    resp <- if (is.na(resp)) NULL else resp
    defaults$lm <- list(response = resp, predictors = utils::head(setdiff(numeric_cols, c(resp, species)), 2))
  }

  # f) GAM / GAMM: a response that bends along a continuous gradient.
  # Responses are measured outcomes (not environmental drivers); the curve bends along a driver
  # such as temperature or flow. Counts and 0/1 columns are outcomes, never the x-axis.
  gam_drivers <- paste(drivers, "flow|veloc|current|discharge|salin|nutrient|oxygen|canopy|cover", sep = "|")
  smooth_x <- setdiff(names(df)[vapply(df, function(x) is.numeric(x) && !is_count_column(x) && length(unique(x[!is.na(x)])) >= 8, logical(1))],
                      c(species, binaries, re_col, tcols))
  named_x <- smooth_x[grepl(gam_drivers, smooth_x, ignore.case = TRUE)]
  gam_resp <- c(setdiff(cont, named_x), if (nrow(cc) > 0) cc$col[1], binaries)
  gam_resp <- gam_resp[!is.na(gam_resp)]
  gam_best <- NULL
  for (r in unique(gam_resp)) {
    xs <- setdiff(if (length(named_x)) named_x else smooth_x, r)
    for (x in utils::head(xs, 4)) {
      cv <- curvature_gain(df[[r]], df[[x]])
      if (is.null(gam_best) || cv > gam_best$gain) gam_best <- list(response = r, x = x, gain = cv, others = setdiff(xs, x))
    }
  }
  if (!is.null(gam_best) && is.finite(gam_best$gain)) {
    curved <- gam_best$gain > 4
    add("gam", if (curved) 86 else 45,
        paste0(if (curved) {
          sprintf("'%s' bends along '%s': a curve fits clearly better than a straight line", gam_best$response, gam_best$x)
        } else {
          sprintf("No clear curve between '%s' and '%s': a straight line may do, but a GAM will show it", gam_best$response, gam_best$x)
        }, if (curved && !is.null(re_col)) sub("so add it as a random effect", "so add it as a random effect (GAMM)", re_evidence) else ""))
    defaults$gam <- list(response = gam_best$response, predictors = gam_best$x, group_col = re_col)
  } else {
    add("gam", 5, "Needs a numeric predictor with 8 or more different values for a curve to bend along")
    defaults$gam <- list(response = defaults$lm$response, predictors = defaults$lm$predictors, group_col = re_col)
  }

  tab <- do.call(rbind, rows)
  tab <- tab[order(-tab$Score, match(tab$Key, names(ECO_MODELS))), , drop = FALSE]
  rownames(tab) <- NULL
  list(table = tab, defaults = defaults)
}

#' How much better a quadratic fits than a straight line (AIC units; counts on a
#' log scale). Above 4 = a clearly curved relationship worth a GAM.
curvature_gain <- function(y, x) {
  ok <- !is.na(y) & !is.na(x)
  y <- y[ok]; x <- x[ok]
  if (length(y) < 10 || !is.numeric(y) || !is.numeric(x) || length(unique(x)) < 4 || length(unique(y)) < 2) return(-Inf)
  if (all(y >= 0) && all(abs(y - round(y)) < 1e-8) && length(unique(y)) > 2) y <- log1p(y)
  tryCatch(stats::AIC(stats::lm(y ~ x)) - stats::AIC(stats::lm(y ~ x + I(x^2))), error = function(e) -Inf)
}

# ---- Dispatcher ----------------------------------------------------------------

#' Run one ecological model family. Used by the app.
#' Any family can be run on any dataset. Pass `recommendations` (the `table`
#' from recommend_eco_models()) to add a "Model match" diagnostic: a poorly
#' matched choice still runs, but the result says why another model ranked
#' higher, and a model that cannot run explains why it ranked low.
run_eco_model <- function(key, df, species_cols = NULL, env_cols = NULL, group_col = NULL,
                          method = "auto", response = NULL, predictors = NULL,
                          time_col = NULL, pop_cols = NULL, recommendations = NULL) {
  if (!key %in% names(ECO_MODELS)) validation_error(paste("Unknown ecological model:", key))
  res <- tryCatch(
    switch(key,
      nmds = run_nmds(df, species_cols, env_cols = env_cols, group_col = group_col),
      constrained = run_constrained_ordination(df, species_cols, env_cols, method = method),
      sdm = run_sdm(df, response, predictors),
      count = run_count_model(df, response, predictors, group_col = group_col),
      ode = run_population_ode(df, time_col, pop_cols),
      lm = run_linear_model(df, response, predictors),
      gam = run_gam_model(df, response, predictors, group_col = group_col)
    ),
    eco_validation_error = function(e) {
      if (is.null(recommendations)) stop(e)
      validation_error(paste0(conditionMessage(e), "\n\n", match_explanation(key, recommendations)), r_message = e$r_message)
    }
  )
  if (!is.null(recommendations)) res <- add_match_context(res, key, recommendations)
  res
}

#' Where `key` sits in the ranking: list(rank, n, score, suited, evidence, best).
model_match <- function(key, recommendations) {
  tab <- recommendations
  i <- match(key, tab$Key)
  list(rank = i, n = nrow(tab), score = tab$Score[i], suited = tab$Suited[i], evidence = tab$Evidence[i],
       best_key = tab$Key[1], best_model = tab$Model[1], best_score = tab$Score[1], best_evidence = tab$Evidence[1])
}

#' Plain-English sentence on why this model ranked where it did.
match_explanation <- function(key, recommendations) {
  m <- model_match(key, recommendations)
  txt <- sprintf("This model ranked #%d of %d for this dataset (%d%% match): %s.", m$rank, m$n, m$score, m$evidence)
  if (m$rank > 1) {
    txt <- paste(txt, sprintf("The best match is %s (%d%%): %s.", m$best_model, m$best_score, m$best_evidence))
  }
  txt
}

#' Prepend a "Model match" row to the diagnostics, and when the match is poor,
#' tell the student in the rationale why another model was ranked higher.
add_match_context <- function(res, key, recommendations) {
  m <- model_match(key, recommendations)
  metric <- if (m$rank == 1) {
    sprintf("Best match (%d%%): %s", m$score, m$evidence)
  } else if (m$suited) {
    sprintf("Good match, ranked #%d of %d (%d%%): %s", m$rank, m$n, m$score, m$evidence)
  } else {
    sprintf("Poor match, ranked #%d of %d (%d%%): %s. Ranked higher: %s (%d%%)", m$rank, m$n, m$score, m$evidence,
            m$best_model, m$best_score)
  }
  res$assumptions_df <- rbind(assumption_row("Model match for this dataset", metric, NA, if (m$suited) "Pass" else "Warning"),
                              res$assumptions_df)
  if (!m$suited) {
    res$rationale <- paste(res$rationale, sprintf(
      "Note: this model is not a natural fit for this dataset (%s). %s was ranked first because %s. Running a poorly matched model is a good exercise: look at which diagnostics turn to Warning or Fail, and compare them with the top-ranked model.",
      tolower_first(m$evidence), m$best_model, tolower_first(m$best_evidence)))
  }
  res$match <- m
  res
}

tolower_first <- function(x) {
  if (grepl("^'", x)) return(x)   # starts with a column name: keep its case
  paste0(tolower(substr(x, 1, 1)), substring(x, 2))
}

# ---- a) Community ordination -----------------------------------------------------

check_species_input <- function(df, species_cols) {
  species_cols <- unique(species_cols)
  if (length(species_cols) < 3) validation_error("Ordination needs at least 3 species (abundance) columns.")
  missing_cols <- setdiff(species_cols, names(df))
  if (length(missing_cols)) validation_error(paste("Column(s) not found in the data:", paste(missing_cols, collapse = ", ")))
  bad <- species_cols[!vapply(df[species_cols], function(x) is.numeric(x) && all(x >= 0, na.rm = TRUE), logical(1))]
  if (length(bad)) validation_error(sprintf("Species columns must hold abundances (numbers of 0 or more): check %s.", paste(bad, collapse = ", ")))
  species_cols
}

community_code <- function(species_cols) {
  code_block(
    "# ---- Step 2: the community matrix (sites in rows, species in columns) ----",
    sprintf("species <- df_clean[, %s]", cols_vec(species_cols)),
    "# Sites where no species was recorded cannot be compared, so drop them.",
    "keep <- rowSums(species) > 0",
    "sum(!keep)   # number of empty sites removed",
    "df_clean <- df_clean[keep, ]",
    "species <- species[keep, ]"
  )
}

empty_sites_row <- function(n_empty) {
  assumption_row("Empty sites removed", sprintf("%d site(s) with no individuals dropped", n_empty), NA,
                 if (n_empty == 0) "Pass" else "Warning")
}

check_sites <- function(env, min_sites = 5) {
  n <- nrow(env$df_clean)
  if (n < min_sites) validation_error(sprintf("Only %d sites have species records; ordination needs at least %d.", n, min_sites))
  n
}

stress_label <- function(s) {
  if (s < 0.05) "excellent" else if (s < 0.10) "good" else if (s < 0.20) "usable" else "poor: the 2-D map distorts the real differences"
}

#' NMDS on Bray-Curtis dissimilarities, with optional envfit of environmental variables.
run_nmds <- function(df, species_cols, env_cols = NULL, group_col = NULL, seed = ECO_SEED) {
  require_pkg("vegan", "NMDS ordination")
  sp <- check_species_input(df, species_cols)
  env_cols <- setdiff(unique(env_cols), sp)
  group_col <- none_to_null(group_col)
  if (!is.null(group_col) && group_col %in% sp) group_col <- NULL
  cols <- unique(c(sp, env_cols, group_col))
  pf <- preflight(df, cols)
  fac <- factor_columns(pf$df_clean, unique(c(env_cols, group_col)))

  ex <- new_code_env(df)
  setup <- setup_code(cols, pf, fac)
  community <- community_code(sp)
  fit_code <- code_block(
    "# ---- Step 3: NMDS on Bray-Curtis dissimilarities ----",
    "# NMDS starts from random layouts, so fix the random seed to make the result repeatable.",
    sprintf("set.seed(%d)", seed),
    "fit <- vegan::metaMDS(species, distance = \"bray\", k = 2, trymax = 50, trace = 0)",
    "fit$stress      # below 0.20 = usable map, below 0.10 = good, below 0.05 = excellent",
    "fit$converged   # TRUE = the same best layout was found more than once"
  )
  run_code(ex, setup)
  run_code(ex, community)
  n_empty <- sum(!ex$keep)
  n <- check_sites(ex)
  warns <- run_code(ex, fit_code)
  fit <- ex$fit

  env_code <- NULL
  env_tab <- NULL
  if (length(env_cols) > 0) {
    env_code <- code_block(
      "",
      "# ---- Step 4: which environmental variables line up with the community pattern? ----",
      sprintf("env <- df_clean[, %s, drop = FALSE]", cols_vec(env_cols)),
      sprintf("set.seed(%d)", seed),
      "env_fit <- vegan::envfit(fit, env, permutations = 999)",
      "env_fit   # r2 = how strongly each variable lines up with the map; Pr(>r) = permutation p-value"
    )
    warns <- c(warns, run_code(ex, env_code))
    ef <- ex$env_fit
    parts <- list()
    if (!is.null(ef$vectors)) {
      parts[[1]] <- data.frame(Variable = names(ef$vectors$r), Type = "Gradient (arrow)",
                               R2 = round(unname(ef$vectors$r), 3), P_Value = unname(ef$vectors$pvals),
                               stringsAsFactors = FALSE)
    }
    if (!is.null(ef$factors)) {
      parts[[length(parts) + 1]] <- data.frame(Variable = names(ef$factors$r), Type = "Factor (group centres)",
                                               R2 = round(unname(ef$factors$r), 3), P_Value = unname(ef$factors$pvals),
                                               stringsAsFactors = FALSE)
    }
    env_tab <- do.call(rbind, parts)
    env_tab <- env_tab[order(-env_tab$R2), , drop = FALSE]
  }

  stress <- fit$stress
  converged <- isTRUE(as.logical(fit$converged))
  rows <- rbind(
    sample_size_row(n + n_empty, pf$n_dropped),
    empty_sites_row(n_empty),
    assumption_row("Species columns", sprintf("%d species, all abundances >= 0", length(sp)), NA,
                   if (length(sp) >= 3) "Pass" else "Fail"),
    assumption_row("Stress (goodness of the 2-D map)", sprintf("stress = %.3f: %s (Pass below 0.20)", stress, stress_label(stress)),
                   NA, if (stress < 0.20) "Pass" else "Fail"),
    assumption_row("Solution repeated (convergence)",
                   if (converged) "Best layout found again from a new random start" else "Best layout not repeated within 50 tries",
                   NA, if (converged) "Pass" else "Warning"),
    warnings_row(warns)
  )

  sp_scores <- as.data.frame(vegan::scores(fit, display = "species"))
  sp_tab <- data.frame(Species = rownames(sp_scores), NMDS1 = round(sp_scores[, 1], 3),
                       NMDS2 = round(sp_scores[, 2], 3), stringsAsFactors = FALSE)

  has_vectors <- !is.null(env_tab) && any(env_tab$Type == "Gradient (arrow)")
  subtitle <- sprintf("Stress = %.3f, %d sites, %d species", stress, n, length(sp))
  plot_code <- plot_code_nmds(group_col, has_vectors, subtitle)
  plot_obj <- run_plot_code(ex, plot_code)

  why <- sprintf("NMDS was chosen because the data hold abundances of %d species across %d sites; it places sites on a map so that sites with similar communities (Bray-Curtis dissimilarity, which ignores species absent from both) sit close together. The stress of %.3f is %s.",
                 length(sp), n, stress, stress_label(stress))
  if (!is.null(env_tab)) {
    top <- env_tab[1, ]
    why <- paste(why, sprintf("'%s' lines up most strongly with community composition (r2 = %.2f, %s)%s.",
                              top$Variable, top$R2, p_phrase(top$P_Value),
                              if (top$P_Value < 0.05) ", so communities change along this variable" else ", but this is not clearly more than chance"))
  }

  eco_result(
    title = sprintf("NMDS ordination: %d species", length(sp)),
    selected_method = "NMDS (Bray-Curtis, k = 2)",
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = if (is.null(env_tab)) sp_tab else env_tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== NMDS ordination (vegan) ====", "", setup, "", community, "", fit_code, env_code,
                        "", "# ---- Plot ----", plot_code),
    method_key = "nmds", n_used = n, n_dropped = pf$n_dropped + n_empty,
    extra_table = if (is.null(env_tab)) NULL else sp_tab,
    extra_table_title = if (is.null(env_tab)) NULL else "Species scores (where each species sits on the map)",
    headline = list(label = "Stress", value = sprintf("%.3f", stress)),
    diag = run_diagnostics(diag_spec_nmds(), ex)
  )
}

plot_code_nmds <- function(group_col, has_vectors, subtitle) {
  code_block(
    "library(ggplot2)",
    "site_scores <- as.data.frame(vegan::scores(fit, display = \"sites\"))",
    "species_scores <- as.data.frame(vegan::scores(fit, display = \"species\"))",
    "species_scores$species <- rownames(species_scores)",
    if (!is.null(group_col)) sprintf("site_scores$group <- factor(df_clean$%s)   # colour sites by %s", r_name(group_col), group_col),
    if (has_vectors) c(
      "env_arrows <- as.data.frame(vegan::scores(env_fit, display = \"vectors\"))",
      "# Stretch the arrows to fit the plot; their relative lengths still show how strong each fit is.",
      "env_arrows <- env_arrows * 0.7 * max(abs(site_scores[, 1:2])) / max(abs(env_arrows))",
      "env_arrows$variable <- rownames(env_arrows)"
    ),
    "ggplot(site_scores, aes(x = NMDS1, y = NMDS2)) +",
    "  geom_hline(yintercept = 0, colour = \"grey85\") +",
    "  geom_vline(xintercept = 0, colour = \"grey85\") +",
    if (has_vectors) c(
      "  geom_segment(data = env_arrows, aes(x = 0, y = 0, xend = NMDS1, yend = NMDS2),",
      "               arrow = arrow(length = unit(0.25, \"cm\")), colour = \"grey30\") +",
      "  geom_text(data = env_arrows, aes(x = NMDS1 * 1.12, y = NMDS2 * 1.12, label = variable), colour = \"grey20\") +"
    ),
    if (!is.null(group_col)) {
      c("  geom_point(aes(colour = group, shape = group), size = 3, alpha = 0.8) +   # one point per site",
        sprintf("  scale_colour_manual(values = rep_len(%s, nlevels(site_scores$group))) +   # colour-blind-safe colours", OKABE_ITO_CODE),
        "  scale_shape_manual(values = rep_len(c(16, 17, 15, 18, 1, 2, 0, 5), nlevels(site_scores$group))) +   # and a shape per group")
    } else {
      sprintf("  geom_point(colour = \"%s\", size = 3, alpha = 0.8) +   # one point per site", ECO_GREEN)
    },
    sprintf("  geom_text(data = species_scores, aes(label = species), colour = \"%s\", fontface = \"italic\") +", ECO_BLUE),
    "  coord_equal(clip = \"off\") +   # equal axis scales, so distances on the map are honest",
    sprintf("  labs(title = \"NMDS ordination (Bray-Curtis)\", subtitle = %s, x = \"NMDS1\", y = \"NMDS2\"%s) +", r_str(subtitle),
            if (!is.null(group_col)) paste0(", colour = ", r_str(group_col), ", shape = ", r_str(group_col)) else ""),
    ECO_THEME_CODE
  )
}

#' CCA or RDA of the community against environmental predictors.
#' method = "auto" picks from the DCA gradient length (> 4 SD: CCA, otherwise RDA).
run_constrained_ordination <- function(df, species_cols, env_cols, method = c("auto", "cca", "rda"), seed = ECO_SEED) {
  require_pkg("vegan", "Constrained ordination")
  method <- match.arg(method)
  sp <- check_species_input(df, species_cols)
  env_cols <- setdiff(unique(env_cols), sp)
  if (length(env_cols) == 0) validation_error("CCA / RDA needs at least one environmental variable to explain the community.")
  cols <- unique(c(sp, env_cols))
  pf <- preflight(df, cols)
  fac <- factor_columns(pf$df_clean, env_cols)

  ex <- new_code_env(df)
  setup <- setup_code(cols, pf, fac)
  community <- code_block(community_code(sp), sprintf("env <- df_clean[, %s, drop = FALSE]   # environmental variables", cols_vec(env_cols)))
  dca_code <- code_block(
    "# ---- Step 3: how long is the main gradient? (detrended correspondence analysis) ----",
    "dca <- vegan::decorana(species)",
    "gradient_length <- diff(range(dca$rproj[, 1]))",
    "gradient_length   # in SD units: above 4 = species peak along it (CCA); below 4 = mostly linear (RDA)"
  )
  run_code(ex, setup)
  run_code(ex, community)
  n_empty <- sum(!ex$keep)
  n <- check_sites(ex)
  warns <- run_code(ex, dca_code)
  grad <- ex$gradient_length
  suggested <- if (grad > 4) "cca" else "rda"
  chosen <- if (method == "auto") suggested else method

  rhs <- paste(r_name(env_cols), collapse = " + ")
  fit_code <- if (chosen == "cca") {
    code_block(
      "# ---- Step 4: chosen method: Canonical Correspondence Analysis (CCA) ----",
      "# CCA assumes each species has an optimum along the gradients (unimodal responses).",
      sprintf("fit <- vegan::cca(species ~ %s, data = env)", rhs)
    )
  } else {
    code_block(
      "# ---- Step 4: chosen method: Redundancy Analysis (RDA) on Hellinger-transformed abundances ----",
      "# RDA assumes linear responses; the Hellinger transformation stops very abundant species from dominating.",
      "species_hel <- vegan::decostand(species, method = \"hellinger\")",
      sprintf("fit <- vegan::rda(species_hel ~ %s, data = env)", rhs)
    )
  }
  fit_code <- code_block(fit_code,
                         "fit$CCA$tot.chi / fit$tot.chi   # share of community variation explained by the environment")
  warns <- c(warns, run_code(ex, fit_code))
  fit <- ex$fit
  # Constant variables (or single-category factors) are dropped as aliased; if
  # nothing is left, the model has no constrained axes to test or plot.
  if (is.null(fit$CCA) || isTRUE(fit$CCA$rank == 0)) {
    validation_error("None of the environmental variables vary across the sites used (each is constant or has a single category), so they cannot explain the community. Pick variables that change between sites.")
  }

  test_code <- code_block(
    "",
    "# ---- Step 5: permutation tests (shuffle the sites 999 times) ----",
    sprintf("set.seed(%d)", seed),
    "overall_test <- anova(fit, permutations = 999)   # does the environment explain the community at all?",
    "overall_test",
    sprintf("set.seed(%d)", seed),
    "term_tests <- anova(fit, by = \"terms\", permutations = 999)   # each variable, added in order",
    "term_tests",
    if (length(env_cols) >= 2) "vegan::vif.cca(fit)   # above 10 = environmental variables overlap too much"
  )
  warns <- c(warns, run_code(ex, test_code))

  overall <- as.data.frame(ex$overall_test)
  overall_p <- overall[1, "Pr(>F)"]
  if (is.na(overall_p)) {
    validation_error("The permutation test could not be computed: there are too many environmental variables for this few sites (no residual variation left). Use fewer variables or more sites.")
  }
  terms <- as.data.frame(ex$term_tests)
  term_tab <- data.frame(Term = rownames(terms), Df = terms$Df, Inertia = round(terms[[2]], 4),
                         F = round(terms$F, 3), P_Value = terms[["Pr(>F)"]], stringsAsFactors = FALSE)
  total <- fit$tot.chi
  constrained <- fit$CCA$tot.chi
  share <- constrained / total
  part_tab <- data.frame(Component = c("Total", "Explained by environment (constrained)", "Unexplained (residual)"),
                         Inertia = round(c(total, constrained, total - constrained), 4),
                         Proportion = round(c(1, share, 1 - share), 3), stringsAsFactors = FALSE)

  n_terms <- ncol(stats::model.matrix(stats::as.formula(paste("~", rhs)), data = ex$env)) - 1
  rows <- rbind(
    sample_size_row(n + n_empty, pf$n_dropped),
    empty_sites_row(n_empty),
    assumption_row("Gradient length (DCA axis 1)",
                   sprintf("%.2f SD: %s suggested (CCA above 4 SD, RDA below)%s", grad, toupper(suggested),
                           if (chosen != suggested) sprintf("; %s chosen by you", toupper(chosen)) else ""),
                   NA, if (chosen == suggested) "Pass" else "Warning"),
    assumption_row("Sites per environmental term", sprintf("%d sites / %d terms = %.1f (Pass at 5 or more)", n, n_terms, n / n_terms),
                   NA, if (n / n_terms >= 5) "Pass" else "Warning")
  )
  if (length(env_cols) >= 2) {
    v <- vegan::vif.cca(fit)
    # vif.cca() gives NA for constraints dropped as constant or perfectly collinear.
    rows <- rbind(rows, if (anyNA(v)) {
      assumption_row("Collinearity (VIF)", sprintf("constant or perfectly collinear variable(s) dropped by the model: %s",
                                                   paste(names(v)[is.na(v)], collapse = ", ")), NA, "Warning")
    } else {
      assumption_row("Collinearity (VIF)", sprintf("max VIF = %.2f (%s); warn above 10", max(v), names(v)[which.max(v)]),
                     NA, if (max(v) > 10) "Warning" else "Pass")
    })
  }
  rows <- rbind(rows,
    assumption_row("Overall permutation test", sprintf("F = %.2f, %.0f%% of variation explained", overall[1, "F"], 100 * share),
                   overall_p, if (overall_p < 0.05) "Pass" else "Warning"),
    warnings_row(warns)
  )

  rank <- fit$CCA$rank
  axis_names <- colnames(vegan::scores(fit, display = "sites", choices = 1:2))
  label <- if (chosen == "cca") "CCA (Canonical Correspondence Analysis)" else "RDA (Redundancy Analysis, Hellinger)"
  subtitle <- sprintf("%s: environment explains %.1f%% of variation (%s)", toupper(chosen), 100 * share, p_phrase(overall_p))
  plot_code <- plot_code_constrained(rank, axis_names, label, subtitle)
  plot_obj <- run_plot_code(ex, plot_code)

  sig_terms <- term_tab$Term[!is.na(term_tab$P_Value) & term_tab$P_Value < 0.05]
  why <- sprintf("The main compositional gradient is %.2f SD long, so %s. Together, %s %s %.1f%% of the variation in community composition (permutation test %s).",
                 grad,
                 if (chosen == "cca") "species are expected to peak somewhere along it and CCA (unimodal responses) was used" else "species respond roughly linearly and RDA on Hellinger-transformed abundances was used",
                 paste(env_cols, collapse = ", "), if (length(env_cols) == 1) "explains" else "explain", 100 * share, p_phrase(overall_p))
  why <- paste(why, if (length(sig_terms)) {
    sprintf("Significant variables: %s; species and sites near their arrows are most associated with high values.", paste(sig_terms, collapse = ", "))
  } else {
    "No single variable was significant on its own."
  })

  eco_result(
    title = sprintf("Constrained ordination: species ~ %s", paste(env_cols, collapse = " + ")),
    selected_method = label,
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = term_tab,
    plot_obj = plot_obj,
    r_code = code_block(sprintf("# ==== Constrained ordination (%s, vegan) ====", toupper(chosen)), "", setup, "", community, "",
                        dca_code, "", fit_code, test_code, "", "# ---- Plot ----", plot_code),
    method_key = chosen, n_used = n, n_dropped = pf$n_dropped + n_empty,
    extra_table = part_tab, extra_table_title = "How much variation the environment explains",
    headline = list(label = "Variation explained", value = sprintf("%.1f%%", 100 * share)),
    diag = list(plots = list(), code = NULL, note = "Constrained ordination has no residual plots. Its checks are the permutation tests (is each axis and variable more than chance?) and the variance inflation factors in the Assumptions & Diagnostics tab.")
  )
}

plot_code_constrained <- function(rank, axis_names, label, subtitle) {
  arrows <- if (rank >= 2) {
    "env_arrows <- as.data.frame(vegan::scores(fit, display = \"bp\", choices = 1:2, scaling = 2))"
  } else {
    c("bp <- vegan::scores(fit, display = \"bp\", choices = 1, scaling = 2)",
      "env_arrows <- data.frame(Axis1 = bp[, 1], Axis2 = 0)   # only one constrained axis, so arrows lie flat")
  }
  code_block(
    "library(ggplot2)",
    "# Scaling 2 shows how species relate to the environmental arrows.",
    "site_scores <- as.data.frame(vegan::scores(fit, display = \"sites\", choices = 1:2, scaling = 2))",
    "species_scores <- as.data.frame(vegan::scores(fit, display = \"species\", choices = 1:2, scaling = 2))",
    arrows,
    "names(site_scores) <- c(\"Axis1\", \"Axis2\")",
    "names(species_scores) <- c(\"Axis1\", \"Axis2\")",
    "names(env_arrows) <- c(\"Axis1\", \"Axis2\")",
    "species_scores$species <- rownames(species_scores)",
    "env_arrows$variable <- rownames(env_arrows)",
    "# Stretch the arrows to fit the plot; their relative lengths still matter.",
    "env_arrows[, 1:2] <- env_arrows[, 1:2] * 0.7 * max(abs(site_scores)) / max(abs(env_arrows[, 1:2]))",
    "ggplot(site_scores, aes(x = Axis1, y = Axis2)) +",
    "  geom_hline(yintercept = 0, colour = \"grey85\") +",
    "  geom_vline(xintercept = 0, colour = \"grey85\") +",
    "  geom_segment(data = env_arrows, aes(x = 0, y = 0, xend = Axis1, yend = Axis2),",
    "               arrow = arrow(length = unit(0.25, \"cm\")), colour = \"grey30\") +",
    "  geom_text(data = env_arrows, aes(x = Axis1 * 1.12, y = Axis2 * 1.12, label = variable), colour = \"grey20\") +",
    sprintf("  geom_point(colour = \"%s\", size = 3, alpha = 0.7) +   # one point per site", ECO_GREEN),
    sprintf("  geom_text(data = species_scores, aes(label = species), colour = \"%s\", fontface = \"italic\") +", ECO_BLUE),
    "  coord_equal(clip = \"off\") +",
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +", r_str(label), r_str(subtitle),
            r_str(axis_names[1]), r_str(axis_names[2])),
    ECO_THEME_CODE
  )
}

# ---- b) Species distribution model ----------------------------------------------

#' Binomial GLM (logit link) of presence/absence on habitat predictors.
run_sdm <- function(df, response, predictors, seed = ECO_SEED) {
  if (is.null(response) || !response %in% names(df)) {
    validation_error("Pick the presence / absence (0/1) column. This dataset may have no column with exactly two values, which a presence / absence model needs.")
  }
  predictors <- setdiff(unique(predictors), response)
  if (length(predictors) == 0) validation_error("Pick at least one habitat predictor that is different from the presence column.")
  cols <- c(response, predictors)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  yv <- d[[response]]
  if (length(unique(yv)) != 2) {
    validation_error(sprintf("'%s' must have exactly two values (presence = 1, absence = 0) in the rows used.", response))
  }
  fac <- factor_columns(d, predictors)
  num_preds <- setdiff(predictors[vapply(d[predictors], is.numeric, logical(1))], fac)
  if (length(num_preds) == 0) validation_error("A species distribution model needs at least one continuous habitat predictor (for example temperature).")
  if (pf$n <= length(predictors) + 1) validation_error("Too few complete rows for this many predictors.")

  y_code <- NULL
  if (!(is.numeric(yv) && all(yv %in% c(0, 1)))) {
    vals <- binary_values(yv)
    y_code <- sprintf("df_clean$%s <- as.integer(df_clean$%s == %s)   # 1 = %s, 0 = %s",
                      r_name(response), r_name(response), r_str(vals[2]), vals[2], vals[1])
  }
  fml_text <- paste(r_name(response), "~", paste(r_name(predictors), collapse = " + "))
  ex <- new_code_env(df)
  setup <- code_block(setup_code(cols, pf, fac), y_code)
  use_dharma <- has_pkg("DHARMa")
  use_vif <- length(predictors) >= 2 && has_pkg("car")
  y <- r_name(response)
  fit_code <- code_block(
    "# ---- Step 2: fit the species distribution model (logistic GLM) ----",
    sprintf("fit <- glm(%s, family = binomial(link = \"logit\"), data = df_clean)", fml_text),
    "summary(fit)",
    "exp(coef(fit))   # odds ratios: how each predictor multiplies the odds of presence",
    "",
    "# ---- Step 3: diagnostics ----",
    "max(abs(summary(fit)$coefficients[, \"Std. Error\"]))   # above 10 suggests separation",
    "p_hat <- fitted(fit)   # predicted probability of presence at each site",
    "sum(p_hat < 1e-6 | p_hat > 1 - 1e-6)   # sites predicted as a certain 0 or 1: another sign of separation",
    if (use_dharma) c(
      "# Dispersion check with simulated (DHARMa) residuals, which work for 0/1 data.",
      sprintf("set.seed(%d)", seed),
      "sim_res <- DHARMa::simulateResiduals(fit, n = 250)",
      "dispersion_test <- DHARMa::testDispersion(sim_res, plot = FALSE)",
      "dispersion_test   # p >= 0.05 = no over- or under-dispersion"
    ) else c(
      "dispersion_ratio <- sum(residuals(fit, type = \"pearson\")^2) / df.residual(fit)",
      "dispersion_ratio   # near 1 is fine (only a rough check for 0/1 data)"
    ),
    if (use_vif) vif_code("fit", "above 5 = predictors overlap strongly"),
    "# AUC: chance that a random presence site gets a higher predicted probability than a random absence site.",
    sprintf("presences <- p_hat[df_clean$%s == 1]", y),
    sprintf("absences <- p_hat[df_clean$%s == 0]", y),
    "auc <- mean(outer(presences, absences, \">\") + 0.5 * outer(presences, absences, \"==\"))",
    "auc   # 0.5 = no better than chance, above 0.7 = useful, above 0.8 = good"
  )
  run_code(ex, setup)
  warns <- run_code(ex, fit_code)
  fit <- ex$fit
  dc <- ex$df_clean
  n <- nrow(dc)

  coefs <- summary(fit)$coefficients
  max_se <- max(abs(coefs[, "Std. Error"]))
  n_certain <- sum(ex$p_hat < 1e-6 | ex$p_hat > 1 - 1e-6)
  n1 <- sum(dc[[response]] == 1)
  n0 <- sum(dc[[response]] == 0)
  n_par <- nrow(coefs) - 1
  epv <- min(n1, n0) / max(n_par, 1)
  auc <- ex$auc

  rows <- rbind(
    sample_size_row(n, pf$n_dropped),
    assumption_row("Presence / absence response", sprintf("%d presences (1) and %d absences (0)", n1, n0), NA, "Pass"),
    assumption_row("Events per predictor", sprintf("%.1f of the rarer outcome per coefficient (Pass at 10 or more)", epv), NA,
                   if (epv >= 10) "Pass" else "Warning"),
    assumption_row("Separation (largest standard error)", sprintf("max |SE| = %.2f (warn above 10)", max_se), NA,
                   if (max_se > 10) "Warning" else "Pass"),
    assumption_row("Fitted probabilities of exactly 0 or 1", sprintf("%d site(s)", n_certain), NA,
                   if (n_certain == 0) "Pass" else "Warning")
  )
  if (use_dharma) {
    dt <- ex$dispersion_test
    rows <- rbind(rows, assumption_row("Dispersion (DHARMa simulated residuals)", sprintf("ratio = %.2f", dt$statistic), dt$p.value,
                                       if (dt$p.value >= 0.05) "Pass" else "Warning"))
  } else {
    rows <- rbind(rows, assumption_row("Dispersion (Pearson, rough for 0/1 data)", sprintf("ratio = %.2f; %s", ex$dispersion_ratio, missing_pkg_hint("DHARMa")),
                                       NA, "Warning"))
  }
  if (use_vif) {
    rows <- rbind(rows, vif_row(fit))
  }
  rows <- rbind(rows,
    assumption_row("Discrimination (AUC)", sprintf("AUC = %.3f (0.5 = chance; Pass at 0.7 or more)", auc), NA,
                   if (auc >= 0.7) "Pass" else "Warning"),
    warnings_row(warns)
  )

  tab <- coef_table(coefs, exp_label = "Odds_Ratio")
  focal <- num_preds[1]
  others <- setdiff(predictors, focal)
  subtitle <- sprintf("Binomial GLM, n = %d, AUC = %.2f%s", n, auc,
                      if (length(others)) sprintf("; %s held at typical values", paste(others, collapse = ", ")) else "")
  plot_code <- plot_code_sdm(response, focal, others, dc, subtitle)
  plot_obj <- run_plot_code(ex, plot_code)
  nd <- ex$new_data
  p_lo <- nd$probability[1]
  p_hi <- nd$probability[nrow(nd)]

  why <- sprintf("A binomial GLM (logistic regression) was used because '%s' records presence (1) or absence (0), so the model estimates how habitat changes the probability that the species occurs. AUC = %.2f, so the model %s.",
                 response, auc,
                 if (auc >= 0.8) "separates occupied from unoccupied sites well" else if (auc >= 0.7) "separates occupied from unoccupied sites reasonably" else "separates occupied from unoccupied sites poorly")
  why <- paste(why, interpret_term(tab[tab$Term == focal | tab$Term == "(Intercept)", ], response, "logit"),
               sprintf("Predicted occurrence moves from %.0f%% at the lowest %s to %.0f%% at the highest.", 100 * p_lo, focal, 100 * p_hi))
  if (max_se > 10 || n_certain > 0) {
    why <- paste(why, "Warning: a predictor almost perfectly separates presences from absences, so some estimates are unstable.")
  }

  eco_result(
    title = sprintf("Species distribution model: %s", fml_text),
    selected_method = "Binomial GLM (logit link)",
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== Species distribution model (binomial GLM) ====", "", setup, "", fit_code, "",
                        "# ---- Plot: predicted occurrence probability ----", plot_code),
    method_key = "sdm", n_used = n, n_dropped = pf$n_dropped,
    headline = list(label = "AUC", value = sprintf("%.2f", auc)),
    diag = run_diagnostics(diag_spec_glm(seed), ex)
  )
}

#' Typical value used to hold a predictor fixed: mean, or most common level.
typical_value_code <- function(d, col) {
  x <- d[[col]]
  if (is.numeric(x)) {
    sprintf("%s = mean(df_clean$%s)", r_name(col), r_name(col))
  } else {
    tab <- table(x)
    sprintf("%s = %s", r_name(col), r_str(names(tab)[which.max(tab)]))
  }
}

plot_code_sdm <- function(response, focal, others, d, subtitle) {
  f <- r_name(focal)
  nd_cols <- c(sprintf("%s = seq(min(df_clean$%s), max(df_clean$%s), length.out = 100)", f, f, f),
               vapply(others, function(o) typical_value_code(d, o), character(1)))
  code_block(
    "library(ggplot2)",
    sprintf("# Predicted occurrence along %s%s.", focal,
            if (length(others)) ", holding the other predictors at their average (or most common level)" else ""),
    sprintf("new_data <- data.frame(%s)", paste(nd_cols, collapse = ",\n                       ")),
    "pred <- predict(fit, newdata = new_data, type = \"link\", se.fit = TRUE)",
    "new_data$probability <- plogis(pred$fit)",
    "# 95% confidence ribbon, built on the logit scale so it stays between 0 and 1",
    "new_data$lower <- plogis(pred$fit - 1.96 * pred$se.fit)",
    "new_data$upper <- plogis(pred$fit + 1.96 * pred$se.fit)",
    sprintf("ggplot(new_data, aes(x = %s, y = probability)) +", f),
    sprintf("  geom_ribbon(aes(ymin = lower, ymax = upper), fill = \"%s\", alpha = 0.25) +", ECO_GREEN),
    sprintf("  geom_line(colour = \"%s\", linewidth = 1.2) +", ECO_BLUE),
    sprintf("  geom_jitter(data = df_clean, aes(x = %s, y = %s), height = 0.03, width = 0, alpha = 0.5, colour = \"grey30\") +   # observed 0/1",
            f, r_name(response)),
    "  scale_y_continuous(limits = c(-0.05, 1.05), breaks = seq(0, 1, 0.25)) +",
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = \"Probability of presence\") +",
            r_str(paste("Predicted occurrence of", response)), r_str(subtitle), r_str(focal)),
    ECO_THEME_CODE
  )
}

# ---- c) Abundance / zero-inflated count model -------------------------------------

#' Compare Poisson, negative binomial and zero-inflated NB for a count response.
run_count_model <- function(df, response, predictors, group_col = NULL) {
  if (is.null(response) || !response %in% names(df)) validation_error("Pick the count column.")
  require_pkg("MASS", "The abundance model")
  if (identical(group_col, "None") || identical(group_col, "")) group_col <- NULL
  if (!is.null(group_col)) require_pkg("glmmTMB", "The abundance model with a random effect")
  predictors <- setdiff(unique(predictors), c(response, group_col))
  if (length(predictors) == 0) validation_error("Pick at least one predictor that is different from the count column.")
  if (identical(group_col, response)) validation_error("The random-effect column must be different from the count column.")
  cols <- c(response, predictors, group_col)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  grouped <- !is.null(group_col)
  if (grouped) d <- prepare_random_effect(d, group_col, c(response, predictors))
  yv <- d[[response]]
  if (!is.numeric(yv) || any(yv < 0) || any(abs(yv - round(yv)) > 1e-8)) {
    validation_error(sprintf("'%s' must hold counts (whole numbers of 0 or more).", response))
  }
  if (pf$n <= length(predictors) + 2) validation_error("Too few complete rows for this many predictors.")
  if (length(unique(yv)) < 2) {
    validation_error(sprintf("'%s' has the same value in every complete row, so there is nothing to model.", response))
  }
  fac <- factor_columns(d, predictors)
  y <- r_name(response)
  fml_text <- paste(y, "~", paste(r_name(predictors), collapse = " + "))
  # With a random effect every candidate is a GLMM fitted by glmmTMB, with the same (1 | group) term.
  if (grouped) fml_text <- sprintf("%s + (1 | %s)", fml_text, r_name(group_col))
  use_zinb <- has_pkg("glmmTMB") && any(yv == 0)

  ex <- new_code_env(df)
  setup <- setup_code(cols, pf, fac)
  if (grouped) setup <- code_block(setup, random_effect_factor_code(group_col))
  run_code(ex, setup)
  # MASS::glm.nb() stops when the counts are no more spread out than a Poisson model expects
  # (its extra-spread parameter theta runs off to infinity), so only fit it where it works.
  # A negative binomial GLMM in glmmTMB is kept only when it converges properly.
  use_nb <- if (grouped) {
    nbf <- tryCatch(suppressWarnings(glmmTMB::glmmTMB(stats::as.formula(fml_text), family = glmmTMB::nbinom2, data = ex$df_clean)),
                    error = function(e) NULL)
    !is.null(nbf) && isTRUE(nbf$sdr$pdHess)
  } else {
    !is.null(tryCatch(suppressWarnings(MASS::glm.nb(stats::as.formula(fml_text), data = ex$df_clean)),
                      error = function(e) NULL))
  }
  nb_size <- if (grouped) "sigma(fit_nb)" else "fit_nb$theta"
  # The zero-inflated model is tried first here: glmmTMB's default optimiser often stops on it
  # (e.g. when the counts have no extra spread), and a second optimiser (BFGS) usually fixes that.
  # The script then shows that same setting. If neither works, it is left out and a row says why.
  zinb_try <- if (use_zinb) fit_glmmtmb_robust(stats::as.formula(fml_text), glmmTMB::nbinom2, ex$df_clean, ziformula = ~1)
  zinb_failed <- use_zinb && is.null(zinb_try)
  if (zinb_failed) use_zinb <- FALSE
  zinb_bfgs <- isTRUE(zinb_try$bfgs)
  pois_code <- code_block(
    "# ---- Step 2: fit the candidate count models ----",
    if (grouped) sprintf("# (1 | %s) = each %s gets its own baseline: repeated samples of one %s are not independent.",
                         r_name(group_col), group_col, group_col),
    "# Poisson: the variance equals the mean.",
    if (grouped) sprintf("fit_poisson <- glmmTMB::glmmTMB(%s, family = poisson(link = \"log\"), data = df_clean)", fml_text)
    else sprintf("fit_poisson <- glm(%s, family = poisson(link = \"log\"), data = df_clean)", fml_text)
  )
  nb_code <- code_block(
    if (use_nb) c(
      "# Negative binomial: the variance can exceed the mean (clumped organisms).",
      if (grouped) sprintf("fit_nb <- glmmTMB::glmmTMB(%s, family = glmmTMB::nbinom2, data = df_clean)", fml_text)
      else sprintf("fit_nb <- MASS::glm.nb(%s, data = df_clean)", fml_text)
    ) else c(
      sprintf("# Negative binomial skipped: %s could not be fitted because these counts are", if (grouped) "a negative binomial GLMM" else "MASS::glm.nb()"),
      "# no more variable than a Poisson model expects, so there is no extra spread to model."
    )
  )
  zinb_code <- if (use_zinb) {
    code_block(
      "# Zero-inflated negative binomial: an extra process creates 'structural' zeros (e.g. unsuitable habitat).",
      if (zinb_bfgs) c(
        sprintf("fit_zinb <- glmmTMB::glmmTMB(%s, ziformula = ~1, family = glmmTMB::nbinom2, data = df_clean,", fml_text),
        sprintf("  %s)   # second optimiser: the default one could not finish cleanly", ZI_BFGS_CONTROL_CODE)
      ) else sprintf("fit_zinb <- glmmTMB::glmmTMB(%s, ziformula = ~1, family = glmmTMB::nbinom2, data = df_clean)", fml_text)
    )
  } else if (zinb_failed) {
    code_block("# Zero-inflated negative binomial skipped: glmmTMB could not fit it to these counts,",
               "# not even with a second optimiser (usually there is no clear sign of extra zeros).")
  }
  diag_code <- code_block(
    "",
    "# ---- Step 3: dispersion and zero diagnostics ----",
    if (grouped) "phi <- sum(residuals(fit_poisson, type = \"pearson\")^2) / df.residual(fit_poisson)"
    else "phi <- deviance(fit_poisson) / df.residual(fit_poisson)",
    "phi   # above 1.5 = counts more variable than a Poisson model allows",
    sprintf("observed_zeros <- sum(df_clean$%s == 0)", y),
    "zeros_poisson <- sum(dpois(0, lambda = fitted(fit_poisson)))",
    if (use_nb) sprintf("zeros_nb <- sum(dnbinom(0, size = %s, mu = fitted(fit_nb)))", nb_size),
    if (use_zinb) c(
      "zi_prob <- predict(fit_zinb, type = \"zprob\")         # chance a sample is a structural zero",
      "mu_zinb <- predict(fit_zinb, type = \"conditional\")   # expected count where the species can occur",
      "theta_zinb <- sigma(fit_zinb)                        # negative binomial shape (dispersion)",
      "zeros_zinb <- sum(zi_prob + (1 - zi_prob) * dnbinom(0, size = theta_zinb, mu = mu_zinb))"
    ),
    sprintf("c(observed = observed_zeros, poisson = zeros_poisson%s%s)",
            if (use_nb) ", negative_binomial = zeros_nb" else "",
            if (use_zinb) ", zero_inflated_nb = zeros_zinb" else ""),
    "",
    "# ---- Step 4: compare the models (lower AIC = better; within 2 units = about equally good) ----",
    sprintf("model_aic <- AIC(fit_poisson%s%s)", if (use_nb) ", fit_nb" else "", if (use_zinb) ", fit_zinb" else ""),
    "model_aic"
  )
  fit_code <- code_block(pois_code, nb_code, zinb_code, diag_code)
  # Fit each candidate on its own so the convergence row reports only the chosen model's warnings,
  # not those of a candidate that lost (e.g. glm.nb when the counts have no extra spread).
  cand_warns <- list(fit_poisson = run_code(ex, pois_code), fit_nb = run_code(ex, nb_code),
                     fit_zinb = if (use_zinb) run_code(ex, zinb_code) else character(0))
  warns <- run_code(ex, diag_code)
  n <- nrow(ex$df_clean)

  aic_tab <- ex$model_aic
  # AIC() of a single model is a plain number, not a table.
  if (!is.data.frame(aic_tab)) {
    aic_tab <- data.frame(df = attr(stats::logLik(ex$fit_poisson), "df"), AIC = aic_tab, row.names = "fit_poisson")
  }
  # A model that did not converge (e.g. a zero-inflated fit with a bad Hessian) has AIC = NA: leave it out of the comparison.
  aic_tab <- aic_tab[!is.na(aic_tab$AIC), , drop = FALSE]
  models <- if (grouped) {
    c(fit_poisson = "Poisson GLMM (glmmTMB)", fit_nb = "Negative binomial GLMM (glmmTMB)",
      fit_zinb = "Zero-inflated negative binomial GLMM (glmmTMB)")[rownames(aic_tab)]
  } else {
    c(fit_poisson = "Poisson GLM", fit_nb = "Negative binomial GLM (MASS::glm.nb)",
      fit_zinb = "Zero-inflated negative binomial (glmmTMB)")[rownames(aic_tab)]
  }
  aic <- stats::setNames(aic_tab$AIC, rownames(aic_tab))
  # Lowest AIC wins, but a simpler model within 2 AIC units of the best is preferred.
  best <- names(which.min(aic))
  chosen_name <- names(aic)[which(aic <= min(aic) + 2)[1]]
  zeros <- c(fit_poisson = ex$zeros_poisson, fit_nb = if (use_nb) ex$zeros_nb else NA, fit_zinb = if (use_zinb) ex$zeros_zinb else NA)[names(aic)]

  choose_code <- code_block(
    "",
    sprintf("# ---- Step 5: chosen model: %s ----", models[[chosen_name]]),
    sprintf("fit <- %s   # %s", chosen_name,
            if (chosen_name == best) "lowest AIC" else sprintf("within 2 AIC units of %s, and simpler", best)),
    "summary(fit)",
    if (chosen_name == "fit_zinb" || grouped) "exp(glmmTMB::fixef(fit)$cond)   # rate ratios: multiplicative effect on the expected count"
    else "exp(coef(fit))   # rate ratios: multiplicative effect on the expected count",
    "sum(residuals(fit, type = \"pearson\")^2) / df.residual(fit)   # near 1 = the chosen model handles the spread"
  )
  warns <- c(warns, cand_warns[[chosen_name]], run_code(ex, choose_code))
  fit <- ex$fit
  resid_disp <- sum(stats::residuals(fit, type = "pearson")^2) / stats::df.residual(fit)

  if (chosen_name == "fit_zinb" || grouped) {
    tab <- glmmtmb_coef_table(fit, exp_label = "Rate_Ratio")
  } else {
    tab <- coef_table(summary(fit)$coefficients, exp_label = "Rate_Ratio")
  }

  obs0 <- ex$observed_zeros
  phi <- ex$phi
  ratio_p <- if (obs0 == 0) 0 else obs0 / max(ex$zeros_poisson, 1e-8)
  ratio_nb <- if (!use_nb || obs0 == 0) 0 else obs0 / max(ex$zeros_nb, 1e-8)
  rows <- rbind(
    sample_size_row(n, pf$n_dropped),
    assumption_row("Count response", sprintf("%s: whole numbers from %d to %d, mean %.1f", response, min(yv), max(yv), mean(yv)), NA, "Pass"),
    assumption_row(if (grouped) "Overdispersion of Poisson GLMM (Pearson chi2 / df)" else "Overdispersion of Poisson (deviance / df)",
                   sprintf("phi = %.2f (Poisson fails above 1.5)", phi), NA, if (phi > 1.5) "Fail" else "Pass"),
    assumption_row("Excess zeros vs Poisson", sprintf("observed %d vs predicted %.1f (ratio %.2f, limit 1.2)", obs0, ex$zeros_poisson, ratio_p), NA,
                   if (ratio_p > 1.2) "Fail" else "Pass"),
    if (use_nb) {
      assumption_row("Excess zeros vs negative binomial", sprintf("observed %d vs predicted %.1f (ratio %.2f, limit 1.2)", obs0, ex$zeros_nb, ratio_nb), NA,
                     if (ratio_nb > 1.2) "Fail" else "Pass")
    } else {
      assumption_row("Negative binomial model", sprintf("Not fitted: the counts are no more variable than a Poisson model expects, so %s cannot estimate extra spread",
                                                        if (grouped) "a negative binomial GLMM" else "MASS::glm.nb()"),
                     NA, if (phi > 1.5) "Warning" else "Pass")
    }
  )
  if (zinb_failed) {
    # Only a problem when the best simpler model still under-predicts the zeros.
    excess_left <- if (use_nb) ratio_nb > 1.2 else ratio_p > 1.2
    rows <- rbind(rows, assumption_row("Zero-inflated model",
                                       paste("Not fitted: glmmTMB could not fit it to these counts, even with a second optimiser;",
                                             if (excess_left) "the extra zeros are not modelled, so treat the results with caution"
                                             else "the other models already predict the zeros well, so nothing is lost"),
                                       NA, if (excess_left) "Warning" else "Pass"))
  } else if (!use_zinb) {
    rows <- rbind(rows, assumption_row("Zero-inflated model",
                                       if (!any(yv == 0)) "Not fitted: there are no zeros in the data" else "Not fitted: install the 'glmmTMB' package to compare it",
                                       NA, if (!any(yv == 0)) "Pass" else "Warning"))
  }
  rows <- rbind(rows,
    assumption_row("Chosen model: residual dispersion", sprintf("Pearson chi2 / df = %.2f (warn above 1.5)", resid_disp), NA,
                   if (resid_disp > 1.5) "Warning" else "Pass"),
    if (grouped) rbind(re_groups_row(ex$df_clean, group_col), re_variance_row(fit, group_col, " (log scale)")),
    warnings_row(if (grouped) glmmtmb_warnings(fit, warns) else warns)
  )

  cmp <- data.frame(Model = unname(models), Parameters = aic_tab$df, AIC = round(aic, 2),
                    Delta_AIC = round(aic - min(aic), 2), Predicted_Zeros = round(unname(zeros), 1),
                    Chosen = ifelse(names(aic) == chosen_name, "Yes", ""), stringsAsFactors = FALSE)
  cmp <- rbind(cmp, data.frame(Model = "Observed data", Parameters = NA, AIC = NA, Delta_AIC = NA,
                               Predicted_Zeros = obs0, Chosen = "", stringsAsFactors = FALSE))
  rownames(cmp) <- NULL

  max_count <- min(max(yv), 30)
  subtitle <- sprintf("Grey bars: observed counts. Lines: expected from each model.\nn = %d%s", n,
                      if (max(yv) > 30) "; counts above 30 not shown" else "")
  plot_code <- plot_code_counts(y, response, max_count, use_zinb, subtitle, use_nb, nb_size)
  plot_obj <- run_plot_code(ex, plot_code)

  chosen_label <- models[[chosen_name]]
  why <- sprintf("'%s' is a count, so Poisson%s models were fitted and compared. The Poisson model %s and predicted %.1f zeros against %d observed.",
                 response,
                 if (use_nb && use_zinb) ", negative binomial and zero-inflated negative binomial"
                 else if (use_nb) " and negative binomial"
                 else if (use_zinb) " and zero-inflated negative binomial"
                 else " (the negative binomial could not be fitted because the counts show no extra spread)",
                 if (phi > 1.5) sprintf("was overdispersed (phi = %.2f), meaning the counts are clumped", phi) else sprintf("was not overdispersed (phi = %.2f)", phi),
                 ex$zeros_poisson, obs0)
  why <- paste(why, sprintf("The %s had %s, so it was chosen.", chosen_label,
                            if (chosen_name == best) sprintf("the lowest AIC (%.1f)", aic[[chosen_name]]) else sprintf("an AIC within 2 units of the best model and is simpler")),
               if (grouped) re_rationale(group_col, nlevels(ex$df_clean[[group_col]])),
               interpret_term(tab, response, "log"))

  eco_result(
    title = sprintf("Abundance model%s: %s", if (grouped) " with a random effect" else "", fml_text),
    selected_method = chosen_label,
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== Abundance / count model comparison ====", "", setup, "", fit_code, choose_code, "",
                        "# ---- Plot: observed vs predicted counts ----", plot_code),
    method_key = paste0(if (grouped) "glmm_" else "", sub("^fit_", "", chosen_name)), n_used = n, n_dropped = pf$n_dropped,
    extra_table = cmp, extra_table_title = "Model comparison (AIC and predicted zeros)",
    headline = list(label = "Zeros: observed vs chosen model", value = sprintf("%d vs %.0f", obs0, zeros[[chosen_name]])),
    diag = run_diagnostics(diag_spec_glm(ECO_SEED), ex)
  )
}

plot_code_counts <- function(y, response, max_count, use_zinb, subtitle, use_nb = TRUE, nb_size = "fit_nb$theta") {
  code_block(
    "library(ggplot2)",
    "# How many samples had each count value, observed vs expected under each model?",
    sprintf("count_values <- 0:%d", max_count),
    sprintf("observed_freq <- sapply(count_values, function(k) sum(df_clean$%s == k))", y),
    "expected_poisson <- sapply(count_values, function(k) sum(dpois(k, lambda = fitted(fit_poisson))))",
    if (use_nb) sprintf("expected_nb <- sapply(count_values, function(k) sum(dnbinom(k, size = %s, mu = fitted(fit_nb))))", nb_size),
    if (use_zinb) "expected_zinb <- sapply(count_values, function(k) sum((k == 0) * zi_prob + (1 - zi_prob) * dnbinom(k, size = theta_zinb, mu = mu_zinb)))",
    "expected <- rbind(",
    sprintf("  data.frame(count = count_values, frequency = expected_poisson, model = \"Poisson\")%s", if (use_nb || use_zinb) "," else ""),
    if (use_nb) sprintf("  data.frame(count = count_values, frequency = expected_nb, model = \"Negative binomial\")%s", if (use_zinb) "," else ""),
    if (use_zinb) "  data.frame(count = count_values, frequency = expected_zinb, model = \"Zero-inflated NB\")",
    ")",
    "ggplot() +",
    "  geom_col(data = data.frame(count = count_values, frequency = observed_freq),",
    "           aes(x = count, y = frequency), fill = \"grey80\") +",
    "  geom_line(data = expected, aes(x = count, y = frequency, colour = model, linetype = model), linewidth = 1) +",
    "  geom_point(data = expected, aes(x = count, y = frequency, colour = model, shape = model), size = 1.8) +",
    sprintf("  scale_colour_manual(values = c(\"Poisson\" = \"%s\", \"Negative binomial\" = \"%s\", \"Zero-inflated NB\" = \"%s\")) +   # colour-blind-safe colours",
            OI_VERMILLION, OI_BLUE, OI_GREEN),
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = \"Number of samples\", colour = \"Model\", linetype = \"Model\", shape = \"Model\") +",
            r_str(paste("Observed vs predicted counts of", response)), r_str(subtitle), r_str(paste(response, "(count value)"))),
    ECO_THEME_CODE
  )
}

# ---- d) Population dynamics ODE -------------------------------------------------

r_squared <- function(obs, pred) 1 - sum((obs - pred)^2) / sum((obs - mean(obs))^2)

#' Logistic growth (1 population) or Lotka-Volterra predator-prey (2 populations),
#' simulated with deSolve::ode and fitted by least squares with optim().
run_population_ode <- function(df, time_col, pop_cols) {
  require_pkg("deSolve", "The population dynamics model")
  pop_cols <- unique(pop_cols[!vapply(pop_cols, is.null, logical(1))])
  if (is.null(time_col) || !time_col %in% names(df)) validation_error("Pick the time column.")
  pop_cols <- setdiff(pop_cols, time_col)
  if (length(pop_cols) < 1 || length(pop_cols) > 2) validation_error("Pick one population (logistic growth) or two (prey first, then predator).")
  cols <- c(time_col, pop_cols)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  for (cl in cols) if (!is.numeric(d[[cl]])) validation_error(sprintf("'%s' must be numeric.", cl))
  if (is.unsorted(d[[time_col]], strictly = TRUE)) {
    validation_error(sprintf("'%s' must increase from row to row with no repeated times. Sort the data by time first.", time_col))
  }
  for (cl in pop_cols) if (any(d[[cl]] <= 0)) validation_error(sprintf("Population sizes must be above 0, but '%s' has zeros or negative values.", cl))
  min_n <- if (length(pop_cols) == 1) 6 else 10
  if (pf$n < min_n) validation_error(sprintf("At least %d time points are needed to fit this model; there are %d.", min_n, pf$n))

  if (length(pop_cols) == 1) ode_logistic(df, d, pf, time_col, pop_cols) else ode_lotka_volterra(df, d, pf, time_col, pop_cols)
}

ode_rows <- function(pf, time_col, n_par, fit, fit_stats) {
  rows <- rbind(
    sample_size_row(pf$n, pf$n_dropped),
    assumption_row("Time column", sprintf("'%s' increases with no repeats", time_col), NA, "Pass"),
    assumption_row("Time points per parameter", sprintf("%d points / %d parameters = %.1f (Pass at 5 or more)", pf$n, n_par, pf$n / n_par),
                   NA, if (pf$n / n_par >= 5) "Pass" else "Warning"),
    assumption_row("Optimiser convergence", if (fit$convergence == 0) "optim() converged (code 0)" else sprintf("optim() stopped early (code %d)", fit$convergence),
                   NA, if (fit$convergence == 0) "Pass" else "Warning")
  )
  for (i in seq_len(nrow(fit_stats))) {
    rows <- rbind(rows,
      assumption_row(sprintf("Fit to data: %s", fit_stats$Population[i]), sprintf("R-squared = %.2f (Pass at 0.5 or more)", fit_stats$R_Squared[i]), NA,
                     if (fit_stats$R_Squared[i] >= 0.5) "Pass" else "Warning"),
      assumption_row(sprintf("Residual pattern: %s", fit_stats$Population[i]),
                     sprintf("lag-1 autocorrelation = %.2f (warn above 0.5: the model misses a systematic trend)", fit_stats$Lag1_Autocorrelation[i]),
                     NA, if (abs(fit_stats$Lag1_Autocorrelation[i]) <= 0.5) "Pass" else "Warning"))
  }
  rows
}

fit_quality_table <- function(names, observed, predicted) {
  data.frame(
    Population = names,
    R_Squared = round(vapply(seq_along(names), function(i) r_squared(observed[[i]], predicted[[i]]), numeric(1)), 3),
    RMSE = round(vapply(seq_along(names), function(i) sqrt(mean((observed[[i]] - predicted[[i]])^2)), numeric(1)), 3),
    Lag1_Autocorrelation = round(vapply(seq_along(names), function(i) {
      stats::acf(observed[[i]] - predicted[[i]], plot = FALSE, lag.max = 1)$acf[2]
    }, numeric(1)), 3),
    stringsAsFactors = FALSE
  )
}

ode_logistic <- function(df, d, pf, time_col, pop) {
  ex <- new_code_env(df)
  setup <- setup_code(c(time_col, pop), pf)
  model_code <- code_block(
    "# ---- Step 2: the logistic growth model ----",
    "#   dN/dt = r * N * (1 - N / K)",
    "#   r = intrinsic growth rate per time unit, K = carrying capacity",
    "logistic_model <- function(time, state, parms) {",
    "  N <- state[[\"N\"]]",
    "  dN <- parms[[\"r\"]] * N * (1 - N / parms[[\"K\"]])",
    "  list(dN)",
    "}",
    "",
    sprintf("times <- df_clean$%s", r_name(time_col)),
    sprintf("observed <- df_clean$%s", r_name(pop)),
    "",
    "# Run the model for a set of parameters. They are kept on the log scale",
    "# while fitting so they can never become negative.",
    "simulate_logistic <- function(log_parms) {",
    "  p <- exp(log_parms)",
    "  out <- deSolve::ode(y = c(N = p[[\"N0\"]]), times = times, func = logistic_model,",
    "                      parms = c(r = p[[\"r\"]], K = p[[\"K\"]]))",
    "  out[, \"N\"]",
    "}",
    "",
    "# Mismatch between model and data: the sum of squared differences.",
    "sse_logistic <- function(log_parms) {",
    "  predicted <- suppressWarnings(simulate_logistic(log_parms))",
    "  if (length(predicted) != length(times) || any(!is.finite(predicted))) return(1e10)",
    "  sum((observed - predicted)^2)",
    "}"
  )
  run_code(ex, setup)
  run_code(ex, model_code)

  # Starting guesses: N0 = first value, K just above the largest value, and the
  # growth rate with the smallest error on a grid spanning the observed time.
  obs <- d[[pop]]
  span <- diff(range(d[[time_col]]))
  r_grid <- c(0.5, 1, 2, 4, 8, 16, 32, 64) / span
  k0 <- max(obs) * 1.05
  sse <- vapply(r_grid, function(r) ex$sse_logistic(log(c(r = r, K = k0, N0 = obs[1]))), numeric(1))
  r0 <- r_grid[which.min(sse)]

  fit_code <- code_block(
    "# ---- Step 3: fit r, K and the starting size N0 by least squares ----",
    sprintf("# Starting guesses: N0 = first observation, K = just above the largest value, r = %s (best of a quick grid).", num_lit(r0)),
    sprintf("start <- log(c(r = %s, K = %s, N0 = %s))", num_lit(r0), num_lit(k0), num_lit(obs[1])),
    "fit <- optim(start, sse_logistic, control = list(maxit = 2000))",
    "fit$convergence   # 0 = the optimiser converged",
    "estimates <- exp(fit$par)",
    "round(estimates, 4)",
    "predicted <- simulate_logistic(fit$par)",
    "1 - sum((observed - predicted)^2) / sum((observed - mean(observed))^2)   # R-squared: share of variation the model reproduces",
    "acf(observed - predicted, plot = FALSE, lag.max = 1)$acf[2]   # residual autocorrelation: near 0 is good"
  )
  warns <- run_code(ex, fit_code)
  fit <- ex$fit
  est <- ex$estimates

  fit_stats <- fit_quality_table(pop, list(obs), list(ex$predicted))
  rows <- rbind(ode_rows(pf, time_col, 3, fit, fit_stats), warnings_row(warns))
  tab <- data.frame(
    Parameter = c("r", "K", "N0", "Doubling time (early growth)"),
    Estimate = round(c(est[["r"]], est[["K"]], est[["N0"]], log(2) / est[["r"]]), 4),
    Meaning = c("Intrinsic growth rate per time unit", "Carrying capacity: the size the population levels off at",
                sprintf("Population size at %s = %s", time_col, num_lit(d[[time_col]][1])),
                "Time for a small population to double (ln 2 / r)"),
    stringsAsFactors = FALSE
  )

  subtitle <- sprintf("Logistic growth: r = %.3f, K = %.1f, R-squared = %.2f", est[["r"]], est[["K"]], fit_stats$R_Squared)
  plot_code <- code_block(
    "library(ggplot2)",
    "# Simulate the fitted model on a fine time grid for a smooth curve.",
    "best <- exp(fit$par)",
    "trajectory <- as.data.frame(deSolve::ode(y = c(N = best[[\"N0\"]]),",
    "                                         times = seq(min(times), max(times), length.out = 300),",
    "                                         func = logistic_model, parms = c(r = best[[\"r\"]], K = best[[\"K\"]])))",
    sprintf("ggplot(df_clean, aes(x = %s, y = %s)) +", r_name(time_col), r_name(pop)),
    sprintf("  geom_hline(yintercept = best[[\"K\"]], linetype = \"dashed\", colour = \"grey50\") +   # carrying capacity K"),
    sprintf("  geom_line(data = trajectory, aes(x = time, y = N), colour = \"%s\", linewidth = 1.2) +   # fitted model", ECO_BLUE),
    sprintf("  geom_point(colour = \"%s\", size = 2.5, alpha = 0.8) +   # observed data", ECO_GREEN),
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +", r_str(paste("Logistic growth of", pop)), r_str(subtitle),
            r_str(time_col), r_str(pop)),
    ECO_THEME_CODE
  )
  plot_obj <- run_plot_code(ex, plot_code)

  why <- sprintf("One population was measured through time, so a logistic growth model (dN/dt = rN(1 - N/K)) was simulated with deSolve::ode and its parameters fitted by least squares. The population grows at r = %.3f per time unit when small and levels off near K = %.1f. The model reproduces %.0f%% of the variation in %s%s.",
                 est[["r"]], est[["K"]], 100 * max(0, fit_stats$R_Squared), pop,
                 if (fit_stats$R_Squared < 0.5) "; that is a poor fit, so the population may be cycling or declining rather than levelling off" else "")

  eco_result(
    title = sprintf("Population dynamics (logistic growth): %s over %s", pop, time_col),
    selected_method = "Logistic growth ODE (deSolve)",
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== Population dynamics: logistic growth (deSolve) ====", "", setup, "", model_code, "", fit_code, "",
                        "# ---- Plot: observed points and the fitted trajectory ----", plot_code),
    method_key = "logistic", n_used = pf$n, n_dropped = pf$n_dropped,
    extra_table = fit_stats, extra_table_title = "How well the model fits the data",
    headline = list(label = "R-squared", value = sprintf("%.2f", fit_stats$R_Squared)),
    diag = run_diagnostics(diag_spec_ode(), ex)
  )
}

ode_lotka_volterra <- function(df, d, pf, time_col, pops) {
  prey_col <- pops[1]
  pred_col <- pops[2]
  ex <- new_code_env(df)
  setup <- setup_code(c(time_col, pops), pf)
  model_code <- code_block(
    "# ---- Step 2: the Lotka-Volterra predator-prey model ----",
    "#   d(prey)/dt     = alpha * prey - beta * prey * predator",
    "#   d(predator)/dt = delta * prey * predator - gamma * predator",
    "#   alpha = prey growth rate, beta = attack rate,",
    "#   delta = conversion of eaten prey into new predators, gamma = predator death rate",
    "lv_model <- function(time, state, parms) {",
    "  prey <- state[[\"prey\"]]",
    "  predator <- state[[\"predator\"]]",
    "  d_prey <- parms[[\"alpha\"]] * prey - parms[[\"beta\"]] * prey * predator",
    "  d_predator <- parms[[\"delta\"]] * prey * predator - parms[[\"gamma\"]] * predator",
    "  list(c(d_prey, d_predator))",
    "}",
    "",
    sprintf("times <- df_clean$%s", r_name(time_col)),
    sprintf("observed_prey <- df_clean$%s", r_name(prey_col)),
    sprintf("observed_predator <- df_clean$%s", r_name(pred_col)),
    "",
    "# Run the model for a set of parameters. They are kept on the log scale",
    "# while fitting so they can never become negative.",
    "simulate_lv <- function(log_parms) {",
    "  p <- exp(log_parms)",
    "  out <- deSolve::ode(y = c(prey = p[[\"prey0\"]], predator = p[[\"predator0\"]]), times = times,",
    "                      func = lv_model, parms = p[c(\"alpha\", \"beta\", \"delta\", \"gamma\")])",
    "  out[, c(\"prey\", \"predator\"), drop = FALSE]",
    "}",
    "",
    "# Mismatch between model and data: squared differences on the log scale,",
    "# so prey and predators count equally even when their numbers differ a lot.",
    "sse_lv <- function(log_parms) {",
    "  predicted <- suppressWarnings(simulate_lv(log_parms))",
    "  if (nrow(predicted) != length(times) || any(!is.finite(predicted)) || any(predicted <= 0)) return(1e10)",
    "  sum((log(observed_prey) - log(predicted[, \"prey\"]))^2) +",
    "    sum((log(observed_predator) - log(predicted[, \"predator\"]))^2)",
    "}"
  )
  run_code(ex, setup)
  run_code(ex, model_code)

  # Starting guesses: the model's equilibrium (gamma/delta prey, alpha/beta
  # predators) is placed at the average densities, and the cycle length
  # 2*pi/sqrt(alpha*gamma) is picked from a grid by the smallest error.
  prey <- d[[prey_col]]
  pred <- d[[pred_col]]
  span <- diff(range(d[[time_col]]))
  n_star <- mean(prey)
  p_star <- mean(pred)
  grid <- expand.grid(period = span / c(1, 1.5, 2, 2.5, 3, 3.5, 4, 5, 6, 8), ratio = c(0.5, 1, 2))
  starts <- lapply(seq_len(nrow(grid)), function(i) {
    omega <- 2 * pi / grid$period[i]
    alpha <- omega * sqrt(grid$ratio[i])
    gamma <- omega / sqrt(grid$ratio[i])
    c(alpha = alpha, beta = alpha / p_star, delta = gamma / n_star, gamma = gamma, prey0 = prey[1], predator0 = pred[1])
  })
  sse <- vapply(starts, function(s) ex$sse_lv(log(s)), numeric(1))
  s0 <- starts[[which.min(sse)]]
  period0 <- grid$period[which.min(sse)]

  fit_code <- code_block(
    "# ---- Step 3: fit the six parameters by least squares ----",
    sprintf("# Starting guesses: equilibrium at the average densities (prey %.1f, predator %.1f) and a cycle of",
            n_star, p_star),
    sprintf("# about %.1f time units, the best of a quick grid search; prey0 and predator0 = first observations.", period0),
    sprintf("start <- log(c(alpha = %s, beta = %s, delta = %s, gamma = %s,", num_lit(s0[["alpha"]]), num_lit(s0[["beta"]]),
            num_lit(s0[["delta"]]), num_lit(s0[["gamma"]])),
    sprintf("               prey0 = %s, predator0 = %s))", num_lit(s0[["prey0"]]), num_lit(s0[["predator0"]])),
    "fit <- optim(start, sse_lv, control = list(maxit = 3000))",
    "fit$convergence   # 0 = the optimiser converged",
    "estimates <- exp(fit$par)",
    "round(estimates, 4)",
    "predicted <- simulate_lv(fit$par)",
    "# R-squared: share of variation the model reproduces, for each species",
    "1 - sum((observed_prey - predicted[, \"prey\"])^2) / sum((observed_prey - mean(observed_prey))^2)",
    "1 - sum((observed_predator - predicted[, \"predator\"])^2) / sum((observed_predator - mean(observed_predator))^2)",
    "# Residual autocorrelation: near 0 is good",
    "acf(observed_prey - predicted[, \"prey\"], plot = FALSE, lag.max = 1)$acf[2]",
    "acf(observed_predator - predicted[, \"predator\"], plot = FALSE, lag.max = 1)$acf[2]"
  )
  warns <- run_code(ex, fit_code)
  fit <- ex$fit
  est <- ex$estimates
  pr <- ex$predicted

  fit_stats <- fit_quality_table(c(prey_col, pred_col), list(prey, pred), list(pr[, "prey"], pr[, "predator"]))
  rows <- rbind(ode_rows(pf, time_col, 6, fit, fit_stats), warnings_row(warns))
  period <- 2 * pi / sqrt(est[["alpha"]] * est[["gamma"]])
  tab <- data.frame(
    Parameter = c("alpha", "beta", "delta", "gamma", "prey0", "predator0",
                  "Prey equilibrium (gamma / delta)", "Predator equilibrium (alpha / beta)", "Cycle length (2 pi / sqrt(alpha gamma))"),
    Estimate = round(c(est[["alpha"]], est[["beta"]], est[["delta"]], est[["gamma"]], est[["prey0"]], est[["predator0"]],
                       est[["gamma"]] / est[["delta"]], est[["alpha"]] / est[["beta"]], period), 4),
    Meaning = c("Prey growth rate per time unit without predators", "Attack rate: prey eaten per predator per prey per time unit",
                "Conversion: new predators per prey eaten", "Predator death rate per time unit without prey",
                sprintf("Fitted %s at the first time point", prey_col), sprintf("Fitted %s at the first time point", pred_col),
                "Prey density the cycles revolve around", "Predator density the cycles revolve around",
                "Approximate time between population peaks"),
    stringsAsFactors = FALSE
  )

  subtitle <- sprintf("Lotka-Volterra: cycle about %.1f time units; R-squared prey %.2f, predator %.2f",
                      period, fit_stats$R_Squared[1], fit_stats$R_Squared[2])
  plot_code <- code_block(
    "library(ggplot2)",
    "# Simulate the fitted model on a fine time grid for smooth curves.",
    "best <- exp(fit$par)",
    "trajectory <- as.data.frame(deSolve::ode(y = c(prey = best[[\"prey0\"]], predator = best[[\"predator0\"]]),",
    "                                         times = seq(min(times), max(times), length.out = 300),",
    "                                         func = lv_model, parms = best[c(\"alpha\", \"beta\", \"delta\", \"gamma\")]))",
    "simulated <- rbind(",
    sprintf("  data.frame(time = trajectory$time, density = trajectory$prey, population = %s),", r_str(prey_col)),
    sprintf("  data.frame(time = trajectory$time, density = trajectory$predator, population = %s)", r_str(pred_col)),
    ")",
    "observed <- rbind(",
    sprintf("  data.frame(time = times, density = observed_prey, population = %s),", r_str(prey_col)),
    sprintf("  data.frame(time = times, density = observed_predator, population = %s)", r_str(pred_col)),
    ")",
    "ggplot() +",
    "  geom_line(data = simulated, aes(x = time, y = density, colour = population, linetype = population), linewidth = 1.1) +   # fitted model",
    "  geom_point(data = observed, aes(x = time, y = density, colour = population, shape = population), size = 2.2, alpha = 0.7) +   # observed data",
    sprintf("  scale_colour_manual(values = c(%s = \"%s\", %s = \"%s\")) +   # colour-blind-safe pair", r_str(prey_col), OI_BLUE, r_str(pred_col), OI_VERMILLION),
    sprintf("  labs(title = \"Predator-prey dynamics (Lotka-Volterra)\", subtitle = %s, x = %s, y = \"Density\", colour = NULL, linetype = NULL, shape = NULL) +",
            r_str(subtitle), r_str(time_col)),
    paste0(ECO_THEME_CODE, " +"),
    "  theme(legend.position = \"top\")"
  )
  plot_obj <- run_plot_code(ex, plot_code)

  why <- sprintf("Two populations were measured through time, so a Lotka-Volterra predator-prey model was simulated with deSolve::ode, treating '%s' as prey and '%s' as predator, and its six parameters were fitted by least squares. The fitted cycles revolve around %.1f prey and %.1f predators and repeat about every %.1f time units; predator peaks lag behind prey peaks because predators need prey to reproduce.",
                 prey_col, pred_col, est[["gamma"]] / est[["delta"]], est[["alpha"]] / est[["beta"]], period)
  why <- paste(why, sprintf("The model reproduces %.0f%% of the variation in prey and %.0f%% in predators%s.",
                            100 * max(0, fit_stats$R_Squared[1]), 100 * max(0, fit_stats$R_Squared[2]),
                            if (min(fit_stats$R_Squared) < 0.5) "; a weak fit suggests other factors (resources, weather) also matter" else ""))

  eco_result(
    title = sprintf("Population dynamics (Lotka-Volterra): %s and %s over %s", prey_col, pred_col, time_col),
    selected_method = "Lotka-Volterra predator-prey ODE (deSolve)",
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== Population dynamics: Lotka-Volterra predator-prey (deSolve) ====", "", setup, "", model_code, "",
                        fit_code, "", "# ---- Plot: observed points and the fitted trajectories ----", plot_code),
    method_key = "lotka_volterra", n_used = pf$n, n_dropped = pf$n_dropped,
    extra_table = fit_stats, extra_table_title = "How well the model fits the data",
    headline = list(label = "Mean R-squared", value = sprintf("%.2f", mean(fit_stats$R_Squared))),
    diag = run_diagnostics(diag_spec_ode(c(prey_col, pred_col)), ex)
  )
}

# ---- e) Simple linear model -------------------------------------------------------

#' Ordinary least-squares linear model: the baseline every ecological model is
#' compared against. It runs on any numeric response, and its diagnostics say
#' plainly when the response type or residuals break its assumptions.
run_linear_model <- function(df, response, predictors) {
  if (is.null(response) || !response %in% names(df)) validation_error("Pick the response column.")
  predictors <- setdiff(unique(predictors), response)
  if (length(predictors) == 0) validation_error("Pick at least one predictor that is different from the response.")
  cols <- c(response, predictors)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  if (!is.numeric(d[[response]])) {
    validation_error(sprintf("'%s' is text; a linear model needs a numeric response.", response))
  }
  if (length(unique(d[[response]])) < 2) validation_error(sprintf("'%s' has the same value in every row, so there is nothing to model.", response))
  if (pf$n <= length(predictors) + 2) validation_error("Too few complete rows for this many predictors.")
  # Text predictors add a coefficient per category; a saturated fit leaves residuals of 0.
  n_coef <- n_model_coefficients(d, predictors)
  if (pf$n <= n_coef + 1) validation_error(sprintf(too_many_coefficients_msg, pf$n, n_coef))
  fac <- factor_columns(d, predictors)
  y_type <- tag_response(d[[response]])
  y <- r_name(response)
  fml_text <- paste(y, "~", paste(r_name(predictors), collapse = " + "))
  n <- pf$n
  use_bp <- has_pkg("lmtest")
  use_vif <- length(predictors) >= 2 && has_pkg("car")

  ex <- new_code_env(df)
  setup <- setup_code(cols, pf, fac)
  fit_code <- code_block(
    "# ---- Step 2: fit a simple linear model (a straight-line relationship) ----",
    sprintf("fit <- lm(%s, data = df_clean)", fml_text),
    "summary(fit)     # estimates, p-values and R-squared",
    "confint(fit)     # 95% confidence intervals for each coefficient",
    "",
    "# ---- Step 3: check the assumptions of a linear model ----",
    normality_code("residuals(fit)", n),
    if (use_bp) "lmtest::bptest(fit)   # p >= 0.05 means the spread of residuals is constant",
    if (use_vif) vif_code("fit", "above 5 = predictors overlap strongly"),
    OUTLIER_FUNCTION_CODE,
    "count_extreme_outliers(residuals(fit))   # residuals more than 3 x IQR beyond the quartiles",
    if (y_type %in% c("Count", "Binary")) {
      sprintf("range(fitted(fit))   # %s", if (y_type == "Count") "a count can never be below 0" else "a 0/1 response must stay between 0 and 1")
    }
  )
  run_code(ex, setup)
  warns <- run_code(ex, fit_code)
  fit <- ex$fit
  sm <- summary(fit)

  rn <- normality_test(stats::residuals(fit))
  fails <- character(0)
  type_row <- switch(y_type,
    Continuous = assumption_row("Response type", sprintf("%s is continuous", response), NA, "Pass"),
    Count = assumption_row("Response type", sprintf("%s holds whole-number counts: a straight line ignores that counts cannot be negative and grow more variable with the mean; the abundance model (Poisson / NB) is built for counts", response), NA, "Warning"),
    Binary = assumption_row("Response type", sprintf("%s has only two values: a straight line predicts 'probabilities' outside 0-1; the species distribution model (binomial GLM) is built for 0/1 data", response), NA, "Fail")
  )
  if (y_type != "Continuous") fails <- c(fails, "response type")
  rows <- rbind(sample_size_row(n, pf$n_dropped), type_row,
                assumption_row("Normality of residuals", rn$metric, rn$p_value, if (rn$pass) "Pass" else "Fail"))
  if (!rn$pass) fails <- c(fails, "normality of residuals")
  if (use_bp) {
    bp <- lmtest::bptest(fit)
    rows <- rbind(rows, assumption_row("Equal residual variance (Breusch-Pagan)", sprintf("BP = %.2f", bp$statistic),
                                       bp$p.value, if (bp$p.value >= 0.05) "Pass" else "Fail"))
    if (bp$p.value < 0.05) fails <- c(fails, "equal variance")
  } else {
    rows <- rbind(rows, assumption_row("Equal residual variance", "Package 'lmtest' not installed: not checked", NA, "Warning"))
  }
  if (use_vif) {
    rows <- rbind(rows, vif_row(fit))
  }
  n_out <- count_extreme_outliers(stats::residuals(fit))
  rows <- rbind(rows, assumption_row("Extreme outliers (residuals)", sprintf("%d residual(s) beyond 3 x IQR", n_out), NA,
                                     if (n_out == 0) "Pass" else "Warning"))
  if (y_type %in% c("Count", "Binary")) {
    fr <- range(stats::fitted(fit))
    bad <- if (y_type == "Count") fr[1] < 0 else (fr[1] < 0 || fr[2] > 1)
    rows <- rbind(rows, assumption_row("Impossible predictions", sprintf("fitted values range from %.2f to %.2f", fr[1], fr[2]), NA,
                                       if (bad) "Fail" else "Pass"))
    if (bad) fails <- c(fails, "impossible predictions")
  }
  rows <- rbind(rows, warnings_row(warns))

  tab <- coef_table(sm$coefficients)
  fstat <- sm$fstatistic
  f_p <- if (is.null(fstat)) NA_real_ else stats::pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
  fit_tab <- data.frame(
    Measure = c("R-squared", "Adjusted R-squared", "Residual standard error", "F statistic", "P_Value (model)", "Observations"),
    Value = c(fmt_num(sm$r.squared, 3), fmt_num(sm$adj.r.squared, 3), fmt_num(sm$sigma, 3),
              if (is.null(fstat)) "NA" else fmt_num(unname(fstat[1]), 2), fmt_p(f_p), as.character(n)),
    stringsAsFactors = FALSE
  )

  x_is_numeric <- length(predictors) == 1 && is.numeric(d[[predictors]])
  subtitle <- sprintf("Linear model, n = %d, R-squared = %.2f", n, sm$r.squared)
  plot_code <- plot_code_regression(response, predictors, "ols", subtitle, x_is_numeric)
  plot_obj <- run_plot_code(ex, plot_code)

  why <- sprintf("A simple linear model fits a straight-line relationship between '%s' and %s by least squares. It is the baseline of ecological modelling: easy to read, but it assumes a continuous response whose residuals are normal with constant spread. The model explains %.0f%% of the variation in %s (R-squared = %.2f%s).",
                 response, paste0("'", predictors, "'", collapse = " and "), 100 * sm$r.squared, response, sm$r.squared,
                 if (is.na(f_p)) "" else paste0(", ", p_phrase(f_p)))
  why <- paste(why, interpret_term(tab, response, "identity"))
  if (length(fails)) {
    alt <- if (y_type == "Count") "the abundance model (Poisson / negative binomial) on this tab" else if (y_type == "Binary") "the species distribution model (binomial GLM) on this tab" else "Regression on the Statistical Tests tab, which switches to a robust or GLM method when these checks fail"
    why <- paste(why, sprintf("Caution: these assumptions failed (%s), so p-values and confidence intervals may be misleading. Better choice: %s.",
                              paste(fails, collapse = ", "), alt))
  }

  eco_result(
    title = sprintf("Linear model: %s", fml_text),
    selected_method = "Simple linear model (lm, least squares)",
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = tab,
    plot_obj = plot_obj,
    r_code = code_block("# ==== Simple linear model (lm) ====", "", setup, "", fit_code, "", "# ---- Plot ----",
                        "library(ggplot2)", plot_code),
    method_key = "lm", n_used = n, n_dropped = pf$n_dropped,
    extra_table = fit_tab, extra_table_title = "Overall model fit",
    headline = list(label = "R-squared", value = sprintf("%.2f", sm$r.squared)),
    diag = run_diagnostics(diag_spec_residuals(), ex)
  )
}
# ---- f) Smooth (nonlinear) response: GAM / GAMM -----------------------------------

#' Generalized additive model (mgcv::gam): numeric predictors with enough distinct
#' values get a smooth curve s(x); the curvature (edf) is estimated from the data,
#' so a straight line is just the special case edf = 1. With `group_col`, a random
#' intercept s(group, bs = "re") is added, which makes it a GAMM.
#' The family follows the response: 0/1 -> binomial, counts -> negative binomial,
#' otherwise Gaussian.
run_gam_model <- function(df, response, predictors, group_col = NULL) {
  require_pkg("mgcv", "The GAM")
  if (is.null(response) || !response %in% names(df)) validation_error("Pick the response column.")
  if (identical(group_col, "None") || identical(group_col, "")) group_col <- NULL
  predictors <- setdiff(unique(predictors), c(response, group_col))
  if (length(predictors) == 0) validation_error("Pick at least one predictor that is different from the response.")
  if (identical(group_col, response)) validation_error("The random-effect column must be different from the response.")
  grouped <- !is.null(group_col)
  cols <- c(response, predictors, group_col)
  pf <- preflight(df, cols)
  d <- pf$df_clean
  if (grouped) d <- prepare_random_effect(d, group_col, c(response, predictors))
  yv <- d[[response]]
  require_variation(d, response, "the response")
  y_type <- tag_response(yv)
  if (y_type == "Categorical") validation_error(sprintf("'%s' is text with more than two categories; pick a numeric or 0/1 response.", response))
  for (p in predictors) require_variation(d, p, "a predictor")

  # A smooth needs enough distinct x values to bend; k (the most wiggliness allowed) follows them.
  n_unique <- vapply(predictors, function(p) if (is.numeric(d[[p]])) length(unique(d[[p]])) else 0L, numeric(1))
  smooth_vars <- predictors[n_unique >= 6]
  if (length(smooth_vars) == 0) {
    validation_error("A GAM needs at least one numeric predictor with 6 or more different values, so the curve has something to bend along. Pick a continuous predictor such as temperature or depth.")
  }
  k_of <- stats::setNames(pmin(10, n_unique[smooth_vars] - 1), smooth_vars)
  linear_vars <- setdiff(predictors, smooth_vars)
  fac <- factor_columns(d, linear_vars)
  y <- r_name(response)
  re_term <- if (grouped) sprintf("s(%s, bs = \"re\")", r_name(group_col)) else NULL
  smooth_terms <- sprintf("s(%s, k = %d)", r_name(smooth_vars), as.integer(k_of))
  fml_text <- paste(y, "~", paste(c(smooth_terms, r_name(linear_vars), re_term), collapse = " + "))
  lin_text <- paste(y, "~", paste(c(r_name(predictors), re_term), collapse = " + "))
  n_min <- 3 * sum(k_of) + length(linear_vars) + 2
  if (pf$n < n_min) {
    validation_error(sprintf("Only %d complete rows: too few to estimate %s smooth curve%s. Use fewer predictors or more data (about %d rows or more).",
                             pf$n, if (length(smooth_vars) == 1) "a" else length(smooth_vars), if (length(smooth_vars) == 1) "" else "s", n_min))
  }

  recode <- NULL
  if (y_type == "Binary") {
    fam_code <- "binomial(link = \"logit\")"
    fam_label <- "binomial (logit link)"
    if (!(is.numeric(yv) && all(yv %in% c(0, 1)))) {
      vals <- binary_values(yv)
      recode <- sprintf("df_clean$%s <- as.integer(df_clean$%s == %s)   # 1 = %s, 0 = %s", y, y, r_str(vals[2]), vals[2], vals[1])
    }
    fam_why <- "The response is 0/1, so the binomial family was used: it models the probability of a 1."
  } else if (y_type == "Count") {
    fam_code <- "nb()"
    fam_label <- "negative binomial (log link)"
    fam_why <- "The response is a count, so the negative binomial family was used: it allows clumped counts and behaves like Poisson when there is no extra spread."
  } else {
    fam_code <- "gaussian()"
    fam_label <- "Gaussian (identity link)"
    fam_why <- "The response is continuous, so the Gaussian family (normal residuals) was used."
  }

  ex <- new_code_env(df)
  setup <- setup_code(cols, pf, fac)
  if (grouped) setup <- code_block(setup, random_effect_factor_code(group_col))
  if (!is.null(recode)) setup <- code_block(setup, recode)
  run_code(ex, setup)

  multi <- length(smooth_vars) >= 2
  fit_code <- code_block(
    "# ---- Step 2: fit the GAM ----",
    "library(mgcv)",
    "# s(x) = a smooth curve whose shape is learned from the data. k = the most wiggliness allowed;",
    "# REML picks how wiggly the curve really needs to be (edf = 1 means a straight line).",
    if (grouped) sprintf("# s(%s, bs = \"re\") = a random effect: each %s gets its own baseline (this makes it a GAMM).", r_name(group_col), group_col),
    sprintf("fit <- gam(%s, family = %s, data = df_clean, method = \"REML\")", fml_text, fam_code),
    "summary(fit)   # smooth terms: edf (wiggliness) and p-value; parametric terms: ordinary coefficients",
    "",
    "# ---- Step 3: is the curve worth it? Compare with straight lines ----",
    sprintf("fit_linear <- gam(%s, family = %s, data = df_clean, method = \"REML\")", lin_text, fam_code),
    "model_aic <- AIC(fit_linear, fit)   # lower AIC = better; within 2 units = about equally good",
    "model_aic",
    "",
    "# ---- Step 4: check the smooths ----",
    sprintf("set.seed(%d)   # k.check() simulates, so fix the seed to get the same p-value every time", ECO_SEED),
    "k_check <- k.check(fit)   # k-index below 1 with a small p-value (and edf close to k') = curve may be too stiff: raise k",
    "k_check",
    if (multi) c("curvy_overlap <- concurvity(fit, full = FALSE)$worst   # pairs of terms: above 0.8 = two smooths carry the same information",
                 "round(curvy_overlap, 2)")
  )
  warns <- run_code(ex, fit_code)
  fit <- ex$fit
  n <- nrow(ex$df_clean)
  sm <- summary(fit)
  st <- sm$s.table
  aic <- ex$model_aic
  aic_curve <- aic["fit", "AIC"]
  aic_line <- aic["fit_linear", "AIC"]
  kc <- ex$k_check

  rows <- rbind(
    sample_size_row(n, pf$n_dropped),
    assumption_row("Response and family", sprintf("%s: %s family", response, fam_label), NA, "Pass")
  )
  for (v in smooth_vars) {
    term <- sprintf("s(%s)", v)
    edf <- st[term, "edf"]
    pv <- st[term, ncol(st)]
    rows <- rbind(rows, assumption_row(sprintf("Smooth wiggliness: %s", term),
                                       sprintf("edf = %.2f (1 = straight line; up to %d allowed)", edf, as.integer(k_of[[v]]) - 1L),
                                       pv, "Pass"))
    kidx <- kc[term, "k-index"]
    kp <- kc[term, "p-value"]
    kprime <- kc[term, "k'"]
    stiff <- !is.na(kidx) && kidx < 1 && !is.na(kp) && kp < 0.05 && edf > 0.7 * kprime
    rows <- rbind(rows, assumption_row(sprintf("Basis size check (k-index): %s", term),
                                       sprintf("k' = %d, edf = %.2f, k-index = %.2f", as.integer(kprime), edf, kidx), kp,
                                       if (stiff) "Warning" else "Pass"))
  }
  if (multi) {
    terms <- sprintf("s(%s)", smooth_vars)
    cm <- ex$curvy_overlap[terms, terms, drop = FALSE]
    diag(cm) <- NA
    ij <- which(cm == max(cm, na.rm = TRUE), arr.ind = TRUE)[1, ]
    worst <- cm[ij[1], ij[2]]
    rows <- rbind(rows, assumption_row("Concurvity between smooths",
                                       sprintf("worst pair = %.2f (%s and %s); warn above 0.8", worst, terms[ij[1]], terms[ij[2]]),
                                       NA, if (worst > 0.8) "Warning" else "Pass"))
  }
  rows <- rbind(rows, assumption_row("Curve vs straight line (AIC)",
                                     sprintf("AIC curve = %.1f, straight lines = %.1f (difference %.1f)", aic_curve, aic_line, aic_line - aic_curve),
                                     NA, "Pass"))
  if (y_type == "Continuous") {
    rn <- normality_test(stats::residuals(fit))
    rows <- rbind(rows, assumption_row("Normality of residuals", rn$metric, rn$p_value, if (rn$pass) "Pass" else "Fail"))
  }
  if (grouped) rows <- rbind(rows, re_groups_row(ex$df_clean, group_col),
                             re_variance_row(fit, group_col, if (y_type == "Continuous") "" else if (y_type == "Binary") " (log-odds scale)" else " (log scale)"))
  if (!isTRUE(fit$converged)) warns <- c(warns, "The GAM fitting algorithm did not converge")
  rows <- rbind(rows, warnings_row(warns))

  # Summary: parametric coefficients, then one line per smooth.
  pt <- sm$p.table
  par_tab <- coef_table(pt)
  smooth_tab <- data.frame(Term = rownames(st), EDF = round(st[, "edf"], 2), Ref_DF = round(st[, "Ref.df"], 2),
                           Statistic = round(st[, 3], 3), P_Value = st[, ncol(st)], row.names = NULL, stringsAsFactors = FALSE)

  focal <- smooth_vars[1]
  focal_edf <- st[sprintf("s(%s)", focal), "edf"]
  subtitle <- sprintf("%s GAM%s, edf = %.1f, n = %d%s", tools::toTitleCase(strsplit(fam_label, " \\(")[[1]][1]),
                      if (grouped) "M" else "", focal_edf, n,
                      if (length(predictors) > 1) "; other predictors held at typical values" else "")
  plot_code <- plot_code_gam(response, focal, setdiff(predictors, focal), group_col, y_type, subtitle, ex$df_clean)
  plot_obj <- run_plot_code(ex, plot_code)

  shape <- if (focal_edf < 1.5) "almost a straight line" else if (focal_edf < 3) "a gentle curve" else "a clearly curved (wiggly) relationship"
  focal_p <- st[sprintf("s(%s)", focal), ncol(st)]
  why <- sprintf("A generalized additive model (GAM) lets each continuous predictor bend into whatever smooth shape the data support, instead of forcing a straight line. %s For '%s', the curve has edf = %.2f, which is %s (%s).",
                 fam_why, focal, focal_edf, shape, p_phrase(focal_p))
  better <- aic_line - aic_curve
  why <- paste(why, if (better > 2) {
    sprintf("The curve fits clearly better than a straight line (AIC lower by %.1f).", better)
  } else if (better > -2) {
    sprintf("The curve and a straight line fit about equally well (AIC difference %.1f), so the simpler straight line would also do.", better)
  } else {
    sprintf("A straight line fits better (AIC lower by %.1f), so the extra flexibility is not needed.", -better)
  })
  if (grouped) why <- paste(why, re_rationale(group_col, nlevels(ex$df_clean[[group_col]])),
                            "A GAM with a random effect is called a GAMM.")

  method <- sprintf("%s (mgcv::gam, %s)", if (grouped) "GAMM: smooth curves + random effect" else "GAM: smooth curves", fam_label)
  eco_result(
    title = sprintf("%s: %s", if (grouped) "GAMM" else "GAM", fml_text),
    selected_method = method,
    assumptions_df = rows,
    rationale = why,
    model_fit = fit,
    summary_table = par_tab,
    plot_obj = plot_obj,
    r_code = code_block(sprintf("# ==== %s ====", if (grouped) "GAMM: smooth curves plus a random effect" else "GAM: smooth (nonlinear) response"),
                        "", setup, "", fit_code, "", "# ---- Plot: the fitted curve ----", plot_code),
    method_key = if (grouped) "gamm" else "gam", n_used = n, n_dropped = pf$n_dropped,
    extra_table = smooth_tab, extra_table_title = "Smooth terms (EDF = wiggliness; 1 = straight line)",
    headline = list(label = sprintf("Wiggliness of s(%s)", focal), value = sprintf("edf = %.1f", focal_edf)),
    diag = run_diagnostics(diag_spec_gam(y_type), ex)
  )
}

#' Plot the fitted curve for `focal` on the response scale, with a 95% band.
#' Other predictors are held at their median (numbers) or first category (text);
#' the random effect is left out, so the curve is for a typical site.
plot_code_gam <- function(response, focal, others, group_col, y_type, subtitle, d) {
  hold <- unlist(lapply(c(others, group_col), function(v) {
    if (is.numeric(d[[v]]) && !identical(v, group_col)) {
      sprintf("new_data$%s <- median(df_clean$%s)   # other predictors held at a typical value", r_name(v), r_name(v))
    } else {
      sprintf("new_data$%s <- factor(levels(factor(df_clean$%s))[1], levels = levels(factor(df_clean$%s)))%s",
              r_name(v), r_name(v), r_name(v),
              if (identical(v, group_col)) "   # needed by predict(), but its effect is left out below" else "   # first category")
    }
  }))
  points <- if (y_type == "Binary") {
    sprintf("  geom_jitter(data = df_clean, aes(x = %s, y = %s), height = 0.03, width = 0, alpha = 0.5, colour = \"grey30\") +   # observed 0/1",
            r_name(focal), r_name(response))
  } else {
    sprintf("  geom_point(data = df_clean, aes(x = %s, y = %s), alpha = 0.6, size = 2, colour = \"grey35\") +   # observed data",
            r_name(focal), r_name(response))
  }
  code_block(
    "library(ggplot2)",
    sprintf("# The fitted curve for %s on the scale of %s, with a 95%% confidence band.", focal, response),
    sprintf("new_data <- data.frame(%s = seq(min(df_clean$%s), max(df_clean$%s), length.out = 200))", r_name(focal), r_name(focal), r_name(focal)),
    hold,
    sprintf("pred <- predict(fit, newdata = new_data, type = \"link\", se.fit = TRUE%s)",
            if (is.null(group_col)) "" else sprintf(", exclude = \"s(%s)\"", group_col)),
    "inv_link <- fit$family$linkinv   # back from the model's link scale to the response scale",
    "new_data$fitted <- inv_link(pred$fit)",
    "new_data$lower <- inv_link(pred$fit - 1.96 * pred$se.fit)",
    "new_data$upper <- inv_link(pred$fit + 1.96 * pred$se.fit)",
    "ggplot() +",
    points,
    sprintf("  geom_ribbon(data = new_data, aes(x = %s, ymin = lower, ymax = upper), fill = \"%s\", alpha = 0.2) +", r_name(focal), ECO_BLUE),
    sprintf("  geom_line(data = new_data, aes(x = %s, y = fitted), colour = \"%s\", linewidth = 1.2) +   # the smooth curve", r_name(focal), ECO_BLUE),
    sprintf("  labs(title = %s, subtitle = %s, x = %s, y = %s) +", r_str(paste("Smooth effect of", focal, "on", response)),
            r_str(subtitle), r_str(focal), r_str(if (y_type == "Binary") paste("Probability that", response, "= 1") else response)),
    ECO_THEME_CODE
  )
}

#' Residual checks for a GAM: deviance residuals vs fitted and a normal Q-Q plot
#' (the same pair of plots as mgcv::gam.check(), drawn with ggplot2).
diag_spec_gam <- function(y_type = "Continuous") {
  note <- paste(
    "Residuals vs fitted: the points should form an even band around 0 with no curve left over;",
    "a pattern means the smooths missed part of the relationship.",
    "Normal Q-Q of deviance residuals: the points should lie close to the line.",
    if (y_type != "Continuous") "For counts and 0/1 data some pattern is normal (the values come in whole steps), so look for clear trends rather than perfect lines."
  )
  list(
    note = note,
    chunks = c(
      paste(c(
        "# Deviance residuals vs fitted values (as in mgcv::gam.check()).",
        "diag_data <- data.frame(fitted = fitted(fit), residual = residuals(fit, type = \"deviance\"))",
        "ggplot(diag_data, aes(x = fitted, y = residual)) +",
        "  geom_hline(yintercept = 0, linetype = \"dashed\", colour = \"grey40\") +",
        sprintf("  geom_point(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  geom_smooth(method = \"loess\", formula = y ~ x, se = FALSE, colour = \"%s\") +   # trend line: should stay flat", ECO_BLUE),
        "  labs(title = \"Residuals vs fitted (GAM)\", subtitle = \"Look for an even band around 0, with no curve left over\", x = \"Fitted value\", y = \"Deviance residual\") +",
        DIAG_THEME
      ), collapse = "\n"),
      paste(c(
        "# Normal Q-Q plot of the deviance residuals.",
        "ggplot(diag_data, aes(sample = residual)) +",
        sprintf("  stat_qq(alpha = 0.7, size = 2.2, colour = \"%s\") +", ECO_GREEN),
        sprintf("  stat_qq_line(colour = \"%s\") +", ECO_BLUE),
        "  labs(title = \"Normal Q-Q plot of deviance residuals\", subtitle = \"Look for points close to the line\", x = \"Theoretical quantiles (normal)\", y = \"Deviance residual\") +",
        DIAG_THEME
      ), collapse = "\n")
    )
  )
}
