# data_profiler.R
# CSV loading, NA tracking, column typing and ecological dataset signatures.
# Pure functions only: no reactivity, no `input$`.

# ---- Loading -----------------------------------------------------------------

#' Read a CSV the same way the exported scripts do (see csv_import.R).
#' read.csv() turns column names into valid R names, so every generated
#' snippet can refer to columns as plain `df_clean$name`.
#' `opts` are import options from the import dialog; the default is a plain
#' comma-separated file with period decimals.
load_csv <- function(path, opts = default_import_options()) {
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  df <- read_with_options(path, opts)
  if (nrow(df) == 0 || ncol(df) == 0) {
    stop("The CSV has no rows or no columns.", call. = FALSE)
  }
  df
}

#' Paths of the bundled sample datasets, named for display.
sample_datasets <- function(data_dir = "data") {
  c(
    "Stream invertebrates (120 samples)" = file.path(data_dir, "stream_invertebrates.csv"),
    "Dune plant community (30 plots)" = file.path(data_dir, "dune_community.csv"),
    "Population time series (50 days)" = file.path(data_dir, "population_timeseries.csv"),
    "River sites, repeated surveys (12 sites x 9 visits)" = file.path(data_dir, "river_sites.csv")
  )
}

# ---- Column typing -----------------------------------------------------------

#' Classify one column as Continuous, Count, Binary or Categorical.
#' Rules match the response tagging in stats_engine.R (Stage 0):
#'   Binary      = logical, 0/1, or exactly 2 distinct values
#'   Count       = numeric, whole numbers, never negative
#'   Continuous  = any other numeric column
#'   Categorical = text / factor columns with 3+ levels
classify_column <- function(x) {
  v <- x[!is.na(x)]
  if (length(v) == 0) return("Categorical")
  if (is.logical(v)) return("Binary")
  n_unique <- length(unique(v))
  if (n_unique == 2) return("Binary")
  if (is.numeric(v)) {
    # Inf - round(Inf) is NaN, so infinite values must be ruled out first.
    if (all(is.finite(v)) && all(v >= 0) && all(abs(v - round(v)) < 1e-8)) return("Count")
    return("Continuous")
  }
  "Categorical"
}

#' Per-column summary: type, missing values, distinct values.
column_summary <- function(df) {
  data.frame(
    Column = names(df),
    Type = vapply(df, classify_column, character(1)),
    N_Missing = vapply(df, function(x) sum(is.na(x)), integer(1)),
    Pct_Missing = round(100 * vapply(df, function(x) mean(is.na(x)), numeric(1)), 1),
    N_Unique = vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Names of columns of the given type(s).
columns_of_type <- function(profile, types) {
  cs <- profile$columns
  cs$Column[cs$Type %in% types]
}

# ---- Column roles shared with eco_models.R ------------------------------------

TIME_NAME_PATTERN <- "^(time|year|years|day|days|week|weeks|month|months|generation|generations|t)$"

#' TRUE for a numeric column with a time-like name whose values strictly increase.
is_time_column <- function(x, name) {
  v <- x[!is.na(x)]
  grepl(TIME_NAME_PATTERN, name, ignore.case = TRUE) && is.numeric(v) && length(v) >= 3 &&
    !is.unsorted(v, strictly = TRUE)
}

time_columns <- function(df) {
  names(df)[vapply(names(df), function(n) is_time_column(df[[n]], n), logical(1))]
}

#' TRUE for a numeric column holding only 0 and 1 (both present).
is_binary01 <- function(x) {
  v <- x[!is.na(x)]
  is.numeric(v) && length(unique(v)) == 2 && all(v %in% c(0, 1))
}

#' TRUE for whole, non-negative numbers with more than two distinct values.
is_count_column <- function(x) {
  v <- x[!is.na(x)]
  is.numeric(v) && length(unique(v)) > 2 && all(is.finite(v)) && all(v >= 0) && all(abs(v - round(v)) < 1e-8)
}

#' Species (abundance) columns of a sites x species table, or character(0).
#' Either 3+ columns named like species (Sp_A, species1, taxon.x), or 3+
#' count columns with at least 15% zeros overall. Time columns never count.
find_species_columns <- function(df) {
  cand <- names(df)[vapply(df, function(x) is.numeric(x) && all(x >= 0, na.rm = TRUE) && !is_binary01(x), logical(1))]
  cand <- setdiff(cand, time_columns(df))
  if (length(cand) < 3) return(character(0))
  species_like <- grepl("^(sp|spp|species|taxon)([._ ]|[0-9]|$)", cand, ignore.case = TRUE)
  if (sum(species_like) >= 3) return(cand[species_like])
  counts <- cand[vapply(df[cand], is_count_column, logical(1))]
  if (length(counts) < 3) return(character(0))
  zero_share <- mean(as.matrix(df[, counts]) == 0, na.rm = TRUE)
  if (zero_share >= 0.15) counts else character(0)
}

# ---- Ecological signatures ---------------------------------------------------

#' Look for data shapes that point to specific ecological models (Phase 2).
#' Returns a data.frame with one row per detected signature.
detect_eco_signature <- function(df, columns = column_summary(df)) {
  types <- stats::setNames(columns$Type, columns$Column)
  nm <- names(df)
  found <- list()
  add <- function(signature, evidence, models, description) {
    found[[length(found) + 1]] <<- data.frame(
      Signature = signature, Evidence = evidence, Suggested_Models = models,
      Description = description, stringsAsFactors = FALSE
    )
  }

  # 1. Community matrix: several abundance columns, many zeros or species-like names.
  sp <- find_species_columns(df)
  if (length(sp) >= 3) {
    zero_share <- mean(as.matrix(df[, sp]) == 0, na.rm = TRUE)
    add("Community matrix",
        sprintf("%d species-style abundance columns (%s); %.0f%% zeros",
                length(sp), paste(utils::head(sp, 6), collapse = ", "), 100 * zero_share),
        "NMDS (vegan::metaMDS), CCA (vegan::cca), RDA (vegan::rda)",
        "Sites x species abundances: ordination shows how communities shift along environmental gradients.")
  }

  # 2. Overdispersed counts: a count column whose variance far exceeds its mean.
  #    Time columns (day 1, 2, 3, ...) are whole numbers too, but not counts.
  for (col in setdiff(nm[types[nm] == "Count"], c(sp, time_columns(df)))) {
    x <- df[[col]][!is.na(df[[col]])]
    if (length(unique(x)) < 6 || mean(x) == 0) next
    vm <- stats::var(x) / mean(x)
    zeros <- mean(x == 0)
    if (vm > 1.5) {
      add("Overdispersed counts",
          sprintf("'%s': variance/mean = %.1f, %.0f%% zeros", col, vm, 100 * zeros),
          "Negative binomial GLM / GLMM (MASS::glm.nb, glmmTMB), zero-inflated models",
          "Counts of organisms that are clumped in space; Poisson models would understate uncertainty.")
    }
  }

  # 3. Occurrence data: 0/1 presence-absence columns.
  for (col in nm[types[nm] == "Binary"]) {
    x <- df[[col]][!is.na(df[[col]])]
    if (is.numeric(x) && all(x %in% c(0, 1))) {
      add("Presence / absence",
          sprintf("'%s' is 0/1 with %.0f%% presences", col, 100 * mean(x)),
          "Logistic GLM / GLMM (glm binomial; glmmTMB with a random effect), species distribution models, GAM for curved responses",
          "Occurrence records: models estimate how habitat shapes the probability a species is present.")
    }
  }

  # 4. Grouped / hierarchical design: a categorical column with repeated levels.
  for (col in nm[types[nm] == "Categorical"]) {
    reps <- table(df[[col]])
    if (length(reps) >= 3 && min(reps) >= 3) {
      add("Grouped sampling design",
          sprintf("'%s' has %d levels with %d-%d rows each", col, length(reps), min(reps), max(reps)),
          "Mixed-effects models with a random intercept (lme4::lmer, glmmTMB; in EMA: the random effect under Regression > Options, or in the abundance and GAM models)",
          "Samples nested in sites or zones are not independent; random effects account for that.")
    }
  }

  # 5. Time series: a time-like column that increases.
  for (col in time_columns(df)) {
    add("Population time series",
        sprintf("'%s' increases steadily across %d rows", col, sum(!is.na(df[[col]]))),
        "Population dynamics ODEs (deSolve::ode: logistic, Lotka-Volterra)",
        "Abundance through time: differential-equation models estimate growth rates and carrying capacity.")
  }

  if (length(found) == 0) {
    return(data.frame(
      Signature = "General tabular data", Evidence = "No specialised ecological structure detected",
      Suggested_Models = "Statistical tests on the first tab", Description =
        "Use the Statistical Tests tab for correlations, group comparisons and regressions.",
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, found)
}

# ---- Profile -----------------------------------------------------------------

#' Full profile of a data frame: size, NA tracking, column types, signatures.
profile_data <- function(df) {
  cols <- column_summary(df)
  list(
    n_rows = nrow(df),
    n_cols = ncol(df),
    n_missing = sum(cols$N_Missing),
    n_complete_rows = sum(stats::complete.cases(df)),
    columns = cols,
    type_counts = table(factor(cols$Type, levels = c("Continuous", "Count", "Binary", "Categorical"))),
    signature = detect_eco_signature(df, cols)
  )
}
