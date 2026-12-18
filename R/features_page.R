# features_page.R
# "What can EMA do?": every feature of the app in one plain-language list, each with
# a "Take me there" button. The list is one data frame (EMA_FEATURES) so it is easy to
# update; EMA.R only applies the navigation steps that feature_actions() returns.
# Pure functions only: no reactivity, no `input$`.

# Where a "Take me there" button can send the student. Each must exist in EMA.R.
FEATURE_MAIN_TABS <- c("tests", "eco")                     # navset_underline id = "main_tabs"
FEATURE_SUB_TABS <- c("result", "assumptions", "code")     # results_card() sub-tab values
FEATURE_PANELS <- c("data_acc:types", "setup_acc:options", "eco_acc:cols")  # accordion:panel
FEATURE_DATA_SOURCES <- c("sample", "upload")

#' One feature row. NA means "leave this part of the app as it is".
feature_row <- function(id, group, title, description, tab = NA, subtab = NA, family = NA,
                        eco_model = NA, panel = NA, data_source = NA, sample = NA) {
  data.frame(id = id, group = group, title = title, description = description, tab = tab,
             subtab = subtab, family = family, eco_model = eco_model, panel = panel,
             data_source = data_source, sample = sample, stringsAsFactors = FALSE)
}

FEATURE_GROUPS <- c("Your data", "Statistical tests", "Checks and explanations",
                    "Ecological models", "Reproduce in R")

EMA_FEATURES <- rbind(
  # ---- Your data ----
  feature_row("samples", "Your data", "Sample datasets",
              "Four ready-made ecology datasets, so you can try everything before using your own data.",
              data_source = "sample"),
  feature_row("sample_river", "Your data", "River sites, repeated surveys",
              "12 sites each visited 9 times: the sample for random effects and mixed models.",
              data_source = "sample", sample = "river_sites.csv"),
  feature_row("sample_population", "Your data", "Population time series",
              "Prey and predator numbers over 50 days: the sample for population dynamics models.",
              tab = "eco", data_source = "sample", sample = "population_timeseries.csv"),
  feature_row("upload", "Your data", "Upload your own CSV",
              "Opens a preview first: EMA guesses the delimiter, decimal comma and encoding, and you can fix them before importing.",
              data_source = "upload"),
  feature_row("import_settings", "Your data", "Change import settings",
              "After you import a file, a 'Change import settings' button appears under it; it reopens the import window and shows the R line that reads your file.",
              data_source = "upload"),
  feature_row("data_check", "Your data", "\"Does my data look right?\" check",
              "While importing, EMA flags numbers stored as text, labels typed two ways, empty or ID-like columns and duplicate rows.",
              data_source = "upload"),
  feature_row("var_types", "Your data", "Variable types",
              "Shows how EMA reads each column (measurement, count, 0/1 or group) and how many cells are empty.",
              panel = "data_acc:types"),

  # ---- Statistical tests ----
  feature_row("correlation", "Statistical tests", "Are two variables related?",
              "Correlation: EMA picks Pearson, Spearman or Kendall after checking your data.",
              tab = "tests", subtab = "result", family = "Correlation"),
  feature_row("groups", "Statistical tests", "Do groups differ?",
              "Group comparisons: Student's or Welch's t-test, Mann-Whitney U, ANOVA (+ Tukey tests), Welch's ANOVA, or Kruskal-Wallis (+ pairwise Wilcoxon tests).",
              tab = "tests", subtab = "result", family = "Group Comparisons"),
  feature_row("paired", "Statistical tests", "Repeated or paired measurements",
              "Tell EMA when the same site or animal was measured more than once (Options); it then uses paired tests or mixed models.",
              tab = "tests", subtab = "result", family = "Group Comparisons", panel = "setup_acc:options"),
  feature_row("regression", "Statistical tests", "What predicts a response?",
              "Linear (safer error estimates if spread is uneven), robust, Gamma, Poisson, negative binomial, zero-inflated NB or logistic, set by response type and checks.",
              tab = "tests", subtab = "result", family = "Regression"),
  feature_row("mixed_regression", "Statistical tests", "Mixed models (repeated sites or animals)",
              "LMM / GLMM: add a random intercept for repeatedly sampled units under Regression > Options. EMA suggests a column that looks like one.",
              tab = "tests", subtab = "result", family = "Regression", panel = "setup_acc:options"),
  feature_row("effect_size", "Statistical tests", "How big is the effect?",
              "Most tests give an effect size (Cohen's d, r, eta-squared, R-squared) labelled small, medium or large. Count, 0/1 and mixed models have no agreed scale.",
              tab = "tests", subtab = "result"),

  # ---- Checks and explanations ----
  feature_row("checks", "Checks and explanations", "Assumption checks",
              "Every method is checked first (Pass / Warning / Fail). On the Statistical tests tab, the checks decide which method is used.",
              tab = "tests", subtab = "assumptions"),
  feature_row("check_help", "Checks and explanations", "What does this check mean?",
              "Hover or tab to the (i) next to any check for what it tests, why it matters and what EMA does if it fails.",
              tab = "tests", subtab = "assumptions"),
  feature_row("diagnostics", "Checks and explanations", "Diagnostic plots",
              "Residual, Q-Q and simulated-residual (DHARMa) plots under the checks, with a note on what to look for.",
              tab = "tests", subtab = "assumptions"),
  feature_row("summary_boxes", "Checks and explanations", "At-a-glance boxes",
              "Boxes above each result show the method used, the overall check status and how many rows were used.",
              tab = "tests", subtab = "result"),
  feature_row("interpretation", "Checks and explanations", "Plain-English answer",
              "Each result says what was found and why that method was chosen, in plain words.",
              tab = "tests", subtab = "result"),
  feature_row("plot_guide", "Checks and explanations", "How to read this plot",
              "A short caption under each main plot says what to look at.",
              tab = "tests", subtab = "result"),
  feature_row("column_help", "Checks and explanations", "Explained table columns",
              "Hover a column name in a results table (Estimate, standard error, p-value, confidence interval...) to see what it means.",
              tab = "tests", subtab = "result"),
  feature_row("errors", "Checks and explanations", "R errors in plain language",
              "If an analysis cannot run, EMA says why and how to fix it, with R's original message underneath.",
              tab = "tests", subtab = "result"),

  # ---- Ecological models ----
  feature_row("eco_ranking", "Ecological models", "Model suggestions for your data",
              "Models are ranked by how well your columns fit them. You can run any of them; a poor fit gets a \"Not a natural fit\" note.",
              tab = "eco", subtab = "result"),
  feature_row("eco_nmds", "Ecological models", "NMDS ordination",
              "A map of sites where similar communities sit close together. Try the dune plant community sample.",
              tab = "eco", subtab = "result", eco_model = "nmds", panel = "eco_acc:cols",
              data_source = "sample", sample = "dune_community.csv"),
  feature_row("eco_constrained", "Ecological models", "CCA / RDA",
              "How much of the community pattern the environment explains.",
              tab = "eco", subtab = "result", eco_model = "constrained", panel = "eco_acc:cols"),
  feature_row("eco_sdm", "Ecological models", "Species distribution model",
              "Chance a species is present (0/1) along habitat gradients.",
              tab = "eco", subtab = "result", eco_model = "sdm", panel = "eco_acc:cols"),
  feature_row("eco_count", "Ecological models", "Abundance model",
              "Poisson, negative binomial or zero-inflated counts, with an optional random effect for repeated sites.",
              tab = "eco", subtab = "result", eco_model = "count", panel = "eco_acc:cols"),
  feature_row("eco_ode", "Ecological models", "Population dynamics",
              "Logistic growth or Lotka-Volterra predator-prey cycles fitted to a time series.",
              tab = "eco", subtab = "result", eco_model = "ode", panel = "eco_acc:cols",
              data_source = "sample", sample = "population_timeseries.csv"),
  feature_row("eco_lm", "Ecological models", "Simple linear model",
              "The straight-line baseline, to compare with the specialised models.",
              tab = "eco", subtab = "result", eco_model = "lm", panel = "eco_acc:cols"),
  feature_row("eco_gam", "Ecological models", "GAM / GAMM smooth curves",
              "Lets a response bend along a gradient; add a random effect for repeated sites to make it a GAMM.",
              tab = "eco", subtab = "result", eco_model = "gam", panel = "eco_acc:cols"),

  # ---- Reproduce in R ----
  feature_row("code", "Reproduce in R", "The exact R code",
              "See the code behind every result, with a \"New to R?\" guide to reading it.",
              tab = "tests", subtab = "code"),
  feature_row("copy_download", "Reproduce in R", "Copy or download the script",
              "Copy the code, or download a ready-to-run .R script for RStudio.",
              tab = "tests", subtab = "code"),
  feature_row("zoom", "Reproduce in R", "Bigger view",
              "Hover a results card and click the expand icon in its bottom corner to see it full screen.",
              tab = "tests", subtab = "result")
)

#' The navigation steps for one feature, in the order EMA.R applies them.
#' Returns a list with any of: data_source, sample (file path), tab, family, eco_model,
#' subtab (with subtab_id, the results card it belongs to), panel_id / panel_value.
feature_actions <- function(id, features = EMA_FEATURES, data_dir = "data") {
  if (!is.character(id) || length(id) != 1 || is.na(id)) return(NULL)
  row <- features[which(features$id == id), , drop = FALSE]
  if (nrow(row) != 1) return(NULL)
  has <- function(col) !is.na(row[[col]])
  out <- list()
  if (has("data_source")) out$data_source <- row$data_source
  if (has("sample")) out$sample <- file.path(data_dir, row$sample)
  if (has("tab")) out$tab <- row$tab
  if (has("family")) out$family <- row$family
  if (has("eco_model")) out$eco_model <- row$eco_model
  if (has("subtab")) {
    out$subtab <- row$subtab
    out$subtab_id <- if (identical(row$tab, "eco")) "eco_preview_tabs" else "test_result_tabs"
  }
  if (has("panel")) {
    parts <- strsplit(row$panel, ":", fixed = TRUE)[[1]]
    out$panel_id <- parts[1]
    out$panel_value <- parts[2]
  }
  out
}

#' One feature line: title, one sentence, and its "Take me there" button.
feature_item <- function(row) {
  shiny::tags$li(
    class = "ema-feature",
    shiny::div(class = "ema-feature-text",
               shiny::div(class = "ema-feature-title", row$title),
               shiny::div(class = "ema-feature-desc", row$description)),
    shiny::tags$button(
      type = "button", class = "btn btn-outline-primary btn-sm ema-feature-go",
      onclick = sprintf("Shiny.setInputValue('feature_go', '%s', {priority: 'event'})", row$id),
      `aria-label` = paste("Take me there:", row$title),
      "Take me there"
    )
  )
}

#' The "What can EMA do?" dialog.
features_modal <- function(features = EMA_FEATURES) {
  groups <- intersect(FEATURE_GROUPS, unique(features$group))
  shiny::modalDialog(
    title = shiny::tagList(bsicons::bs_icon("compass"), " What can EMA do?"),
    size = "l",
    easyClose = TRUE,
    shiny::p(class = "text-muted",
             "Each line is one thing EMA can do. Click \"Take me there\" to open it."),
    lapply(groups, function(g) {
      rows <- features[features$group == g, , drop = FALSE]
      shiny::tagList(
        shiny::h5(class = "ema-feature-group", g),
        shiny::tags$ul(class = "ema-feature-list",
                       lapply(seq_len(nrow(rows)), function(i) feature_item(rows[i, , drop = FALSE])))
      )
    }),
    footer = shiny::modalButton("Close")
  )
}
