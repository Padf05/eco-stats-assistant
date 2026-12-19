# R/assumption_help.R: plain-language help for every assumption check.
#
# One central lookup. Each entry matches check names (the `Check` column of an
# assumptions table) by a regular expression and says three things:
#   what   - what the assumption means
#   why    - why it matters
#   action - what EMA does when it fails. Either one sentence, or a named list
#            keyed by context ("correlation", "groups", "groups_lmm", "regression", "regression_mixed", "eco",
#            "eco_<model key>") with a "default" fallback.
# The action text must describe what the code in stats_engine.R / eco_models.R
# actually does. Entries are tried in order; the first match wins, so specific
# patterns come before general ones.
# Pure R: no Shiny reactivity here.

ASSUMPTION_HELP <- list(
  list(
    pattern = "^Model match for this dataset",
    title = "Model match",
    what = "How well this model suits the kinds of columns in your data, based on the ranking in the sidebar.",
    why = "A model built for another kind of data can still run, but its answer may mean little.",
    action = "EMA still fits the model so you can explore it, and says which model ranked higher and why."
  ),
  list(
    pattern = "^Sample size",
    title = "Sample size",
    what = "The number of rows that have a value in every column you chose. Rows with a blank are left out.",
    why = "With very few rows, any test or model is unreliable.",
    action = "EMA needs at least 3 complete rows (some models need more) and stops with a message if there are fewer."
  ),
  list(
    pattern = "^Complete pairs",
    title = "Complete pairs",
    what = "The number of units (for example plots or animals) measured in both groups.",
    why = "A paired test compares each unit with itself, so a unit measured only once cannot be used.",
    action = "EMA leaves out units that are not measured in both groups."
  ),
  list(
    pattern = "^Normality of paired differences",
    title = "Normal differences",
    what = "The difference between the two measurements of each unit should form a roughly bell-shaped pile.",
    why = "The paired t-test relies on this to give a trustworthy p-value.",
    action = "If it fails, EMA uses the Wilcoxon signed-rank test, which works on ranks and does not need this."
  ),
  list(
    pattern = "^Normality within",
    title = "Normality within groups",
    what = "The values inside each group should form a roughly bell-shaped pile around their average.",
    why = "t-tests and ANOVA compare averages, and their p-values rely on this shape when groups are small.",
    action = list(
      # Repeated measures with 3+ groups: paired_many_groups() always fits lmer(); this row is informational.
      groups_lmm = paste("For repeated measurements EMA always fits the mixed model (lme4::lmer); there is no rank-based switch,",
                         "so this row is for information. Check the residual plots in the Diagnostics tab."),
      default = paste("If a group fails, EMA uses a rank-based test instead: Mann-Whitney U for 2 groups, Kruskal-Wallis for 3 or more.",
                      "When every group has at least 30 values and is only mildly skewed,",
                      "EMA keeps the original test and marks the row as a Warning.")
    )
  ),
  list(
    pattern = "^Large-sample allowance",
    title = "Large-sample allowance",
    what = "Every group has at least 30 values and is only mildly skewed.",
    why = "With this many values, averages behave well even when the data are not perfectly bell-shaped.",
    action = list(
      groups_lmm = "For repeated measurements EMA fits the mixed model either way; this row is for information.",
      default = "When this passes, EMA keeps the t-test or ANOVA even though a normality check failed."
    )
  ),
  list(
    pattern = "^Normality of residuals",
    title = "Normal residuals",
    what = "Residuals are what is left over after the model's prediction. They should form a roughly bell-shaped pile.",
    why = "The p-values of a linear model rely on this.",
    action = list(
      regression = paste("If it fails, EMA switches to a Gamma GLM when the response is always above zero and has no extreme outliers,",
                         "and to robust regression (MASS::rlm) otherwise."),
      regression_mixed = paste("EMA keeps the linear mixed model but marks a Fail. Treat p-values with caution, or try a log-transformed response;",
                               "counts and 0/1 responses get a GLMM automatically."),
      eco_gam = paste("EMA keeps the Gaussian GAM but marks a Fail. Treat p-values with caution, or try a log-transformed response;",
                      "count and 0/1 responses get a negative binomial or binomial GAM automatically."),
      default = "EMA still fits the model but flags this row. Compare it with the specialised models in the ranking."
    )
  ),
  list(
    pattern = "^Normality",
    title = "Normality",
    what = "The values should form a roughly bell-shaped pile around their average.",
    why = "Pearson's correlation assumes this; without it, its p-value can mislead.",
    action = "If it fails, EMA uses Spearman's rho, which works on ranks. In a small sample with many repeated values it uses Kendall's tau."
  ),
  list(
    pattern = "^Equal variances",
    title = "Equal variances",
    what = "Every group should spread out about the same amount around its average.",
    why = "The standard t-test and ANOVA pool the spread of all groups, which is only fair if the spreads are similar.",
    action = paste("If it fails (and the groups look normal), EMA switches to Welch's t-test for 2 groups or Welch's ANOVA for 3 or more,",
                   "which do not need equal spreads.")
  ),
  list(
    pattern = "^Equal residual variance",
    title = "Equal spread of residuals",
    what = "The leftovers (residuals) should spread out about the same amount for small and large predicted values.",
    why = "If the spread grows or shrinks, the usual standard errors and p-values are wrong.",
    action = list(
      regression = "If it fails while the residuals look normal, EMA keeps the linear model but uses HC3 robust standard errors, which stay trustworthy when the spread changes.",
      default = "EMA still fits the model but flags this row. Compare it with the specialised models in the ranking."
    )
  ),
  list(
    pattern = "^Collinearity",
    title = "Collinearity (VIF)",
    what = "Whether two predictors carry nearly the same information, for example altitude and temperature.",
    why = "Overlapping predictors make each coefficient unstable and hard to interpret.",
    action = list(
      eco_constrained = "EMA still fits the model and marks a Warning above a VIF of 10. Consider dropping one of the overlapping variables.",
      default = "EMA still fits the model and marks a Warning above a VIF of 5. Consider dropping one of the overlapping predictors."
    )
  ),
  list(
    pattern = "^Extreme outliers \\(residuals\\)",
    title = "Extreme outliers",
    what = "Points whose leftover (residual) lies far outside the middle 50% of the others (more than 3 times the interquartile range away).",
    why = "A few extreme points can pull a fitted line towards themselves.",
    action = list(
      regression = "If outliers remain and the residuals are not normal, EMA uses robust regression (MASS::rlm), which gives unusual points less weight.",
      default = "EMA still fits the model but flags this row. Look at those points before trusting the result."
    )
  ),
  list(
    pattern = "^Extreme outliers",
    title = "Extreme outliers",
    what = "Values lying far outside the middle 50% of the data (more than 3 times the interquartile range away).",
    why = "One extreme value can create or hide a correlation on its own.",
    action = paste("If any are found, EMA uses Spearman's rho, which works on ranks and is not pulled around by extreme values",
                   "(or Kendall's tau when the data are also not normal and a small sample has many repeated values).")
  ),
  list(
    pattern = "^Ties",
    title = "Ties",
    what = "Repeated identical values. Checked only in small samples (fewer than 30 rows).",
    why = "Many ties make rank-based correlation less precise.",
    action = "If there are many ties and the data are not normal, EMA uses Kendall's tau, which copes with ties better than Spearman's rho."
  ),
  list(
    pattern = "^Response type",
    title = "Response type",
    what = "Whether the response is a continuous measurement, a count (0, 1, 2, ...) or a yes/no (0/1) outcome.",
    why = "Each kind of response needs a different model.",
    action = list(
      # run_linear_model() always fits lm(); it only flags counts (Warning) and 0/1 data (Fail).
      eco_lm = paste("EMA still fits the straight-line model, but marks a Warning for counts and a Fail for 0/1 data.",
                     "Try the abundance model (counts) or the species distribution model (0/1)."),
      default = "EMA picks the model family from this: linear models for measurements, Poisson or negative binomial for counts, logistic regression for 0/1."
    )
  ),
  list(
    pattern = "^Response strictly positive",
    title = "Positive response",
    what = "Whether every response value is above zero.",
    why = "A Gamma model, used for skewed positive measurements like biomass, cannot handle zero or negative values.",
    action = "If any value is zero or negative, EMA uses robust regression (MASS::rlm) instead of a Gamma model."
  ),
  list(
    pattern = "^Gamma GLM convergence",
    title = "Gamma model fit",
    what = "Whether the Gamma model could be fitted to these data.",
    why = "On extremely skewed data the fitting algorithm can fail to settle on an answer.",
    action = "If it fails, EMA falls back to robust regression (MASS::rlm)."
  ),
  list(
    pattern = "^Random effect: number of groups",
    title = "Random-effect groups",
    what = "How many sites, plots or individuals the random effect has. Each gets its own baseline, so rows from the same one are not treated as independent.",
    why = "The spread between groups is estimated from the groups themselves: with fewer than about 5, that estimate is very rough.",
    action = "EMA still fits the mixed model but marks a Warning below 5 groups. With so few groups, consider using the column as an ordinary (fixed) predictor instead."
  ),
  list(
    pattern = "^Random-effect variance",
    title = "Size of the random effect",
    what = "How much the groups (sites, plots, individuals) differ in their baseline, as a standard deviation (SD) on the model's scale.",
    why = "A large SD means repeated samples from one group are alike, so ignoring the groups would overstate the evidence (pseudo-replication). An SD of about 0 is a 'singular fit': the groups barely differ.",
    action = "EMA keeps the random effect either way, because it describes the design. A singular fit is marked as a Warning; the fixed effects can still be read."
  ),
  list(
    pattern = "^Simulated residuals: uniformity",
    title = "Simulated residuals",
    what = "DHARMa simulates new data from the fitted model and asks where each real value falls among them. If the model fits, these scaled residuals are spread evenly between 0 and 1 (a uniform distribution).",
    why = "Ordinary residuals of count, 0/1 and mixed models always look patterned, so this is the fairest general check of whether the model's assumptions hold.",
    action = "EMA keeps the model but marks a Warning when the test finds a mismatch (p < 0.05). Look at the uniform Q-Q plot in the Diagnostics tab to see where it goes wrong."
  ),
  list(
    pattern = "^Simulated residuals: dispersion",
    title = "Spread vs the model",
    what = "Whether the data vary more (ratio above 1) or less (below 1) than the fitted model expects, judged from simulated data.",
    why = "Too much spread makes p-values too small; too little makes them too large.",
    action = "EMA keeps the model but marks a Warning when the difference is clear (p < 0.05). For counts, a negative binomial family usually fixes extra spread."
  ),
  list(
    pattern = "^Overdispersion of Poisson GLMM",
    title = "Overdispersion (mixed model)",
    what = "Whether counts vary much more than a Poisson mixed model expects (Pearson chi-squared / df above 1.5), even after each site has its own baseline.",
    why = "Ignoring it makes standard errors too small and effects look stronger than they are.",
    action = list(
      eco_count = "EMA also fits a negative binomial mixed model (glmmTMB), which allows the extra spread, and keeps the model with the lowest AIC (a simpler model within 2 AIC units is preferred).",
      default = "If it fails, EMA switches to a negative binomial mixed model (glmmTMB, nbinom2), which allows the extra spread."
    )
  ),
  list(
    pattern = "^Response and family",
    title = "Response and family",
    what = "The kind of response (continuous, count or 0/1) decides the distribution the GAM uses: Gaussian, negative binomial or binomial.",
    why = "A family that does not match the response gives wrong predictions (for example negative counts) and wrong p-values.",
    action = "EMA picks the family from the response automatically and shows the choice here."
  ),
  list(
    pattern = "^Smooth wiggliness",
    title = "Wiggliness (edf)",
    what = "The effective degrees of freedom (edf) of a smooth curve: 1 means a straight line, 2 to 3 a gentle curve, higher values a more wiggly shape. The p-value tests whether the curve differs from a flat line.",
    why = "It tells you whether the relationship really bends (for example a temperature optimum) or is close to straight.",
    action = "This row is for information: the GAM estimates the wiggliness itself (REML), so there is nothing to fail."
  ),
  list(
    pattern = "^Basis size check",
    title = "Basis size (k) check",
    what = "Whether each smooth was allowed enough flexibility (k). A k-index below 1 with a small p-value, and an edf close to k', means the curve may be held back.",
    why = "If k is too small, the curve is forced to be stiffer than the data need and can miss real bends.",
    action = "EMA keeps the fit but marks a Warning. In the R script, raise k in s(x, k = ...) and refit."
  ),
  list(
    pattern = "^Concurvity",
    title = "Concurvity",
    what = "The smooth-curve version of collinearity: whether one smooth can be closely reproduced by another (0 = independent, 1 = the same information).",
    why = "When two curves carry the same information, the model cannot tell their effects apart and both become unreliable.",
    action = "EMA keeps the fit but marks a Warning above 0.8. Consider dropping one of the two predictors."
  ),
  list(
    pattern = "^Curve vs straight line",
    title = "Curve vs straight line",
    what = "The AIC of the GAM compared with the same model using straight lines. Lower AIC is better; a difference under 2 means about equally good.",
    why = "A curve should earn its extra flexibility. If a straight line does just as well, the simpler model is easier to explain.",
    action = "This row is for information: the rationale says whether the curve was worth it."
  ),
  list(
    pattern = "^Chosen model: residual dispersion",
    title = "Leftover spread",
    what = "How variable the counts still are after fitting the chosen model, compared with what it expects.",
    why = "If the counts still vary much more than expected, the p-values are too optimistic.",
    action = "EMA marks a Warning above 1.5. Treat small p-values with extra caution."
  ),
  list(
    pattern = "[Oo]verdispersion",
    title = "Overdispersion",
    what = "Counts vary much more than a Poisson model expects (deviance / df above 1.5), which is common for clumped species.",
    why = "Ignoring it makes standard errors too small and effects look stronger than they are.",
    action = list(
      eco_count = "EMA also fits a negative binomial model, which allows the extra spread, and keeps the model with the lowest AIC (a simpler model within 2 AIC units is preferred).",
      default = "If it fails, EMA switches to a negative binomial model (MASS::glm.nb), which allows the extra spread."
    )
  ),
  list(
    pattern = "^Negative binomial",
    title = "Negative binomial model",
    what = "Whether a negative binomial model, which allows extra spread in counts, could be fitted.",
    why = "It is the usual fix when counts are overdispersed.",
    action = list(
      eco_count = "A negative binomial model is left out when it cannot be estimated: usually because the counts are no more variable than Poisson expects (then this row passes). If the counts are overdispersed but it still could not be fitted, EMA marks a Warning and compares the remaining models.",
      default = "If it could not be fitted, EMA keeps the Poisson model and warns that its p-values are too optimistic."
    )
  ),
  list(
    pattern = "^Zero-inflated model",
    title = "Zero-inflated model",
    what = "Whether a zero-inflated model, which treats some zeros as 'structural' (for example unsuitable habitat), could be fitted.",
    why = "It is the usual fix when there are more zeros than the count model expects.",
    action = "glmmTMB's default optimiser sometimes cannot finish cleanly on this model (often because the zero-inflation part is not needed, so its estimate drifts towards zero and the fit goes flat), so EMA refits it with a second optimiser (BFGS), and the R code shows that setting. If it still could not be fitted (or the 'glmmTMB' package is missing), EMA keeps the simpler count model and says so. That often means the extra zeros are not strong enough to estimate a separate zero process (small samples and many predictors make this more likely)."
  ),
  list(
    pattern = "^Zero-inflation|^Excess zeros",
    title = "Excess zeros",
    what = "Whether the data have more zeros than the count model predicts (ratio above 1.2), often because a species is truly absent from some sites.",
    why = "Extra zeros bias the estimated effects if the model does not account for them.",
    action = list(
      eco_count = "When the 'glmmTMB' package is installed, EMA also fits a zero-inflated negative binomial model and keeps the model with the lowest AIC (a simpler model within 2 AIC units is preferred).",
      regression_mixed = "If the ratio is above 1.2, EMA also fits the mixed model with a zero-inflation part (glmmTMB, same random effect) and uses it only if its AIC is more than 2 lower. Otherwise the extra zeros are treated as chance (Warning) and the simpler model is kept.",
      default = "If the ratio is above 1.2, EMA also fits a zero-inflated negative binomial model (glmmTMB, when installed) and switches to it only if its AIC is more than 2 lower. Otherwise the extra zeros are treated as chance (Warning) and the simpler model is kept."
    )
  ),
  list(
    pattern = "^Count response",
    title = "Count response",
    what = "The response should be whole numbers of zero or more, such as numbers of individuals.",
    why = "Count models (Poisson, negative binomial) only make sense for counts.",
    action = "EMA stops with a message if the column is not a count."
  ),
  list(
    pattern = "^Separation",
    title = "Separation",
    what = "Whether one predictor splits the 0s and 1s perfectly, for example the species is present at every site above 500 m.",
    why = "Then the model cannot settle on a sensible estimate, and standard errors become huge.",
    action = "EMA still fits the model but marks a Warning when a standard error is above 10. Treat those estimates with caution."
  ),
  list(
    pattern = "^Fitted probabilities of exactly 0 or 1",
    title = "Certain predictions",
    what = "Sites where the model is completely certain the species is present or absent.",
    why = "This usually signals separation: the estimates may be unreliable.",
    action = "EMA still fits the model but marks a Warning."
  ),
  list(
    pattern = "^Events available",
    title = "Enough events",
    what = "How many 1s and how many 0s the response has. About 10 or more of each is the rule of thumb.",
    why = "With too few of either outcome, a logistic model overfits and its estimates are unstable.",
    action = "EMA still fits the model but marks a Warning when there are fewer than 10 of either. Use fewer predictors or collect more data."
  ),
  list(
    pattern = "^Events per predictor",
    title = "Enough events",
    what = "How many of the rarer outcome (0s or 1s) there are, for each predictor in the model. About 10 or more is the rule of thumb.",
    why = "With too few events, a logistic model overfits and its estimates are unstable.",
    action = "EMA still fits the model but marks a Warning. Use fewer predictors or collect more data."
  ),
  list(
    pattern = "^Presence / absence response",
    title = "Presence / absence",
    what = "The response should have exactly two values: 0 (absent) and 1 (present), or two labels such as absent / present, which EMA codes as 0 and 1.",
    why = "A species distribution model predicts the probability of presence, which needs 0/1 data.",
    action = "EMA stops with a message if the column does not have exactly two values."
  ),
  list(
    pattern = "^Dispersion",
    title = "Dispersion",
    what = "Whether the data vary more or less than the model expects.",
    why = "If they do, the standard errors and p-values can be wrong.",
    action = "EMA still fits the model but marks a Warning. With the 'DHARMa' package installed it uses a proper simulation test."
  ),
  list(
    pattern = "^Discrimination",
    title = "Discrimination (AUC)",
    what = "How well the model tells presence sites from absence sites. 0.5 is a coin toss, 1 is perfect.",
    why = "A low AUC means the habitat variables say little about where the species occurs.",
    action = "EMA still shows the model but marks a Warning below 0.7."
  ),
  list(
    pattern = "^Empty sites removed",
    title = "Empty sites",
    what = "Sites (rows) where every species count is zero.",
    why = "An empty site has no community to compare, so ordination distances cannot be computed for it.",
    action = "EMA removes empty sites before fitting and marks a Warning saying how many."
  ),
  list(
    pattern = "^Species columns",
    title = "Species columns",
    what = "The number of species (abundance) columns. Abundances must be numbers of 0 or more.",
    why = "With fewer than 3 species there is too little community information to map.",
    action = "EMA needs at least 3 species columns with no negative values, and stops with a message otherwise."
  ),
  list(
    pattern = "^Stress",
    title = "Stress",
    what = "How well the 2-D map keeps the real differences between sites. Below 0.20 is usable, below 0.10 is good.",
    why = "High stress means sites that look close on the map may not really be similar.",
    action = "EMA still draws the map but marks a Fail at 0.20 or more. Read the map with caution."
  ),
  list(
    pattern = "^Solution repeated",
    title = "Repeated solution",
    what = "NMDS starts from random layouts; this checks that the best layout was found again from a new start.",
    why = "If it was not, a better map may exist.",
    action = "EMA still shows the best map found within 50 tries but marks a Warning."
  ),
  list(
    pattern = "^Gradient length",
    title = "Gradient length",
    what = "How much the species make-up changes along the main gradient (DCA axis 1, in standard deviation units).",
    why = "Long gradients (above 4) suit CCA, which assumes hump-shaped species responses; short ones suit RDA, which assumes straight lines.",
    action = "EMA picks CCA or RDA from this. If you choose the other method yourself, it marks a Warning."
  ),
  list(
    pattern = "^Sites per environmental term",
    title = "Sites per term",
    what = "How many sites there are for each environmental variable in the model. 5 or more is the rule of thumb.",
    why = "With too few sites, the environment can seem to explain the community just by chance.",
    action = "EMA still fits the model but marks a Warning. Use fewer environmental variables."
  ),
  list(
    pattern = "^Overall permutation test",
    title = "Permutation test",
    what = "Whether the environmental variables explain more of the community than shuffled (random) data would.",
    why = "If not, the arrows on the plot may be noise.",
    action = "EMA still shows the result but marks a Warning when p is 0.05 or more."
  ),
  list(
    pattern = "^Time column",
    title = "Time column",
    what = "The time column should increase with no repeated values.",
    why = "Population models follow numbers forward through time step by step.",
    action = "EMA stops with a message if the time column has repeats."
  ),
  list(
    pattern = "^Time points per parameter",
    title = "Time points per parameter",
    what = "How many time points there are for each parameter the model estimates. 5 or more is the rule of thumb.",
    why = "Too few points make the growth rates and capacities poorly determined.",
    action = "EMA still fits the model but marks a Warning."
  ),
  list(
    pattern = "^Optimiser convergence",
    title = "Optimiser convergence",
    what = "Whether the search for the best-fitting parameters (optim) finished properly.",
    why = "If it stopped early, the parameters may not be the best ones.",
    action = "EMA still shows the fit but marks a Warning."
  ),
  list(
    pattern = "^Fit to data",
    title = "Fit to data",
    what = "How closely the model curve follows the observed population (R-squared, 0 to 1).",
    why = "A low value means the model misses much of what the population did.",
    action = "EMA still shows the fit but marks a Warning below 0.5."
  ),
  list(
    pattern = "^Residual pattern",
    title = "Residual pattern",
    what = "Whether the model's errors run in streaks over time (lag-1 autocorrelation).",
    why = "Streaks mean the model misses a systematic trend, such as a cycle or a change in conditions.",
    action = "EMA still shows the fit but marks a Warning above 0.5."
  ),
  list(
    pattern = "^Impossible predictions",
    title = "Impossible predictions",
    what = "Whether a straight-line model predicts values the response cannot take: negative counts, or probabilities below 0 or above 1.",
    why = "Then the linear model does not suit this kind of response.",
    action = "EMA still fits the model but marks a Fail. Try the abundance model (counts) or the species distribution model (0/1)."
  ),
  list(
    pattern = "convergence",
    title = "Model convergence",
    what = "Whether the fitting algorithm settled on a stable answer without warnings.",
    why = "Warnings during fitting can mean the estimates are unreliable.",
    action = "EMA still shows the result but marks a Warning and lists the warnings R gave."
  )
)

#' Help for one assumption check.
#'
#' @param check A check name from an assumptions table.
#' @param context Where it is shown: "correlation", "groups", "groups_lmm" (repeated measures, 3+ groups), "regression",
#'   "eco", or "eco_<model key>" (e.g. "eco_count"). NULL uses the default text.
#' @param metric The check's Metric text. Used for convergence rows, whose
#'   warnings are translated into plain language (see translate_r_message()).
#' @return list(title, what, why, action, note) or NULL when no entry matches.
assumption_help <- function(check, context = NULL, metric = NULL) {
  if (length(check) != 1 || is.na(check)) return(NULL)
  check <- as.character(check)
  if (length(context) != 1 || is.na(context)) context <- NULL else context <- as.character(context)
  if (length(metric) != 1 || is.na(metric)) metric <- NULL
  for (h in ASSUMPTION_HELP) {
    # useBytes: the patterns are ASCII, and a check name can hold a column or group
    # name that is not valid UTF-8 (a Latin-1 file read as UTF-8).
    if (grepl(h$pattern, check, useBytes = TRUE)) {
      action <- h$action
      if (is.list(action)) {
        keys <- c(context, if (!is.null(context) && startsWith(context, "eco_")) "eco", "default")
        hit <- intersect(keys, names(action))
        action <- action[[hit[1]]]
      }
      note <- NULL
      if (grepl("convergence", check, ignore.case = TRUE, useBytes = TRUE) && !is.null(metric)) {
        tr <- translate_r_message(metric)
        if (!is.null(tr)) note <- paste(tr$explanation, tr$fix)
      }
      return(list(title = h$title, what = h$what, why = h$why, action = action, note = note))
    }
  }
  NULL
}

#' The help as one HTML string for a popover (every piece escaped).
assumption_help_html <- function(help) {
  esc <- function(x) htmltools::htmlEscape(x)
  paste0(
    "<p class='mb-1'>", esc(help$what), "</p>",
    "<p class='mb-1'><strong>Why it matters:</strong> ", esc(help$why), "</p>",
    "<p class='mb-0'><strong>What EMA does:</strong> ", esc(help$action), "</p>",
    if (!is.null(help$note)) paste0("<p class='mt-1 mb-0'><strong>What R's warning means:</strong> ", esc(help$note), "</p>")
  )
}

# ---- Results-table column help ---------------------------------------------------
# One plain-language line per column name of the result tables (summary, post-hoc
# and extra tables), shown when a student hovers or focuses the column header.
COLUMN_HELP <- c(
  Term = "The part of the model this row is about. (Intercept) is the baseline; the other rows are predictors or group levels.",
  Estimate = "The value estimated for this row. For a predictor: how much the response changes (on the model's scale) for each 1-unit increase.",
  Std_Error = "Standard error: how precise the estimate is. Smaller means more precise; roughly, estimate +/- 2 standard errors covers the likely values.",
  Statistic = "The test statistic (t, z, W, F, ...): how far the result is from 'no effect', measured against its uncertainty.",
  P_Value = "How surprising the data would be if there were truly no effect. Below 0.05 is usually called significant. It does not say how big the effect is.",
  P_Adjusted = "A p-value corrected for making many comparisons at once, so fewer differences are found by chance.",
  DF = "Degrees of freedom: roughly the amount of independent information behind the test (observations minus things estimated).",
  Df = "Degrees of freedom: roughly the amount of independent information behind the test (observations minus things estimated).",
  Test = "The test that was run.",
  Method = "The method that was used.",
  N = "Number of observations used.",
  CI_95_Lower = "Lower end of the 95% confidence interval: the range of values that fit the data well. For a ratio, an interval that includes 1 means no clear effect.",
  CI_95_Upper = "Upper end of the 95% confidence interval: the range of values that fit the data well. For a ratio, an interval that includes 1 means no clear effect.",
  Odds_Ratio = "How the odds of a 1 (e.g. presence) are multiplied for each 1-unit increase in the predictor. Above 1 = more likely, below 1 = less likely, 1 = no effect. On the (Intercept) row it is not a ratio but the baseline odds (when every predictor is 0 or at its first category).",
  Rate_Ratio = "How the expected count is multiplied for each 1-unit increase in the predictor: 1.2 = 20% more, 0.8 = 20% fewer, 1 = no effect. On the (Intercept) row it is not a ratio but the baseline expected count (when every predictor is 0 or at its first category). On zero-inflation rows it is the odds of an extra zero instead.",
  Multiplier = "How the expected value of the response is multiplied for each 1-unit increase in the predictor. 1 = no effect. On the (Intercept) row it is not a ratio but the baseline expected value (when every predictor is 0 or at its first category).",
  Sum_Sq = "Sum of squares: the amount of variation this row accounts for.",
  Mean_Sq = "Mean square: the sum of squares divided by its degrees of freedom.",
  F_Value = "F statistic: the variation explained by this row compared with the unexplained variation. Larger = stronger evidence.",
  F = "F statistic: the variation explained by this row compared with the unexplained variation. Larger = stronger evidence.",
  Mean_Difference = "The average within-unit difference (first group minus second group).",
  N_Pairs = "Number of units measured in both groups.",
  Comparison = "The two groups being compared.",
  Difference = "Difference in means between the two groups (first minus second).",
  Group = "The group (category).",
  Mean = "Average value in the group.",
  SD = "Standard deviation: how spread out the values are around the mean.",
  Median = "Middle value of the group: half the values are above it, half below.",
  Variable = "An environmental variable fitted onto the ordination.",
  Type = "Whether the variable is a number (drawn as an arrow) or a category.",
  R2 = "How strongly the variable lines up with the positions of the sites in the ordination (0 = not at all, 1 = perfectly).",
  Species = "The species (a column of the community data).",
  NMDS1 = "Position on the first NMDS axis. Species or sites close together have a similar composition.",
  NMDS2 = "Position on the second NMDS axis. Species or sites close together have a similar composition.",
  Inertia = "Amount of variation in the community data (in total, or the part this row explains).",
  Proportion = "Share of the total inertia (variation) in the community data.",
  Component = "Constrained = variation explained by the environmental variables; Unconstrained = variation left over.",
  Model = "The candidate model.",
  Parameters = "Number of parameters the model estimates. More parameters fit more closely but risk overfitting.",
  AIC = "Akaike information criterion: lower is better. It rewards a good fit and penalises extra parameters.",
  Delta_AIC = "AIC minus the lowest AIC. Under 2 means about as good as the best model.",
  Predicted_Zeros = "Number of zero counts the model expects. Compare it with the number of zeros observed.",
  Chosen = "The model the app picked: the lowest AIC, unless a simpler model is within 2 AIC units.",
  Parameter = "Name of the model parameter.",
  Meaning = "What the parameter means ecologically.",
  Population = "Which population (column) the row describes.",
  R_Squared = "Share of the variation in the observed values that the fitted curve reproduces: 1 = perfect, 0 or below = no better than the mean value.",
  RMSE = "Root mean squared error: the typical distance between the observed values and the fitted curve, in the data's units.",
  Lag1_Autocorrelation = "Correlation of each residual with the next one in time. Near 0 is good; strongly positive means runs of over- and under-prediction.",
  Measure = "A summary measure of the model.",
  Value = "The value of that measure.",
  EDF = "Effective degrees of freedom of a smooth curve: 1 = a straight line, higher = more wiggly.",
  Ref_DF = "Reference degrees of freedom used to test the smooth curve."
)

#' The help line for a result-table column, or NA when there is none.
column_help <- function(col) {
  if (length(col) != 1 || !is.character(col) || is.na(col) || !col %in% names(COLUMN_HELP)) return(NA_character_)
  unname(COLUMN_HELP[[col]])
}

# ---- "How to read this plot" -------------------------------------------------------
#' One or two plain sentences under the main result plot. `res` is a result list;
#' `eco` says whether it came from the Ecological Models tab (some keys exist in both).
#' Returns NULL when there is no caption for the method.
plot_reading_guide <- function(res, eco = FALSE) {
  if (!is.list(res)) return(NULL)
  key <- res$method_key
  if (!is.character(key) || length(key) != 1 || is.na(key)) return(NULL)
  code <- paste(res$r_code %||% "", collapse = "\n")
  if (eco) {
    return(switch(key,
      nmds = "Each point is a site: sites close together have a similar species composition. Species names sit where they are most abundant; arrows point the way an environmental variable increases.",
      rda = , cca = "Each point is a site and each name a species; sites close together have a similar composition. Arrows show the environmental variables: a longer arrow is more strongly linked to the community.",
      sdm = "The line is the predicted probability of presence and the band its 95% confidence interval. The grey dots at 0 and 1 are the observed absences and presences.",
      logistic = "Dots are the observed population sizes; the line is the fitted logistic growth curve. The dashed line is the carrying capacity K, where growth levels off.",
      lotka_volterra = "Dots are the observed densities and lines the fitted predator-prey model. Look for whether the fitted cycles follow the rises and falls of the data.",
      gam = , gamm = "The line is the fitted smooth curve with its 95% confidence band; grey points are the observed data. Other predictors are held at a typical value.",
      lm = if (grepl("fitted_value <- predict", code, fixed = TRUE)) plot_guide_observed_fitted() else plot_guide_line(),
      if (key %in% c("poisson", "negbin", "nb", "zinb") || startsWith(key, "glmm_")) {
        "Grey bars show how many samples had each count. The coloured lines show how many each candidate model expects: the better model follows the bars, especially at 0."
      }
    ))
  }
  switch(key,
    pearson = "Each dot is one observation. The line is the best straight line with its 95% confidence band: Pearson's r measures how closely the dots follow it.",
    spearman = , kendall = "Each dot is one observation. The flexible curve shows the trend: a rank correlation asks whether one variable tends to rise (or fall) as the other rises, not whether the trend is straight.",
    student_t = , welch_t = , anova = , welch_anova = , mann_whitney = , kruskal =
      "Each dot is one observation. The box covers the middle 50% of the values and the line inside it is the median; the whiskers reach the rest, apart from unusual values.",
    paired_t = , paired_wilcoxon = , lmm = , glmm_binomial = , glmm_poisson = , glmm_nb =
      if (grepl("aes\\(group = ", code)) {
        "Each grey line joins the measurements of one unit, so you can see whether most units go up or down. The boxes summarise each group (middle 50% and median)."
      } else if (grepl("fitted_value <- predict", code, fixed = TRUE)) plot_guide_observed_fitted(),
    if (grepl("fitted_value <- predict", code, fixed = TRUE)) plot_guide_observed_fitted() else plot_guide_line()
  )
}

plot_guide_line <- function() {
  "Each dot is one observation. The line is the fitted model and the shaded band its 95% confidence interval: where the band is narrow, the model is sure of the trend."
}

plot_guide_observed_fitted <- function() {
  "Each dot is one observation, placed by what the model predicts (x) and what was measured (y). Dots close to the dashed line are predicted well; with several predictors this replaces a single trend line."
}
