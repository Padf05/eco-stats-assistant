# mixed_models.R
# Shared helpers for mixed models (LMM / GLMM with lme4 or glmmTMB) and for
# GAM / GAMM (mgcv). Used by stats_engine.R and eco_models.R.
#
# A random effect (for example `(1 | site)` or `s(site, bs = "re")`) gives every
# site, plot or individual its own baseline. It is how a model handles
# repeated measurements of the same units, which would otherwise be treated as
# independent (pseudo-replication).
# Pure functions only: no reactivity, no `input$`.

#' Fewer groups than this make a random-effect variance hard to estimate.
RE_MIN_GROUPS <- 5

#' Check a grouping column for a random effect and turn it into a factor.
#' `role_cols` are the response and predictors, which it must differ from.
prepare_random_effect <- function(d, group_col, role_cols, what = "random effect") {
  if (length(group_col) != 1 || is.na(group_col) || !group_col %in% names(d)) {
    validation_error(sprintf("The %s column was not found in the data.", what))
  }
  if (group_col %in% role_cols) {
    validation_error(sprintf("The %s column ('%s') must be different from the response and the predictors.", what, group_col))
  }
  d[[group_col]] <- factor(d[[group_col]])
  k <- nlevels(d[[group_col]])
  if (k < 2) {
    validation_error(sprintf("'%s' has only one value in the rows used, so there are no groups to give their own baseline. Choose 'None' for the %s.", group_col, what))
  }
  if (k >= nrow(d)) {
    validation_error(sprintf("Every '%s' value appears only once, so there are no repeated measurements to group. Pick the column that names the sites, plots or individuals sampled more than once, or choose 'None'.", group_col))
  }
  d
}

#' Generated code that turns the grouping column into a factor.
random_effect_factor_code <- function(group_col) {
  sprintf("df_clean$%s <- factor(df_clean$%s)   # the sites / units that were measured repeatedly", r_name(group_col), r_name(group_col))
}

#' Row: how many groups the random effect has.
re_groups_row <- function(d, group_col) {
  per <- table(d[[group_col]])
  k <- length(per)
  assumption_row(sprintf("Random effect: number of groups (%s)", group_col),
                 sprintf("%d groups with %d to %d rows each (%d or more groups recommended)", k, min(per), max(per), RE_MIN_GROUPS),
                 NA, if (k >= RE_MIN_GROUPS) "Pass" else "Warning")
}

#' Standard deviation of the random intercept for `group_col` (NA if unknown).
re_sd <- function(fit, group_col) {
  out <- tryCatch({
    if (inherits(fit, "glmmTMB")) {
      vc <- glmmTMB::VarCorr(fit)$cond[[group_col]]
      unname(attr(vc, "stddev")[1])
    } else if (inherits(fit, "merMod")) {
      vc <- as.data.frame(lme4::VarCorr(fit))
      vc$sdcor[vc$grp == group_col][1]
    } else if (inherits(fit, "gam")) {
      vc <- NULL
      utils::capture.output(vc <- mgcv::gam.vcomp(fit))
      if (is.list(vc)) vc <- if (is.matrix(vc$vc)) vc$vc else vc$all   # newer mgcv: list; $all has no names
      if (is.matrix(vc)) unname(vc[sprintf("s(%s)", group_col), "std.dev"]) else unname(vc[sprintf("s(%s)", group_col)])
    } else NA_real_
  }, error = function(e) NA_real_)
  if (length(out) != 1) NA_real_ else as.numeric(out)
}

#' Is the random-effect variance (practically) zero? That is a singular fit.
#' mgcv and glmmTMB shrink a useless random effect towards 0 without reaching it exactly,
#' so an SD below 1% of the residual SD (Gaussian) or below 0.01 on the link scale counts.
re_singular <- function(fit, sd_value) {
  if (inherits(fit, "merMod")) return(isTRUE(lme4::isSingular(fit)))
  if (is.na(sd_value)) return(TRUE)
  scale <- tryCatch({
    if (inherits(fit, "gam") && identical(fit$family$family, "gaussian")) sqrt(fit$sig2)
    else if (inherits(fit, "glmmTMB") && identical(stats::family(fit)$family, "gaussian")) stats::sigma(fit)
    else 1
  }, error = function(e) 1)
  sd_value < 0.01 * scale
}

#' Row: the size of the random effect, flagging a singular fit.
re_variance_row <- function(fit, group_col, scale_note = "") {
  s <- re_sd(fit, group_col)
  sing <- re_singular(fit, s)
  metric <- if (is.na(s)) {
    "Could not be estimated"
  } else if (sing) {
    sprintf("SD between groups = %.3f%s: about 0 (singular fit), the groups barely differ once the predictors are known", s, scale_note)
  } else {
    sprintf("SD between groups = %.3f%s", s, scale_note)
  }
  assumption_row(sprintf("Random-effect variance (%s)", group_col), metric, NA, if (sing) "Warning" else "Pass")
}

#' The control argument written into scripts when the second optimiser is used.
ZI_BFGS_CONTROL_CODE <- "control = glmmTMB::glmmTMBControl(optimizer = optim, optArgs = list(method = \"BFGS\"), optCtrl = list(maxit = 1000))"

#' TRUE when a glmmTMB fit can be trusted: positive-definite Hessian and a finite AIC.
glmmtmb_ok <- function(fit) {
  inherits(fit, "glmmTMB") && isTRUE(fit$sdr$pdHess) && is.finite(stats::AIC(fit))
}

#' Fit a glmmTMB model, retrying with a second optimiser when the first one fails.
#'
#' glmmTMB's default optimiser (nlminb) often cannot finish cleanly on a zero-inflated
#' model whose extra parameters drift to their limits (zero-inflation -> 0, theta -> Inf),
#' for example when the counts are no more spread out than a Poisson model expects: the
#' likelihood is flat there, and more iterations do not help. optim's BFGS method stops at
#' a usable point on that flat ridge (same log-likelihood, positive-definite Hessian), which
#' is all the AIC comparison needs; the zi and dispersion SEs of such a fit mean little.
#' Returns capture_warnings() output plus `bfgs` (TRUE when the second optimiser was
#' used, so the script can show the same control setting), or NULL when no fit can be trusted.
fit_glmmtmb_robust <- function(fml, family, data, ziformula = ~0) {
  try_fit <- function(control) {
    tryCatch(capture_warnings(glmmTMB::glmmTMB(fml, ziformula = ziformula, family = family, data = data, control = control)),
             error = function(e) NULL)
  }
  first <- try_fit(glmmTMB::glmmTMBControl())
  if (!is.null(first) && glmmtmb_ok(first$value) && length(first$warnings) == 0) return(c(first, bfgs = FALSE))
  second <- try_fit(glmmTMB::glmmTMBControl(optimizer = stats::optim, optArgs = list(method = "BFGS"), optCtrl = list(maxit = 1000)))
  if (!is.null(second) && glmmtmb_ok(second$value)) return(c(second, bfgs = TRUE))
  if (!is.null(first) && glmmtmb_ok(first$value)) return(c(first, bfgs = FALSE))
  NULL
}

#' glmmTMB reports an unreliable fit through its Hessian instead of a warning.
glmmtmb_warnings <- function(fit, warns = character(0)) {
  if (inherits(fit, "glmmTMB") && !isTRUE(fit$sdr$pdHess)) {
    warns <- c(warns, "Model convergence problem: non-positive-definite Hessian (standard errors are unreliable)")
  }
  unique(warns)
}

#' Rows from DHARMa simulated residuals: uniformity and dispersion.
#' Returns NULL when DHARMa is missing or cannot simulate from this model. In the browser
#' (Shinylive), where DHARMa cannot load, a Warning row says the check was skipped.
dharma_rows <- function(fit, seed = 2026) {
  if (!has_pkg("DHARMa")) {
    if (!in_browser()) return(NULL)
    return(assumption_row("Simulated residuals (DHARMa)", "Not checked: DHARMa is not available in the browser version; run EMA in RStudio for this check",
                          NA, "Warning"))
  }
  tryCatch({
    set.seed(seed)
    sim <- DHARMa::simulateResiduals(fit, n = 250)
    u <- suppressWarnings(DHARMa::testUniformity(sim, plot = FALSE))
    dsp <- suppressWarnings(DHARMa::testDispersion(sim, plot = FALSE))
    rbind(
      assumption_row("Simulated residuals: uniformity (DHARMa)", sprintf("KS test D = %.3f", unname(u$statistic)), u$p.value,
                     if (u$p.value >= 0.05) "Pass" else "Warning"),
      assumption_row("Simulated residuals: dispersion (DHARMa)", sprintf("dispersion ratio = %.2f (1 = as expected)", unname(dsp$statistic)),
                     dsp$p.value, if (dsp$p.value >= 0.05) "Pass" else "Warning")
    )
  }, error = function(e) NULL)
}

#' Generated code for the DHARMa checks above.
dharma_code <- function(fit_name = "fit", seed = 2026) {
  c("# Simulated (DHARMa) residuals work for any GLM or GLMM: if the model fits, they are spread evenly between 0 and 1.",
    sprintf("set.seed(%d)", seed),
    sprintf("sim_check <- DHARMa::simulateResiduals(%s, n = 250)", fit_name),
    "DHARMa::testUniformity(sim_check, plot = FALSE)   # p >= 0.05: residuals look as the model expects",
    "DHARMa::testDispersion(sim_check, plot = FALSE)   # p >= 0.05: no extra (or too little) spread")
}

#' Coefficient table of a glmmTMB model (conditional part, plus zero-inflation if any).
glmmtmb_coef_table <- function(fit, exp_label = NULL) {
  cf <- summary(fit)$coefficients
  tab <- coef_table(cf$cond, exp_label = exp_label)
  if (!is.null(cf$zi)) {
    tab <- rbind(tab, within(coef_table(cf$zi, exp_label = exp_label), Term <- paste("Zero-inflation:", Term)))
  }
  tab
}

#' Pearson chi-squared / residual df of a fitted model (dispersion).
pearson_dispersion <- function(fit) {
  r <- stats::residuals(fit, type = "pearson")
  sum(r^2) / stats::df.residual(fit)
}

#' Likelihood-ratio test between two nested models: list(chisq, df, p).
lr_test <- function(null_fit, full_fit) {
  ll0 <- stats::logLik(null_fit)
  ll1 <- stats::logLik(full_fit)
  chisq <- max(0, 2 * (as.numeric(ll1) - as.numeric(ll0)))
  df <- attr(ll1, "df") - attr(ll0, "df")
  list(chisq = chisq, df = df, p = stats::pchisq(chisq, df, lower.tail = FALSE))
}

#' Plain-English sentence on what the random effect does, for rationales.
re_rationale <- function(group_col, k) {
  sprintf("Rows that share a '%s' (%d groups) are not independent, so '%s' was added as a random effect: each group gets its own baseline, and the effects of the predictors are estimated within groups instead of treating repeated samples as new, independent units (pseudo-replication).",
          group_col, k, group_col)
}

#' Columns that could name repeatedly sampled units (sites, plots, individuals),
#' best guess first: a name like site/plot/id, or text with 6+ groups that all repeat.
random_effect_columns <- function(df) {
  n <- nrow(df)
  ok <- vapply(names(df), function(cl) {
    x <- df[[cl]][!is.na(df[[cl]])]
    if (length(x) < 6) return(FALSE)
    if (is.numeric(x) && any(abs(x - round(x)) > 1e-8)) return(FALSE)
    tab <- table(x)
    k <- length(tab)
    k >= 3 && k <= length(x) / 2 && min(tab) >= 2
  }, logical(1))
  cand <- names(df)[ok]
  if (length(cand) == 0) return(character(0))
  named <- grepl("site|plot|^id$|_id$|^id_|individual|animal|transect|block|quadrat|station|tree|nest|pond|lake|stream_id|subject",
                 cand, ignore.case = TRUE)
  text_like <- vapply(df[cand], function(x) is.character(x) || is.factor(x), logical(1))
  k <- vapply(df[cand], function(x) length(unique(x[!is.na(x)])), numeric(1))
  # A name that says "site" or "id" is the strongest hint; otherwise text with 6+ groups
  # (fewer text groups, like 4 management types, are usually a treatment: a fixed effect).
  keep <- named | (text_like & k >= 6)
  cand <- cand[keep]
  named <- named[keep]
  cand[order(!named, seq_along(cand))]
}
