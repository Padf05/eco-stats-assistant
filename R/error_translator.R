# R/error_translator.R: turn R's error and warning messages into plain language.
#
# A pattern table: each entry matches a raw R message (case-insensitive regex)
# and gives a short title, what it means, and how to fix it. The app always
# shows the original message underneath, so nothing is hidden.
# Pure R: no Shiny reactivity here.

R_MESSAGE_TABLE <- list(
  list(
    pattern = "contrasts can be applied only to factors with 2 or more levels",
    title = "A grouping column has only one category",
    explanation = "One of the text (category) columns you chose has just one value in the rows used, so there is nothing to compare it against. This often happens after rows with missing values are left out.",
    fix = "Pick a grouping column with at least two categories, or check that the other columns are not blank in most rows."
  ),
  list(
    pattern = "0 \\(non-NA\\) cases|no complete cases|no non-missing",
    title = "No complete rows",
    explanation = "Every row has a blank (missing value) in at least one of the columns you chose, so no row could be used.",
    fix = "Choose columns with fewer blanks. If blanks are written as text like 'n/a' or '-', list them under 'NA strings' in the import dialog."
  ),
  list(
    pattern = "there is no package called",
    title = "An R package is missing",
    explanation = "This step needs an R package that is not installed on this computer.",
    fix = "Close the app, run install.packages(\"name\") in R with the package name from the message below, then start the app again."
  ),
  list(
    pattern = "object '[^']*' not found",
    title = "R could not find a name",
    explanation = "R looked for a column or object with this name and could not find it. Column names with spaces or unusual characters often cause this, as does a dataset that changed since the columns were picked.",
    fix = "Pick the columns again. If a column name has spaces or symbols, rename it in your spreadsheet (for example soil_pH instead of 'soil pH (%)') and re-upload."
  ),
  list(
    pattern = "undefined columns selected|subscript out of bounds",
    title = "A column is missing",
    explanation = "A column the analysis asked for is not in the data, often because the dataset changed after the columns were picked.",
    fix = "Pick the columns again from the lists in the sidebar."
  ),
  list(
    pattern = "missing value where TRUE/FALSE needed",
    title = "A missing or impossible value got in the way",
    explanation = "R needed a yes/no answer but got a missing value (NA) instead. This usually means a column is empty, has the same value everywhere, or produced an impossible number such as dividing by zero.",
    fix = "Check the chosen columns for blanks and for columns where every value is the same, and pick different columns if so."
  ),
  list(
    pattern = "non-numeric argument|must be numeric|invalid 'type' \\(character\\)|is not numeric|requires numeric",
    title = "Text found where a number was expected",
    explanation = "A column that should hold numbers contains text, so R cannot do arithmetic with it. Common causes are words like 'n/a', units typed next to numbers (e.g. '12 cm'), or commas used as decimal marks.",
    fix = "Open the import dialog and check the decimal mark and 'NA strings', or clean the column in your spreadsheet so it holds only numbers."
  ),
  list(
    pattern = "NA/NaN/Inf in|infinite or missing values|non-finite|missing or infinite",
    title = "Infinite or missing values in the calculation",
    explanation = "A calculation produced or received an infinite or undefined number, for example the log of zero or a division by zero.",
    fix = "Look for zeros, negative values or 'Inf' in the chosen columns. Remove or recode them, or choose a model that allows zeros."
  ),
  # Mixed models and GAMs: these come before the general Hessian / convergence entries.
  list(
    pattern = "number of levels of each grouping factor must be|grouping factors must have > 1 sampled level|number of observations .* number of random effects",
    title = "The random-effect column does not form groups",
    explanation = "A random effect needs groups with several rows each (for example 12 sites sampled 9 times). This column has a different value in (almost) every row, or only one value.",
    fix = "Pick the column that names the repeatedly sampled sites, plots or individuals, or choose 'None' for the random effect."
  ),
  list(
    pattern = "Model failed to converge with max\\|grad\\||degenerate +Hessian|false convergence|Model is nearly unidentifiable",
    title = "The mixed model did not settle on an answer",
    explanation = "The fitting algorithm for the mixed model stopped before it was sure it had the best answer. This often happens when predictors are on very different scales, or when the random effect has few groups.",
    fix = "Rescale large predictors (for example metres to kilometres), use fewer predictors, or check that the random-effect column has at least about 5 groups."
  ),
  list(
    pattern = "more coefficients than data|fewer unique covariate combinations than specified maximum degrees of freedom",
    title = "Too little data for this smooth curve",
    explanation = "A smooth curve s(x) needs enough different x values (and rows) to bend. This predictor has too few distinct values for the flexibility (k) asked for.",
    fix = "Use a smaller k in s(x, k = ...), keep this predictor as a straight-line term, or collect data at more x values."
  ),
  list(
    pattern = "k-index|basis dimension",
    title = "The smooth curve may be too stiff",
    explanation = "mgcv's check suggests the smooth was not given enough flexibility (k) to follow the data.",
    fix = "Raise k in s(x, k = ...) (for example from 10 to 20) and refit; if the edf stays well below k, the curve was flexible enough."
  ),
  list(
    pattern = "boundary \\(singular\\) fit|isSingular",
    title = "The random effect is too small to estimate",
    explanation = "The mixed model estimated almost no difference between the repeated units (sites, plots or individuals), so that part of the model collapsed to zero. The rest of the result can still be read.",
    fix = "This is common with few units. Treat it as a hint the random effect is not needed: collect more units, or fit the model without the random effect (or paired ID) and compare."
  ),
  list(
    pattern = "fitted probabilities numerically 0 or 1",
    title = "A predictor perfectly separates 0s and 1s",
    explanation = "For some sites the model is completely sure of the outcome, usually because one predictor splits presences from absences perfectly. Estimates and p-values for that predictor are unreliable.",
    fix = "Treat that predictor's estimate with caution, use fewer predictors, or collect data across a wider range."
  ),
  list(
    pattern = "singular gradient",
    title = "The curve could not be fitted",
    explanation = "The fitting algorithm could not find a direction that improves the curve, usually because the data do not show the shape the model expects or the starting values were far off.",
    fix = "Check that the data really show the expected pattern (e.g. growth levelling off), or add more data points."
  ),
  list(
    pattern = "non-positive-definite Hessian|Hessian",
    title = "The model is too complex for these data",
    explanation = "The fitting algorithm could not measure how certain its estimates are. The model probably has more parts than the data can support.",
    fix = "Use fewer predictors, merge rare categories, or try a simpler model."
  ),
  # Before the convergence entry: deSolve messages such as "the corrector convergence
  # failed repeatedly" are about the ODE solver, not a regression fit.
  list(
    pattern = "lsoda|dlsoda|step size|excess work done|integration",
    title = "The population model blew up",
    explanation = "While trying parameter values, the population equations produced numbers that grew too fast or crashed, so the solver stopped.",
    fix = "Check that the time and population columns are right, and that populations are measured on a sensible scale."
  ),
  list(
    pattern = "did not converge|failed to converge|not converge|convergence|iteration limit|alternation limit",
    title = "The model did not settle on an answer",
    explanation = "The fitting algorithm stopped before it found a stable solution, so the estimates may be unreliable.",
    fix = "Try fewer predictors, check for extreme values, or rescale predictors with very large numbers (e.g. metres to kilometres)."
  ),
  list(
    pattern = "system is (exactly|computationally) singular|singular matrix|aliased coefficients|Lapack routine",
    title = "Two predictors carry the same information",
    explanation = "At least one predictor is an exact copy, or an exact combination, of others, so R cannot separate their effects.",
    fix = "Drop one of the overlapping predictors (for example keep altitude or temperature, not both)."
  ),
  list(
    pattern = "essentially constant|all .*values are identical|standard deviation is zero|zero variance|is constant",
    title = "A column has no variation",
    explanation = "A column has the same value in every row used, so there is nothing to compare or explain.",
    fix = "Pick a column whose values change between rows."
  ),
  list(
    pattern = "not enough|too few|sample size must be between|insufficient|at least \\d+ (non-missing |complete )?(observations|values|rows)",
    title = "Too few observations",
    explanation = "There are not enough rows with values for this test or model.",
    fix = "Collect more data, use fewer predictors, or pick columns with fewer blanks."
  ),
  list(
    pattern = "variable lengths differ|replacement has \\d+ rows?, data has|arguments imply differing number of rows",
    title = "Columns of different lengths",
    explanation = "R tried to line up columns that do not have the same number of rows.",
    fix = "Pick the columns again. If the problem stays, re-upload the file and check it in the import preview."
  ),
  list(
    pattern = "row sums|empty rows|all row sums must be|some species|have no species|empty site",
    title = "Some sites have no individuals",
    explanation = "At least one site (row) has zero for every species, and community methods cannot compare an empty site.",
    fix = "Remove the empty sites, or pick species columns that are recorded at every site."
  ),
  list(
    pattern = "invalid multibyte|utf8towcs|invalid input .* in|invalid UTF-8|embedded nul",
    title = "Unreadable characters in the file",
    explanation = "The file contains characters (often accents like a, e or c with marks) saved in an encoding R did not expect.",
    fix = "In the import dialog, change the encoding (try latin1), or save the file as 'CSV UTF-8' from your spreadsheet program."
  ),
  list(
    pattern = "more columns than column names|did not have \\d+ elements|duplicate 'row.names'|incomplete final line",
    title = "The file was split into columns incorrectly",
    explanation = "R could not match values to columns, usually because the delimiter (comma, semicolon or tab) was guessed wrong.",
    fix = "Open the import dialog and try another delimiter until the preview shows one value per column."
  ),
  list(
    pattern = "cannot allocate vector|memory",
    title = "Not enough memory",
    explanation = "The calculation needs more memory than this computer has free.",
    fix = "Close other programs, or use fewer columns or rows."
  )
)

#' Match a raw R message against the pattern table.
#' @return list(title, explanation, fix) or NULL when nothing matches.
translate_r_message <- function(msg) {
  if (is.null(msg) || length(msg) == 0) return(NULL)
  msg <- paste(as.character(msg), collapse = "\n")
  if (is.na(msg) || !nzchar(msg)) return(NULL)
  for (entry in R_MESSAGE_TABLE) {
    hit <- tryCatch(grepl(entry$pattern, msg, ignore.case = TRUE), error = function(e) FALSE,
                    warning = function(w) grepl(entry$pattern, msg, ignore.case = TRUE, useBytes = TRUE))
    if (isTRUE(hit)) return(entry[c("title", "explanation", "fix")])
  }
  NULL
}

GENERIC_ERROR <- list(
  title = "R could not finish this analysis",
  explanation = "Something in the chosen columns stopped R. EMA does not have a plain-language explanation for this message yet.",
  fix = "Check the chosen columns for blanks, text in number columns, or a column with only one value, then try other columns. The original message below may help, or show it to your teacher."
)

#' Plain-language version of an error from an analysis or a model.
#'
#' EMA's own validation errors (class "eco_validation_error") are already plain
#' language and are shown as they are, unless they wrap a raw R message
#' (field `r_message`), which is then translated too.
#'
#' @param e A condition, or a message string.
#' @return list(title, explanation, fix, note, original, known):
#'   note = EMA's own message to show as well (or NULL); original = the R
#'   message to show in the "Original R message" block (or NULL when there is
#'   none); known = whether the pattern table recognised it.
translate_r_error <- function(e) {
  is_cond <- inherits(e, "condition")
  msg <- if (is_cond) conditionMessage(e) else paste(as.character(e), collapse = "\n")
  if (length(msg) == 0 || is.na(msg)) msg <- ""
  validation <- is_cond && inherits(e, "eco_validation_error")
  raw <- if (validation) e$r_message else msg
  if (validation && !is.null(raw)) {
    raw <- as.character(raw)
    raw <- paste(raw[!is.na(raw)], collapse = "\n")
    if (!nzchar(raw)) raw <- NULL
  }
  if (validation && is.null(raw)) {
    return(list(title = "EMA cannot run this yet", explanation = msg, fix = NULL, note = NULL,
                original = NULL, known = TRUE))
  }
  tr <- translate_r_message(raw)
  known <- !is.null(tr)
  if (!known) tr <- GENERIC_ERROR
  note <- NULL
  if (validation) {
    # EMA's own words around the raw message (e.g. the model ranking), without repeating it.
    strip <- function(bytes) {
      n <- sub(raw, "", msg, fixed = TRUE, useBytes = bytes)
      n <- gsub(" \\(\\)", "", n, useBytes = bytes)
      trimws(gsub(":[ \t]*(\n|$)", ".\\1", n, useBytes = bytes))
    }
    # Byte-wise retry: the messages can hold column names that are not valid UTF-8.
    note <- tryCatch(strip(FALSE), error = function(err) tryCatch(strip(TRUE), error = function(err2) msg))
    if (length(note) != 1 || is.na(note) || !nzchar(note)) note <- NULL
  }
  list(title = tr$title, explanation = tr$explanation, fix = tr$fix,
       note = note,
       original = if (validation) raw else msg,
       known = known)
}

#' One-line plain version for small spaces such as notifications.
error_one_liner <- function(e) {
  tr <- translate_r_error(e)
  if (is.null(tr$fix)) return(tr$explanation)
  paste0(tr$title, ". ", tr$fix)
}
