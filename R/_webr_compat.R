# _webr_compat.R
# Browser-only fixes (Shinylive / webR on GitHub Pages). Does nothing in RStudio.
# Sourced before every other file in R/ (the leading underscore sorts it first).
#
# glmmTMB: the browser package store (repo.r-wasm.org) has glmmTMB 1.1.15 but only TMB
# 1.9.11, while glmmTMB asks for TMB >= 1.9.23. R then refuses to load glmmTMB at all, so
# every glmmTMB model (zero-inflated, negative binomial GLMM, random effects) fell back or
# failed in the browser. The browser's glmmTMB was built against newer TMB headers, so it
# warns about a version mismatch when it loads (has_pkg() hides that), but its fits match
# desktop R (log-likelihood, estimates, standard errors, random-effect SDs, predictions).
# This makes a private copy of glmmTMB's description (the rest of the package is linked,
# not copied) without that minimum, and puts it first on the library path.

if (identical(R.version$os, "emscripten")) local({
  relax_import_minimum <- function(pkg, dep) {
    src <- tryCatch(find.package(pkg, quiet = TRUE), error = function(e) character(0))
    if (length(src) == 0 || pkg %in% loadedNamespaces()) return(invisible(FALSE))
    info <- tryCatch(readRDS(file.path(src, "Meta", "package.rds")), error = function(e) NULL)
    ver <- info$Imports[[dep]]$version
    if (is.null(ver)) return(invisible(FALSE))
    have <- tryCatch(utils::packageVersion(dep), error = function(e) NULL)
    if (is.null(have) || have >= ver) return(invisible(FALSE))   # nothing to fix

    lib <- file.path(tempdir(), "ema_webr_lib")
    dst <- file.path(lib, pkg)
    dir.create(dst, recursive = TRUE, showWarnings = FALSE)
    for (item in list.files(src, all.files = TRUE, no.. = TRUE)) {
      if (item %in% c("Meta", "DESCRIPTION")) next
      to <- file.path(dst, item)
      linked <- suppressWarnings(file.symlink(file.path(src, item), to))
      if (!isTRUE(linked)) file.copy(file.path(src, item), dst, recursive = TRUE)
    }
    file.copy(file.path(src, "Meta"), dst, recursive = TRUE)
    file.copy(file.path(src, "DESCRIPTION"), dst)

    info$Imports[[dep]] <- list(name = dep)
    saveRDS(info, file.path(dst, "Meta", "package.rds"))
    desc <- readLines(file.path(dst, "DESCRIPTION"), warn = FALSE)
    desc <- gsub(sprintf("%s \\(>= ?[0-9.-]+\\)", dep), dep, desc)
    writeLines(desc, file.path(dst, "DESCRIPTION"))

    .libPaths(c(lib, .libPaths()))
    invisible(TRUE)
  }
  try(relax_import_minimum("glmmTMB", "TMB"), silent = TRUE)
})

# Text sorting: in the browser R compares text byte by byte (capitals before lower case,
# accented letters after z), while RStudio sorts like a dictionary (Portuguese and English
# Windows: a, A, agua, Agua, água, b, ..., évora, Évora, Faro). Sorting decides the order of
# factor levels, so it decides the reference group in ANOVA and regression tables, the order
# of groups in plots and tables, and the order of library() lines in the exported script.
# sort() and order() on plain text therefore use a dictionary-style key in the browser:
# letters ignoring case and accents first, then accents, then lower case before upper case;
# spaces and symbols before digits before letters. Only sort() and order() (and so
# factor(), table(), split(), ggplot axes...) are changed: rank(), sort.list(), xtfrm() and
# text comparisons with < still use byte order; EMA does not use them on text.
ema_collation_key <- function(x) {
  accented <- "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u00f8\u0142"
  plain    <- "aaaaaaceeeeiiiinooooouuuuyyol"
  upper_acc <- toupper(accented)
  key <- enc2utf8(x)
  # Spaces and symbols sort before digits and letters, in the order RStudio on Windows uses
  # (checked on the reference PC): ' - space, no-break space, then the other symbols.
  symbols <- c("'", "-", " ", "\u00a0", "!", "\"", "#", "$", "%", "&", "(", ")", "*", ",", ".", "/",
               ":", ";", "?", "@", "[", "\\", "]", "^", "_", "`", "{", "|", "}", "~", "+", "<",
               "=", ">", "\u00b0", "\u00b5")
  ranks <- c(0:9, LETTERS)
  mark <- function(s) {
    for (i in seq_along(symbols)) s <- gsub(symbols[i], paste0("\002", ranks[i]), s, fixed = TRUE)
    s
  }
  low <- tolower(key)
  # Letters that expand (ae, oe, ss) only differ from their spelled-out form at the accent level.
  base_letters <- chartr(accented, plain, low)
  for (pair in list(c("\u00e6", "ae"), c("\u0153", "oe"), c("\u00df", "ss")))
    base_letters <- gsub(pair[1], pair[2], base_letters, fixed = TRUE)
  primary <- mark(base_letters)
  secondary <- mark(low)
  # Lower case first on ties: swap case so lower-case letters compare as the smaller ones.
  az <- paste(letters, collapse = "")
  AZ <- paste(LETTERS, collapse = "")
  tertiary <- mark(chartr(paste0(az, AZ, accented, upper_acc), paste0(AZ, az, upper_acc, accented), key))
  out <- paste(primary, secondary, tertiary, sep = "\001")
  out[is.na(x)] <- NA_character_
  out
}

if (identical(R.version$os, "emscripten") && is.null(getOption("ema.collation_patched"))) local({
  base_sort_int <- base::sort.int
  base_order <- base::order
  collation_key <- ema_collation_key
  plain_text <- function(v) is.character(v) && !is.object(v)

  ema_order <- function(..., na.last = TRUE, decreasing = FALSE, method = c("auto", "shell", "radix")) {
    z <- list(...)
    method <- match.arg(method)
    if (method != "radix" && length(z) > 0 && any(vapply(z, plain_text, logical(1)))) {
      keyed <- tryCatch(lapply(z, function(v) if (plain_text(v)) collation_key(v) else v),
                        error = function(e) NULL)   # e.g. text that is not valid UTF-8
      if (!is.null(keyed))
        return(do.call(base_order, c(keyed, list(na.last = na.last, decreasing = decreasing, method = "radix"))))
    }
    base_order(..., na.last = na.last, decreasing = decreasing, method = method)
  }

  ema_sort_int <- function(x, partial = NULL, na.last = NA, decreasing = FALSE,
                           method = c("auto", "shell", "quick", "radix"), index.return = FALSE) {
    method <- match.arg(method)
    if (plain_text(x) && is.null(partial) && method != "radix") {
      if (index.return && is.na(na.last)) x <- x[!is.na(x)]
      key <- tryCatch(collation_key(x), error = function(e) NULL)
      if (!is.null(key)) {
        o <- base_order(key, na.last = if (index.return) TRUE else na.last, decreasing = decreasing, method = "radix")
        y <- x[o]
        return(if (index.return) list(x = y, ix = o) else y)
      }
    }
    base_sort_int(x, partial = partial, na.last = na.last, decreasing = decreasing,
                  method = method, index.return = index.return)
  }

  for (nm in c("order", "sort.int")) {
    fn <- if (nm == "order") ema_order else ema_sort_int
    environment(fn) <- environment()
    ok <- tryCatch({
      unlockBinding(nm, baseenv())
      assign(nm, fn, envir = baseenv())
      lockBinding(nm, baseenv())
      TRUE
    }, error = function(e) FALSE)
    if (!ok) break
  }
  options(ema.collation_patched = TRUE)
})
