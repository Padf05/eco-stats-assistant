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
