# script_exporter.R
# Wraps an analysis's r_code into a standalone, commented .R script.
# Pure functions only: no reactivity, no `input$`.

#' Packages a snippet uses, found from `pkg::` and `library(pkg)` calls.
detect_packages <- function(code) {
  ns <- regmatches(code, gregexpr("\\b([A-Za-z][A-Za-z0-9.]*)::", code))[[1]]
  ns <- sub("::$", "", ns)
  libs <- regmatches(code, gregexpr("library\\(([A-Za-z][A-Za-z0-9.]*)\\)", code))[[1]]
  libs <- sub("^library\\((.*)\\)$", "\\1", libs)
  base_pkgs <- c("base", "stats", "utils", "graphics", "grDevices", "methods")
  sort(setdiff(unique(c(ns, libs)), base_pkgs))
}

#' Build the full text of a standalone script.
#' @param result A result list from stats_engine.R (needs title, selected_method, r_code).
#' @param data_file File name of the CSV the analysis used.
#' @param import_opts Import options (csv_import.R) used to read the file.
#' @param dataset_name Name the student gave the dataset; the analysis code calls it `df`.
build_script <- function(result, data_file = "your_data.csv", date = Sys.Date(),
                         import_opts = default_import_options(), dataset_name = "df") {
  dataset_name <- clean_dataset_name(dataset_name)
  load_lines <- if (dataset_name == "df") {
    sprintf("df <- %s", import_code(data_file, import_opts))
  } else {
    c(sprintf("%s <- %s", dataset_name, import_code(data_file, import_opts)),
      sprintf("df <- %s   # the analysis below calls the data 'df'", dataset_name))
  }
  pkgs <- detect_packages(result$r_code)
  pkg_vec <- if (length(pkgs) == 0) "character(0)" else sprintf("c(%s)", paste(r_str(pkgs), collapse = ", "))
  header <- c(
    "# ============================================================================",
    "# EMA: reproducible analysis script",
    sprintf("# Analysis : %s", result$title),
    sprintf("# Method   : %s", result$selected_method),
    sprintf("# Created  : %s", format(date)),
    "# ============================================================================",
    "#",
    "# HOW TO USE",
    "#   1. Put this script in the same folder as your CSV file.",
    "#   2. In RStudio: Session > Set Working Directory > To Source File Location.",
    "#   3. Run the whole script with Ctrl + Shift + Enter (Cmd + Shift + Enter on Mac).",
    "#",
    "# PACKAGES",
    if (length(pkgs) == 0) {
      "#   This script only uses packages that come with R. Nothing to install."
    } else {
      c(sprintf("#   This script uses: %s", paste(pkgs, collapse = ", ")),
        "#   If any are missing, run this line once (remove the # first):",
        sprintf("#   install.packages(%s)", pkg_vec))
    },
    "",
    sprintf("required_packages <- %s", pkg_vec),
    "missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]",
    "if (length(missing_packages) > 0) {",
    "  stop(\"Please install these packages first: \", paste(missing_packages, collapse = \", \"),",
    "       \"\\nUse: install.packages(c(\", paste0('\"', missing_packages, '\"', collapse = \", \"), \"))\")",
    "}",
    "",
    "# ---- Load the data ----",
    "# These are the same import settings you chose in the app. read.csv() also turns",
    "# column names into valid R names (spaces become dots).",
    load_lines,
    ""
  )
  paste(c(header, result$r_code, ""), collapse = "\n")
}

#' Write the script to a file (used by the app's download handler).
write_script <- function(result, path, data_file = "your_data.csv",
                         import_opts = default_import_options(), dataset_name = "df") {
  writeLines(build_script(result, data_file, import_opts = import_opts, dataset_name = dataset_name),
             path, useBytes = TRUE)
  invisible(path)
}

#' A file name for the download, e.g. "EMA_correlation_2026-12-14.R".
script_file_name <- function(result, date = Sys.Date()) {
  slug <- gsub("^_+|_+$", "", tolower(gsub("[^A-Za-z0-9]+", "_", sub(":.*$", "", result$title))))
  sprintf("EMA_%s_%s.R", slug, format(date))
}
