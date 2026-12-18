# app.R: entry point for Shinylive (GitHub Pages), shiny::runGitHub() and RStudio's Run App.
# The app itself lives in EMA.R; this file only runs it, so both launchers stay identical.
source("EMA.R", local = TRUE)$value
