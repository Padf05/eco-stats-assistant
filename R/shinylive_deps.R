# shinylive_deps.R
# Lets Shinylive (the browser version on GitHub Pages) see packages that EMA only
# reaches through requireNamespace() or inside generated code strings. Never runs.
# DHARMa is found through requireNamespace("DHARMa") in plot_builder.R. If it ever
# fails to load in the browser, EMA falls back to Pearson residuals with a notice.
if (FALSE) {
  library(shiny); library(bslib); library(bsicons); library(DT); library(ggplot2)
  library(htmltools); library(car); library(lmtest); library(sandwich); library(MASS)
  library(performance); library(glmmTMB); library(moments); library(vegan)
  library(lme4); library(mgcv); library(deSolve)
}
