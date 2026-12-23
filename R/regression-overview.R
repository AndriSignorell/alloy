#' Regression Utilities in alloy
#'
#' @description
#' alloy provides a set of functions that work on a model already fitted:
#' they answer the questions `summary()` leaves open, or extract a part of
#' the model that is stored differently in every model class. They fall into
#' four groups.
#'
#' **Coefficients** — how precise they are and what they refer to:
#'
#' | Function | Purpose |
#' |---|---|
#' | [coefCI()] | bootstrap confidence intervals for the coefficients of a linear model |
#' | [coefDiffCI()] | Wald confidence interval for the difference of two coefficients |
#' | [refLevel()] | reference level of each factor predictor |
#'
#' **Fit and collinearity** — properties of the model as a whole:
#'
#' | Function | Purpose |
#' |---|---|
#' | [rSq()] | (adjusted) R-squared of a linear model, optionally with a confidence interval |
#' | [pseudoRSq()] | pseudo R-squared measures where R-squared is not defined |
#' | [vif()] | (generalized) variance inflation factors |
#'
#' **Variable importance** — for machine learning models:
#'
#' | Function | Purpose |
#' |---|---|
#' | [varImp()] | importance scores of the predictors |
#' | [plot.varImp()] | dot plot of these scores |
#'
#' **Extracting parts of a model**:
#'
#' | Function | Purpose |
#' |---|---|
#' | [response()] | response variable of a fitted model |
#' | [model.matrix.gls()] | design matrix of a model fitted with `nlme::gls()` |
#'
#' @seealso
#' [model-diagnostics-overview] for the diagnostics for logistic models.
#'
#' @concept regression
#' @concept modelling
#'
#' @name regression-overview
NULL
