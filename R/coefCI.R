
#' Bootstrap Confidence Intervals for Linear Model Coefficients
#'
#' Computes bootstrap confidence intervals for regression coefficients
#' from a linear model using a fast parallel implementation.
#'
#' @param fit An object of class \code{"lm"}.
#' @param conf.level Confidence level. Default is \code{0.95}.
#' @param sides Type of interval: \code{"two.sided"}, \code{"left"}, or \code{"right"}.
#' @param R Number of bootstrap samples.
#' @param ... Further arguments (unused).
#'
#' @details
#' Uses a nonparametric bootstrap (resampling observations).
#' For each sample, the linear model is refitted and coefficients are stored.
#'
#' Confidence intervals are based on empirical quantiles.
#'
#' @return A matrix with rows corresponding to coefficients and columns:
#' \code{est}, \code{lci}, \code{uci}.
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' coefCI(fit)
#'


#' @seealso
#' [regression-overview] for an overview of the regression utilities in
#' alloy.
#'
#' @concept regression  
#' @concept confidence-interval  
#' @concept bootstrap
#'
#'
#' @export
coefCI <- function(fit,
                   conf.level = 0.95,
                   sides = c("two.sided", "left", "right"),
                   R = 2000,
                   ...) {
  
  if (!inherits(fit, "lm"))
    stop("fit must be an lm object")
  
  sides <- match.arg(sides)
  
  X <- model.matrix(fit)
  y <- model.response(model.frame(fit))
  
  alpha <- 1 - conf.level
  
  if (sides == "left") alpha <- 2 * alpha
  if (sides == "right") alpha <- 2 * alpha
  
  # the seed is drawn from R's stream, so that set.seed() controls the bootstrap
  res <- coef_boot_cpp(
    X, y,
    R = R,
    alpha = alpha,
    seed = sample.int(.Machine$integer.max, 1L)
  )
  
  rownames(res) <- colnames(X)
  
  if (sides == "left") res[, "uci"] <- NA
  if (sides == "right") res[, "lci"] <- NA
  
  res
}

