# Variable importance for machine learning models

Extracts and normalises variable importance scores from fitted machine
learning models. Returns a `data.frame` sorted by importance, scaled to
a 0–100 range.

## Usage

``` r
varImp(x, scale = c("max", "sum", "none"), sorted = TRUE, ...)
```

## Arguments

- x:

  A fitted model of class `"FitMod"`. Supported fitting functions:
  `"rpart"`, `"C5.0"`, `"randomForest"`, `"nnet"`, `"glmnet"`,
  `"xgboost"`.

- scale:

  Character string controlling the scaling of importance scores. One of
  `"max"` (default: best predictor = 100, others relative), `"sum"`
  (scores sum to 100, interpretable as percentage share), or `"none"`
  (raw scores as returned by the underlying method).

- sorted:

  Logical. If `TRUE` (default), rows are sorted in descending order of
  importance.

- ...:

  Further arguments passed to the underlying importance method.

## Value

A `data.frame` of class `c("varImp", "data.frame")` with columns:

- variable:

  Character: predictor name.

- importance:

  Numeric: importance score (0–100 if `scale = TRUE`).

## See also

[`plot.varImp`](https://andrisignorell.github.io/alloy/reference/plot.varImp.md)

[regression-overview](https://andrisignorell.github.io/alloy/reference/regression-overview.md)
for an overview of the regression utilities in alloy.

## Examples

``` r
fitRf <- fitMod(ice_cream ~ video + puzzle + female,
                IceCream, engine = "randomForest")
vi <- varImp(fitRf)
vi
#>   variable importance
#> 1    video  100.00000
#> 2   puzzle   82.31889
#> 3   female   21.80974
plot(vi)

```
