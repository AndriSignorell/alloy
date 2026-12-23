# Regression Utilities in alloy

alloy provides a set of functions that work on a model already fitted:
they answer the questions
[`summary()`](https://rdrr.io/r/base/summary.html) leaves open, or
extract a part of the model that is stored differently in every model
class. They fall into four groups.

**Coefficients** — how precise they are and what they refer to:

|  |  |
|----|----|
| Function | Purpose |
| [`coefCI()`](https://andrisignorell.github.io/alloy/reference/coefCI.md) | bootstrap confidence intervals for the coefficients of a linear model |
| [`coefDiffCI()`](https://andrisignorell.github.io/alloy/reference/coefDiffCI.md) | Wald confidence interval for the difference of two coefficients |
| [`refLevel()`](https://andrisignorell.github.io/alloy/reference/refLevel.md) | reference level of each factor predictor |

**Fit and collinearity** — properties of the model as a whole:

|  |  |
|----|----|
| Function | Purpose |
| [`rSq()`](https://andrisignorell.github.io/alloy/reference/rSq.md) | (adjusted) R-squared of a linear model, optionally with a confidence interval |
| [`pseudoRSq()`](https://andrisignorell.github.io/alloy/reference/pseudoRSq.md) | pseudo R-squared measures where R-squared is not defined |
| [`vif()`](https://andrisignorell.github.io/alloy/reference/vif.md) | (generalized) variance inflation factors |

**Variable importance** — for machine learning models:

|  |  |
|----|----|
| Function | Purpose |
| [`varImp()`](https://andrisignorell.github.io/alloy/reference/varImp.md) | importance scores of the predictors |
| [`plot.varImp()`](https://andrisignorell.github.io/alloy/reference/plot.varImp.md) | dot plot of these scores |

**Extracting parts of a model**:

|  |  |
|----|----|
| Function | Purpose |
| [`response()`](https://andrisignorell.github.io/alloy/reference/response.md) | response variable of a fitted model |
| [`model.matrix.gls()`](https://andrisignorell.github.io/alloy/reference/model.matrix.gls.md) | design matrix of a model fitted with [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) |

## See also

[model-diagnostics-overview](https://andrisignorell.github.io/alloy/reference/model-diagnostics-overview.md)
for the diagnostics for logistic models.
