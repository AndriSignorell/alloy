# Diagnostics for Logistic Models in alloy

A fitted logistic model cannot be checked with the plots that work for a
linear one. With a binary response the residuals carry no scatter to
inspect - they lie on the two curves \\-\hat p\\ and \\1-\hat p\\ - so
every diagnostic here either aggregates observations before looking at
them, or transforms them into something that is continuous under the
model.

**Panels of [`plot()`](https://rdrr.io/r/graphics/plot.default.html)** —
drawn by
[`plot.FitMod()`](https://andrisignorell.github.io/alloy/reference/plot.FitMod.md)
via `which`:

|  |  |  |
|----|----|----|
| Panel | Function | Question |
| 1 | [`plotBinnedResid()`](https://andrisignorell.github.io/alloy/reference/plotBinnedResid.md) | is the functional form right |
| 2 | [`plotCalibration()`](https://andrisignorell.github.io/alloy/reference/plotCalibration.md) | are the predicted risks right |
| 3 | [`quantileResid()`](https://andrisignorell.github.io/alloy/reference/quantileResid.md) + `plotQQ()` | is the whole distribution right |
| 4 | [`plotInfluence()`](https://andrisignorell.github.io/alloy/reference/plotInfluence.md) | which observations drive the fit |
| 5 | [`plotSeparation()`](https://andrisignorell.github.io/alloy/reference/plotSeparation.md) | do the predictions order the outcomes |

**Called directly** — one panel per term, so no fixed panel number:

|  |  |
|----|----|
| Function | Question |
| [`plotPartialResid()`](https://andrisignorell.github.io/alloy/reference/plotPartialResid.md) | is this term linear in the logit |
| [`plotBinnedResid()`](https://andrisignorell.github.io/alloy/reference/plotBinnedResid.md) with `var` | where in this predictor does the fit break |

**Building blocks** — for the numbers behind panel 1, or for several
predictors on one page:

|  |  |
|----|----|
| Function | Purpose |
| [`binnedResid()`](https://andrisignorell.github.io/alloy/reference/binnedResid.md) | compute the binned residuals without plotting |
| [`panelBinnedResid()`](https://andrisignorell.github.io/alloy/reference/panelBinnedResid.md) | draw them as a panel of [`pharos::plotFacet()`](https://andrisignorell.github.io/pharos/reference/plotFacet.html) |

## Choosing among them

The three that answer different questions are the calibration curve, the
binned residuals per predictor, and the influence plot: level, shape,
and individual observations. The others refine rather than add.

A ROC curve is not in this list on purpose. It measures discrimination
and is invariant to any monotone transformation of the predicted
probabilities, so it cannot detect miscalibration and barely responds to
a misspecified functional form. It answers a real question, just not
this one - see
[`roc()`](https://andrisignorell.github.io/alloy/reference/roc.md) and
[`cStat()`](https://andrisignorell.github.io/DescToolsX/reference/cStat.html).

The formal counterparts to these plots live in lumen:
`hosmerLemeshowTest()` for the grouped goodness-of-fit test that panel 2
shows graphically, and `leCessieTest()` for the smoothed-residual test.
A test returns one p-value; the plot says where the misfit is, which is
the part that tells you what to change.

## On the development sample

Calibration intercept and slope are 0 and 1 by construction when a
logistic model is evaluated on the data it was fitted to, so their
in-sample values say nothing about overfitting. Pass `newdata` to
[`plotCalibration()`](https://andrisignorell.github.io/alloy/reference/plotCalibration.md),
or resample, before reading them as evidence.
