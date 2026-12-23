# Variance Inflation Factors (VIF / GVIF)

Computes variance inflation factors (VIF) or generalized VIFs (GVIF) for
a fitted model. For multi-parameter terms (e.g., factors), GVIFs are
returned along with a scaled version `GVIF^(1/(2*Df))`.

## Usage

``` r
vif(fit)
```

## Arguments

- fit:

  A fitted model object. Currently supports objects of class `lm`,
  `glm`, `gls` and `betareg`. For a beta regression the factors refer to
  the mean model.

## Value

If all terms have 1 degree of freedom, a named numeric vector of VIFs.
Otherwise, a matrix with columns:

- GVIF:

  Generalized variance inflation factor

- Df:

  Degrees of freedom for the term

- GVIF^(1/(2\*Df)):

  Scaled GVIF for comparability

## Details

The function is based on the implementation in the car package (Fox and
Weisberg). GVIFs are computed from the correlation matrix of the model
coefficients.

Interpretation:

- Values close to 1 indicate low multicollinearity

- Values \> 5 or 10 may indicate problematic collinearity

Note that VIFs are only meaningful if the model includes an intercept.
For models without intercept, a warning is issued.

## See also

[regression-overview](https://andrisignorell.github.io/alloy/reference/regression-overview.md)
for an overview of the regression utilities in alloy.

## Examples

``` r
mod <- lm(mpg ~ wt + cyl, data = mtcars)
vif(mod)
#>       wt      cyl 
#> 2.579312 2.579312 
```
