
# tests for tMod() with fitMod() and lme4 objects --------------------------------

test_that("FitMod objects give the same table as the underlying fit", {

  f1 <- fitMod(am ~ wt, data = mtcars, engine = "logit")
  f2 <- fitMod(am ~ wt + hp, data = mtcars, engine = "logit")
  g1 <- glm(am ~ wt, data = mtcars, family = binomial)
  g2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)

  a <- suppressWarnings(tMod(f1, f2))
  b <- suppressWarnings(tMod(g1, g2))

  expect_s3_class(a, "TMod")
  expect_identical(colnames(a[[1]]), c("coef", "f1", "f2"))
  expect_equal(unname(a[[1]][-1]), unname(b[[1]][-1]))
  expect_equal(unname(a[[2]][-1]), unname(b[[2]][-1]))
  expect_equal(unname(a$mall), unname(b$mall))

  # mixed with a plain model, and the summary method called directly
  expect_silent(tMod(fitMod(mpg ~ wt, mtcars, engine = "lm"),
                     lm(mpg ~ wt + hp, mtcars)))
  expect_equal(tModSummary(f1, useProfile = FALSE),
               tModSummary(g1, useProfile = FALSE))

})


test_that("lme4 models are summarised, also when fitted with fitMod()", {

  skip_if_not_installed("lme4")

  l1 <- fitMod(Reaction ~ Days + (1 | Subject), lme4::sleepstudy,
               engine = "lmMixed")
  l2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)

  tm <- tMod(l1, l2)
  st <- tm[[2]]

  expect_identical(tm[[1]]$coef, c("(Intercept)", "Days"))
  expect_equal(st$l1[st$stat == "N"], 180)
  expect_equal(st$l2[st$stat == "NAs"], 0)
  expect_equal(st$l1[st$stat == "n vars"], 1)

})


test_that("output selects the statistics, in tMod(), print() and format()", {

  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)

  d <- tMod(m1, m2)
  e <- tMod(m1, m2, output = "extended")

  # the argument is not taken for a model
  expect_identical(colnames(e[[1]]), c("coef", "m1", "m2"))
  expect_identical(d[[2]], e[[2]])

  expect_identical(nrow(format(e)$stats), nrow(e[[2]]))
  expect_lt(nrow(format(d)$stats), nrow(d[[2]]))

  # a level given to format() or print() wins
  expect_identical(format(d, output = "extended"), format(e))
  expect_identical(format(e, output = "default"), format(d))
  expect_identical(capture.output(print(d, output = "extended")),
                   capture.output(print(e)))

  expect_error(tMod(m1, m2, output = "all"), "should be one of")
  expect_error(format(d, output = "all"), "should be one of")

})


test_that("the statistics carry plain names, degrees of freedom no decimals", {

  m0 <- lm(mpg ~ 1, data = mtcars)
  m1 <- lm(mpg ~ wt, data = mtcars)

  nm <- names(tModSummary(m1)$statsx)
  expect_true(all(c("F", "numdf", "dendf", "p") %in% nm))
  # also without F statistic, so that both models share the rows
  expect_identical(names(tModSummary(m0)$statsx), nm)

  st <- format(tMod(m1, output = "extended"))$stats
  expect_identical(trimws(as.character(st[[2]][st[[1]] == "numdf"])), "1")
  expect_identical(trimws(as.character(st[[2]][st[[1]] == "dendf"])), "30")

  cx <- survival::coxph(survival::Surv(time, status) ~ age, survival::lung)
  expect_true("Concordance" %in% names(tModSummary(cx)$statsx))

})


test_that("the overall test of lmrob is the robust Wald test", {

  skip_if_not_installed("robustbase")

  set.seed(1)
  r0 <- robustbase::lmrob(mpg ~ 1, mtcars)
  r1 <- robustbase::lmrob(mpg ~ wt, mtcars)
  r2 <- robustbase::lmrob(mpg ~ wt + hp, mtcars)
  rn <- robustbase::lmrob(mpg ~ 0 + wt + hp, mtcars)

  st <- tModSummary(r2)$statsx
  av <- anova(r2, r0, test = "Wald")
  expect_equal(st[["F"]] * st[["numdf"]], av[2, "Test.Stat"])
  expect_identical(unname(st[c("numdf", "dendf")]), c(2, 29))

  # one regressor: the square of its t value
  s1 <- tModSummary(r1)$statsx
  cf <- summary(r1)$coefficients["wt", ]
  expect_equal(s1[["F"]], cf[["t value"]]^2)
  expect_equal(s1[["p"]], cf[["Pr(>|t|)"]])

  # nothing to test, and no intercept
  expect_true(all(is.na(tModSummary(r0)$statsx[c("F", "numdf", "dendf", "p")])))
  expect_identical(tModSummary(rn)$statsx[["numdf"]], 2)

  # the rows are shared with lm
  expect_true(all(c("F", "numdf", "dendf", "p") %in% names(st)))

})
