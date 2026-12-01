library(hypr)

tol <- .001

tooth <- datasets::ToothGrowth
tooth$dose <- factor(tooth$dose)
levels(tooth$dose) <- c("low", "medium", "high")

test_that("cmat() sets hypr contrasts on a three-level factor", {
  h <- hypr(~ 1 * low - medium, ~ 1/2 * low + 1/2 * medium - high,
            levels = c("low", "medium", "high"))
  contrasts(tooth$dose, how.many = 2) <- cmat(h)
  cc1 <- contrasts(tooth$dose)

  expect_contains(attr(cc1, "fracs"), "1/2")
  expect_equal(dimnames(cc1)[[1]][1], "low")
})

test_that("contrasts_summary() works for a one-way hypr contrast in lm", {
  h <- hypr(~ 1 * low - medium, ~ 1/2 * low + 1/2 * medium - high,
            levels = c("low", "medium", "high"))
  contrasts(tooth$dose, how.many = 2) <- cmat(h)
  model1 <- lm(len ~ supp * dose, data = tooth)
  res1 <- contrasts_summary(model1)

  expect_s3_class(res1, "hypr_contrasts_results")
  expect_named(res1, "dose")
  expect_contains(rownames(res1$dose), "~low - medium")
  expect_equal(res1$dose[1, 1], -9.47, tolerance = tol)
  expect_output(print(res1), "Contrasts results for factor:  dose")
})

test_that("contrasts_summary() works for two hypr factors in lm", {
  h_dose <- hypr(~ 1 * low - medium, ~ 1/2 * low + 1/2 * medium - high,
                 levels = c("low", "medium", "high"))
  contrasts(tooth$dose, how.many = 2) <- cmat(h_dose)
  h_supp <- hypr(~ OJ - VC)
  contrasts(tooth$supp) <- cmat(h_supp)
  cc2 <- contrasts(tooth$supp)

  expect_contains(attr(cc2, "fracs"), "1/2")
  expect_equal(dimnames(cc2)[[1]][1], "OJ")

  model2 <- lm(len ~ supp * dose, data = tooth)
  res2 <- contrasts_summary(model2)

  expect_named(res2, c("supp", "dose"), ignore.order = TRUE)
  expect_contains(rownames(res2$supp), "~OJ - VC")
  expect_equal(res2$supp[1, 1], 3.7, tolerance = tol)
})

test_that("contrasts_summary() drops filler contrasts", {
  h <- hypr(~ 1/2 * low + 1/2 * medium - high,
            levels = c("low", "medium", "high"))
  contrasts(tooth$dose, how.many = 2) <- cmat(h)
  model3 <- lm(len ~ supp * dose, data = tooth)
  res3 <- contrasts_summary(model3)

  expect_named(res3, "dose")
  expect_equal(nrow(res3$dose), 1)
})

test_that("contrasts_summary() warns when no hypr contrast is found", {
  model0 <- lm(len ~ supp, data = datasets::ToothGrowth)
  expect_warning(res0 <- contrasts_summary(model0), "No hypr contrast found")
  expect_length(res0, 0)
})

# Negative binomial data shared by the glm.nb and glmer.nb tests
set.seed(101)
dd <- expand.grid(f1 = factor(1:3), f2 = LETTERS[1:2], g = 1:9, rep = 1:15,
                  KEEP.OUT.ATTRS = FALSE)
mu <- 5 * (-4 + with(dd, as.integer(f1) + 4 * as.numeric(f2)))
dd$y <- rnbinom(nrow(dd), mu = mu, size = 0.5)
levels(dd$f1) <- c("low", "medium", "high")
h_f1 <- hypr(~ 1/2 * low + 1/2 * medium - high,
             levels = c("low", "medium", "high"))
contrasts(dd$f1, how.many = 2) <- cmat(h_f1)

test_that("contrasts_summary() works for MASS::glm.nb", {
  m.glm <- MASS::glm.nb(y ~ f1 * f2, data = dd)
  res <- contrasts_summary(m.glm)

  expect_s3_class(res, "hypr_contrasts_results")
  expect_named(res, "f1")
  expect_equal(nrow(res$f1), 1)
})

test_that("contrasts_summary() works for lme4::lmer", {
  skip_if_not_installed("lme4")
  sleep <- lme4::sleepstudy
  sleep$cDays <- cut(sleep$Days, 3)
  levels(sleep$cDays) <- c("low", "medium", "high")
  h <- hypr(~ 1/2 * low + 1/2 * medium - high,
            levels = c("low", "medium", "high"))
  contrasts(sleep$cDays, how.many = 2) <- cmat(h)
  mod <- lme4::lmer(Reaction ~ cDays + (cDays | Subject), data = sleep)

  expect_message(res <- contrasts_summary(mod), "mixed models")
  expect_s3_class(res, "hypr_contrasts_results")
  expect_named(res, "cDays")
  expect_equal(nrow(res$cDays), 1)
})

test_that("contrasts_summary() works for lme4::glmer.nb", {
  skip_if_not_installed("lme4")
  skip_on_cran()
  m.nb <- suppressWarnings(lme4::glmer.nb(y ~ f1 * f2 + (1 | g), data = dd))

  expect_s4_class(m.nb, "glmerMod")
  expect_message(res <- contrasts_summary(m.nb), "mixed models")
  expect_named(res, "f1")
  expect_equal(nrow(res$f1), 1)
})

test_that("the Shiny app is installed with the package", {
  app_dir <- system.file("app", package = "appRiori")
  expect_true(nzchar(app_dir))
  expect_true(file.exists(file.path(app_dir, "ui.R")))
  expect_true(file.exists(file.path(app_dir, "server.R")))
})

test_that("attaching the package asks to cite the AMPPS paper", {
  expect_message(
    appRiori:::.onAttach(NULL, "appRiori"),
    "10.1177/25152459241293110",
    fixed = TRUE
  )
})

test_that("the citation message names the AMPPS paper", {
  msg <- appRiori:::citation_message()
  expect_match(msg, "Not another post hoc paper", fixed = TRUE)
  expect_match(msg, "citation(\"appRiori\")", fixed = TRUE)
})
