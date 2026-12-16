pt <- epi_persontime(41, 28010, 15, 19017)

doctors <- epi_strata(
  "35-44" = epi_persontime( 32, 52407,  2, 18790),
  "45-54" = epi_persontime(104, 43248, 12, 10673),
  "55-64" = epi_persontime(206, 28612, 28,  5710),
  "65-74" = epi_persontime(186, 12663, 28,  2585),
  "75-84" = epi_persontime(102,  5317, 31,  1462)
)

## ---- the per multiplier ----------------------------------------------------

test_that("the default multiplier makes the smallest rate at least 1", {
  expect_equal(epibyhand:::auto_per(0.0007888), 10000)
  expect_equal(epibyhand:::auto_per(c(0.001464, 0.0007888)), 10000)
  expect_equal(epibyhand:::auto_per(0.001), 1000)
  expect_equal(epibyhand:::auto_per(0.5), 10)
  expect_equal(epibyhand:::auto_per(2), 1)
  expect_equal(epibyhand:::auto_per(c(0, 0)), 1)
})

test_that("per must be a single positive number", {
  expect_error(incidence_rate(41, 28010, per = 0), "positive")
  expect_error(rate_ratio(pt, per = c(10, 100)), "positive")
  expect_error(rate_difference(pt, per = "1000"), "positive")
})

test_that("the multiplier is named in prose", {
  expect_equal(epibyhand:::per_phrase(1000, "person-years"),
               "per 1,000 person-years")
  expect_equal(epibyhand:::per_phrase(1, "person-years"), "per person-year")
})

## ---- incidence rate ---------------------------------------------------------

test_that("the incidence rate and its exact interval match poisson.test", {
  d <- incidence_rate(41, 28010, per = 1000)
  ref <- stats::poisson.test(41, 28010)
  expect_equal(estimate(d), 41 / 28010 * 1000)
  expect_equal(confint(d), as.numeric(ref$conf.int) * 1000, tolerance = 1e-10)
  expect_equal(d$per, 1000)
})

test_that("the interval follows conf_level", {
  d <- incidence_rate(41, 28010, conf_level = 0.9, per = 1)
  ref <- stats::poisson.test(41, 28010, conf.level = 0.9)
  expect_equal(confint(d), as.numeric(ref$conf.int), tolerance = 1e-10)
})

test_that("zero cases give a lower limit of 0 and the exact upper limit", {
  d <- incidence_rate(0, 500, per = 1000)
  ref <- stats::poisson.test(0, 500)
  expect_equal(estimate(d), 0)
  expect_equal(confint(d), as.numeric(ref$conf.int) * 1000, tolerance = 1e-10)
  expect_match(steps_table(d)$substituted[2L], "no cases")
})

test_that("an epi_persontime gives each group's rate", {
  e <- incidence_rate(pt, per = 1000)
  u <- incidence_rate(pt, group = "unexposed", per = 1000)
  t <- incidence_rate(pt, group = "total", per = 1000)
  expect_equal(estimate(e), 41 / 28010 * 1000)
  expect_equal(estimate(u), 15 / 19017 * 1000)
  expect_equal(estimate(t), 56 / 47027 * 1000)
  expect_match(steps_table(u)$label[1L], "among the unexposed")
  expect_s3_class(e$data, "epi_persontime")
})

test_that("the default multiplier is chosen from the rate", {
  d <- incidence_rate(41, 28010)
  expect_equal(d$per, 1000)
  expect_match(d$method, "per 1,000 person-years")
})

test_that("incidence_rate validates its inputs", {
  expect_error(incidence_rate(41), "person-time")
  expect_error(incidence_rate(-1, 100), "whole number")
  expect_error(incidence_rate(5, 0), "greater than zero")
  expect_error(incidence_rate(epi2x2(1, 2, 3, 4)), "not person-time")
})

test_that("the time unit appears in the labels", {
  d <- incidence_rate(3, 240, time_unit = "person-months", per = 100)
  expect_match(d$method, "per 100 person-months")
})

## ---- rate ratio -----------------------------------------------------------

test_that("the rate ratio and its log-scale interval are correct", {
  d <- rate_ratio(pt)
  irr <- (41 / 28010) / (15 / 19017)
  se <- sqrt(1 / 41 + 1 / 15)
  expect_equal(estimate(d), irr)
  expect_equal(confint(d), exp(log(irr) + c(-1, 1) * qnorm(0.975) * se))
})

test_that("the rate ratio does not depend on per", {
  expect_equal(estimate(rate_ratio(pt, per = 1)),
               estimate(rate_ratio(pt, per = 1e5)))
  expect_equal(confint(rate_ratio(pt, per = 1)),
               confint(rate_ratio(pt, per = 1e5)))
})

test_that("the rate ratio accepts four bare numbers", {
  expect_equal(estimate(rate_ratio(41, 28010, 15, 19017)),
               estimate(rate_ratio(pt)))
})

test_that("rate functions refuse counts of people", {
  expect_error(rate_ratio(epi2x2(1, 2, 3, 4)), "risk_ratio")
  expect_error(rate_difference(epi2x2(1, 2, 3, 4)), "not person-time")
  expect_error(mh_rate_ratio(epi_strata(c(10, 20, 5, 40), c(30, 15, 20, 25))),
               "mh_risk_ratio")
})

test_that("zero cases are flagged, not corrected", {
  d <- rate_ratio(epi_persontime(0, 1000, 4, 1200))
  expect_equal(estimate(d), 0)
  expect_true(any(grepl("no cases in the exposed group", d$notes)))
})

## ---- rate difference ------------------------------------------------------

test_that("the rate difference and its Wald interval are correct", {
  d <- rate_difference(pt, per = 1000)
  ird <- (41 / 28010 - 15 / 19017) * 1000
  se <- sqrt(41 / 28010^2 + 15 / 19017^2) * 1000
  expect_equal(estimate(d), ird)
  expect_equal(confint(d), ird + c(-1, 1) * qnorm(0.975) * se)
})

test_that("the rate difference scales with per", {
  expect_equal(estimate(rate_difference(pt, per = 1e5)),
               100 * estimate(rate_difference(pt, per = 1000)))
})

test_that("no cases in either group is explained", {
  d <- rate_difference(epi_persontime(0, 100, 0, 200))
  expect_equal(estimate(d), 0)
  expect_true(any(grepl("no width", d$notes)))
})

## ---- Mantel-Haenszel rate ratio ------------------------------------------

test_that("MH rate ratio reproduces the British doctors example (1.42)", {
  d <- mh_rate_ratio(doctors)
  expect_equal(round(estimate(d), 2), 1.42)
  expect_equal(round(d$crude, 2), 1.72)
})

test_that("MH rate ratio matches the Greenland-Robins formulas", {
  g <- function(f) vapply(doctors$tables, `[[`, numeric(1L), f)
  a <- g("a"); p1 <- g("pt1"); cc <- g("c"); p0 <- g("pt0"); tt <- p1 + p0
  R <- sum(a * p0 / tt); S <- sum(cc * p1 / tt)
  se <- sqrt(sum((a + cc) * p1 * p0 / tt^2) / (R * S))
  d <- mh_rate_ratio(doctors, conf_level = 0.9)
  expect_equal(estimate(d), R / S)
  expect_equal(confint(d), exp(log(R / S) + c(-1, 1) * qnorm(0.95) * se))
})

test_that("with a common rate ratio, MH recovers it exactly", {
  s <- epi_strata(epi_persontime(20, 1000, 10, 1000),
                  epi_persontime(60, 2000, 15, 1000))
  expect_equal(estimate(mh_rate_ratio(s)), 2)
})

test_that("two copies of one table give the variance of the doubled table", {
  s <- epi_strata(pt, pt)
  d <- mh_rate_ratio(s)
  expect_equal(estimate(d), estimate(rate_ratio(pt)))
  se <- d$steps[[5L]]$result
  expect_equal(se, sqrt(1 / 82 + 1 / 30))
})

test_that("MH is a weighted average of stratum rate ratios, weights S_i", {
  d <- mh_rate_ratio(doctors)
  s_i <- d$steps[[2L]]$table$S_i
  expect_equal(sum(s_i * d$stratum_estimates) / sum(s_i), estimate(d))
})

test_that("strata can be passed directly", {
  expect_equal(
    estimate(mh_rate_ratio(epi_persontime(14, 9200, 6, 8100),
                           epi_persontime(27, 18810, 9, 10917))),
    estimate(mh_rate_ratio(epi_strata(epi_persontime(14, 9200, 6, 8100),
                                      epi_persontime(27, 18810, 9, 10917))))
  )
})

test_that("a stratum with no cases in one group is noted", {
  s <- epi_strata(epi_persontime(0, 500, 3, 400),
                  epi_persontime(10, 1000, 4, 900))
  d <- mh_rate_ratio(s)
  expect_true(is.finite(estimate(d)))
  expect_true(any(grepl("Stratum 1 has no cases", d$notes)))
})

test_that("the default outcome label is not pasted into the rate labels", {
  labs <- steps_table(rate_ratio(pt))$label
  expect_false(any(grepl("Rate of Case", labs, fixed = TRUE)))
  expect_match(labs[1L], "^Rate among the exposed, per")
  x <- epi_persontime(41, 28010, 15, 19017, outcome = "CHD death")
  expect_match(steps_table(rate_ratio(x))$label[1L],
               "^Rate of CHD death among the exposed")
})

## ---- display -----------------------------------------------------------------

test_that("rates print readably and typeset", {
  out <- capture.output(print(rate_ratio(pt)))
  expect_true(any(grepl("per 10,000 person-years", out)))
  tex <- to_latex(mh_rate_ratio(doctors))
  expect_match(tex, "IRR_{MH}", fixed = TRUE)
  md <- to_markdown(incidence_rate(41, 28010))
  expect_match(md, "\\chi^2", fixed = TRUE)
})
