pt <- epi_persontime(41, 28010, 15, 19017)

## ---- the constructor -------------------------------------------------------

test_that("epi_persontime stores cases, person-time and labels", {
  expect_s3_class(pt, "epi_persontime")
  expect_equal(c(pt$a, pt$pt1, pt$c, pt$pt0), c(41, 28010, 15, 19017))
  expect_equal(pt$exposure, c("Exposed", "Unexposed"))
  expect_equal(pt$outcome, "Case")
  expect_equal(pt$time_unit, "person-years")
  expect_identical(epi_persontime(pt), pt)
})

test_that("cases must be whole numbers of zero or more", {
  expect_error(epi_persontime(-1, 100, 2, 100), "whole number")
  expect_error(epi_persontime(1.5, 100, 2, 100), "whole number")
  expect_silent(epi_persontime(0, 100, 0, 100))
})

test_that("person-time must be positive and finite", {
  expect_error(epi_persontime(1, 0, 2, 100), "greater than zero")
  expect_error(epi_persontime(1, 100, 2, -5), "greater than zero")
  expect_error(epi_persontime(1, Inf, 2, 100), "greater than zero")
})

test_that("person-time may be fractional", {
  expect_silent(epi_persontime(3, 120.5, 1, 98.25))
})

test_that("inputs must be single non-missing numbers", {
  expect_error(epi_persontime(1, 100, NA, 100), "single non-missing")
  expect_error(epi_persontime(c(1, 2), 100, 2, 100), "single non-missing")
  expect_error(epi_persontime("1", 100, 2, 100), "single non-missing")
  expect_error(epi_persontime(1, 100), "four numbers")
})

test_that("a 2 x 2 table or matrix is pointed back to epi2x2", {
  expect_error(epi_persontime(epi2x2(1, 2, 3, 4)), "epi2x2")
  expect_error(epi_persontime(matrix(1:4, 2)), "epi2x2")
})

test_that("labels are validated", {
  expect_error(epi_persontime(1, 10, 2, 10, exposure = "Smokers"), "two labels")
  expect_error(epi_persontime(1, 10, 2, 10, outcome = c("Case", "Non-case")),
               "single label")
  expect_error(epi_persontime(1, 10, 2, 10, time_unit = 12), "single label")
})

## ---- printing ----------------------------------------------------------------

test_that("the print shows totals and rates to significant figures", {
  out <- capture.output(print(pt))
  expect_length(out, 4L)
  expect_match(out[1L], "Case\\s+Person-years\\s+Rate")
  expect_match(out[2L], "^Exposed\\s+41\\s+28010\\s+0.001464$")
  expect_match(out[3L], "^Unexposed\\s+15\\s+19017\\s+0.0007888$")
  expect_match(out[4L], "^Total\\s+56\\s+47027\\s+0.001191$")
})

test_that("the print uses custom labels and time unit", {
  x <- epi_persontime(41, 28010, 15, 19017,
                      exposure = c("Smokers", "Non-smokers"),
                      outcome = "CHD death", time_unit = "person-months")
  out <- capture.output(print(x))
  expect_match(out[1L], "CHD death\\s+Person-months\\s+Rate")
  expect_match(out[2L], "^Smokers ")
  expect_match(out[3L], "^Non-smokers ")
})

test_that("small rates are not rounded away", {
  expect_equal(epibyhand:::fmt_rate(0.0000123), "0.0000123")
  expect_equal(epibyhand:::fmt_rate(0.5), "0.5")
})

## ---- count functions refuse person-time ------------------------------------

test_that("risk and odds measures refuse person-time and name the rate functions", {
  expect_error(risk_ratio(pt), "rate_ratio")
  expect_error(odds_ratio(pt), "person-time")
  expect_error(risk_difference(pt), "rate_difference")
  expect_error(attributable_fraction(pt), "person-time")
  expect_error(predictive_value(pt), "person-time")
  expect_error(epi2x2(pt), "person-time")
})

## ---- strata of person-time ------------------------------------------------

s_pt <- epi_strata(
  "Under 60" = epi_persontime(14, 9200, 6, 8100),
  "60 and over" = epi_persontime(27, 18810, 9, 10917)
)

test_that("epi_strata holds person-time strata and records the kind", {
  expect_s3_class(s_pt, "epi_strata")
  expect_equal(s_pt$kind, "persontime")
  expect_equal(s_pt$labels, c("Under 60", "60 and over"))
  expect_true(all(vapply(s_pt$tables, inherits, logical(1L),
                         what = "epi_persontime")))
})

test_that("count strata are recorded as counts", {
  s <- epi_strata(c(10, 20, 5, 40), c(30, 15, 20, 25))
  expect_equal(s$kind, "count")
})

test_that("person-time strata can be given as a list", {
  s <- epi_strata(list(a = epi_persontime(14, 9200, 6, 8100),
                       b = epi_persontime(27, 18810, 9, 10917)))
  expect_equal(s$kind, "persontime")
  expect_equal(s$labels, c("a", "b"))
})

test_that("named strata take their names as labels, for counts too", {
  s <- epi_strata(Men = c(10, 20, 5, 40), Women = c(30, 15, 20, 25))
  expect_equal(s$labels, c("Men", "Women"))
  s2 <- epi_strata(Men = c(10, 20, 5, 40), Women = c(30, 15, 20, 25),
                   labels = c("M", "W"))
  expect_equal(s2$labels, c("M", "W"))
})

test_that("a single person-time table is not unpacked as a list of strata", {
  expect_error(epi_strata(epi_persontime(14, 9200, 6, 8100)), "at least two")
})

test_that("counts and person-time cannot be mixed", {
  expect_error(epi_strata(epi_persontime(14, 9200, 6, 8100), c(1, 2, 3, 4)),
               "same kind")
  expect_error(epi_strata(epi2x2(1, 2, 3, 4), epi_persontime(1, 10, 2, 10)),
               "same kind")
})

test_that("four bare numbers are always a 2 x 2 table of counts", {
  s <- epi_strata(c(14, 9200, 6, 8100), c(27, 18810, 9, 10917))
  expect_equal(s$kind, "count")
  expect_s3_class(s$tables[[1L]], "epi2x2")
})

test_that("stratified count methods refuse person-time strata", {
  expect_error(mh_odds_ratio(s_pt), "mh_rate_ratio")
  expect_error(mh_risk_ratio(s_pt), "person-time")
  expect_error(homogeneity(s_pt), "person-time")
})

test_that("collapsing person-time strata adds cases and person-time", {
  crude <- collapse_strata(s_pt)
  expect_s3_class(crude, "epi_persontime")
  expect_equal(c(crude$a, crude$pt1, crude$c, crude$pt0),
               c(41, 28010, 15, 19017))
})

test_that("collapsing keeps labels and time unit", {
  s <- epi_strata(
    epi_persontime(1, 10, 2, 20, exposure = c("Smokers", "Non-smokers"),
                   time_unit = "person-months"),
    epi_persontime(3, 30, 4, 40, exposure = c("Smokers", "Non-smokers"),
                   time_unit = "person-months")
  )
  crude <- collapse_strata(s)
  expect_equal(crude$exposure, c("Smokers", "Non-smokers"))
  expect_equal(crude$time_unit, "person-months")
})

test_that("strata of person-time print each stratum", {
  out <- capture.output(print(s_pt))
  expect_true("Under 60" %in% out)
  expect_true("60 and over" %in% out)
  expect_equal(sum(grepl("Person-years", out)), 2L)
})

test_that("strata built before 0.4.0 (no kind) are treated as counts", {
  s <- epi_strata(c(10, 20, 5, 40), c(30, 15, 20, 25))
  s$kind <- NULL
  expect_silent(mh_odds_ratio(s))
})

## ---- rendering --------------------------------------------------------------

test_that("person-time data render as tables with readable rates", {
  d <- derivation("Test", 1, data = pt)
  md <- to_markdown(d)
  expect_match(md, "Person-years", fixed = TRUE)
  expect_match(md, "0.0007888", fixed = TRUE)

  ds <- derivation("Test", 1, data = s_pt)
  expect_match(to_markdown(ds), "60 and over", fixed = TRUE)
  expect_match(to_latex(ds), "Person-years", fixed = TRUE)
})

test_that("a derivation prints person-time data above its steps", {
  d <- derivation("Test", 1, data = pt)
  out <- capture.output(print(d))
  expect_true(any(grepl("Person-years", out)))
})
