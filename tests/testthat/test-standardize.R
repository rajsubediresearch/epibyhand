std <- c("0-39" = 60000, "40-64" = 30000, "65+" = 10000)
dA <- c(20, 90, 400); pA <- c(40000, 30000, 20000)
dB <- c(45, 60, 100); pB <- c(60000, 20000, 5000)

## ---- direct standardization ------------------------------------------------

test_that("the directly standardized rate is the weighted sum of stratum rates", {
  d <- direct_standardize(dA, pA, std, per = 1000)
  w <- std / sum(std)
  expect_equal(estimate(d), sum(w * dA / pA) * 1000)
  expect_equal(d$per, 1000)
})

test_that("the normal interval uses sum(w^2 d / PT^2)", {
  d <- direct_standardize(dA, pA, std, per = 1000)
  w <- unname(std / sum(std))
  se <- sqrt(sum(w^2 * dA / pA^2)) * 1000
  expect_equal(confint(d), estimate(d) + c(-1, 1) * qnorm(0.975) * se)
})

test_that("counts and proportions give the same standard", {
  expect_equal(estimate(direct_standardize(dA, pA, std)),
               estimate(direct_standardize(dA, pA, c(0.6, 0.3, 0.1))))
})

test_that("standardizing to the population's own structure gives the crude rate", {
  d <- direct_standardize(dA, pA, pA, per = 1000)
  expect_equal(estimate(d), sum(dA) / sum(pA) * 1000)
})

test_that("labels come from the standard, then pt, then defaults", {
  d <- direct_standardize(dA, pA, std)
  expect_equal(d$steps[[1L]]$table$Stratum, names(std))
  d2 <- direct_standardize(dA, c(a = 1, b = 2, c = 3) * 1e4, unname(std))
  expect_equal(d2$steps[[1L]]$table$Stratum, c("a", "b", "c"))
  d3 <- direct_standardize(dA, pA, unname(std))
  expect_equal(d3$steps[[1L]]$table$Stratum, paste("Stratum", 1:3))
})

test_that("direct_standardize validates its inputs", {
  expect_error(direct_standardize(dA, pA[-1], std), "one entry per stratum")
  expect_error(direct_standardize(c(1.5, 2, 3), pA, std), "whole numbers")
  expect_error(direct_standardize(dA, c(0, 1, 2), std), "greater than zero")
  expect_error(direct_standardize(dA, pA, c(1, 2)), "standard")
  expect_error(direct_standardize(dA, pA, c(0, 0, 0)), "not all zero")
  expect_error(direct_standardize(dA, pA, std, cases2 = dB), "both")
})

test_that("a negative lower limit is explained, not hidden", {
  d <- direct_standardize(c(1, 0, 1), c(100, 200, 50), c(1, 1, 1))
  expect_lt(confint(d)[1L], 0)
  expect_true(any(grepl("below zero", d$notes)))
  expect_true(any(grepl("has no cases", d$notes)))
})

test_that("the gamma interval is named as the better, non-hand method", {
  d <- direct_standardize(dA, pA, std)
  expect_true(any(grepl("Fay and Feuer", d$notes)))
})

## ---- comparative mortality figure --------------------------------------------

test_that("the CMF is the ratio of the two standardized rates", {
  d <- direct_standardize(dA, pA, std, cases2 = dB, pt2 = pB,
                          groups = c("Town A", "Town B"), per = 1000)
  w <- unname(std / sum(std))
  dsrA <- sum(w * dA / pA) * 1000
  dsrB <- sum(w * dB / pB) * 1000
  expect_equal(estimate(d), dsrA / dsrB)
  expect_equal(unname(d$dsr), c(dsrA, dsrB))
  expect_equal(names(d$dsr), c("Town A", "Town B"))

  seA <- sqrt(sum(w^2 * dA / pA^2)) * 1000
  seB <- sqrt(sum(w^2 * dB / pB^2)) * 1000
  se_log <- sqrt(seA^2 / dsrA^2 + seB^2 / dsrB^2)
  expect_equal(confint(d), exp(log(dsrA / dsrB) + c(-1, 1) * qnorm(0.975) * se_log))
})

test_that("the CMF does not depend on per", {
  a <- direct_standardize(dA, pA, std, cases2 = dB, pt2 = pB, per = 1)
  b <- direct_standardize(dA, pA, std, cases2 = dB, pt2 = pB, per = 1e5)
  expect_equal(estimate(a), estimate(b))
  expect_equal(confint(a), confint(b))
})

test_that("same stratum rates, different structure: CMF 1, crude ratio not", {
  pt2 <- c(80000, 15000, 5000)
  d <- direct_standardize(dA, pA, std,
                          cases2 = dA / pA * pt2, pt2 = pt2)
  expect_equal(estimate(d), 1)
  expect_false(isTRUE(all.equal(d$crude, 1)))
})

## ---- SMR ----------------------------------------------------------------------

ptS <- c("40-49" = 12000, "50-59" = 8000, "60-69" = 3000)
rS <- c(150, 400, 1100)

test_that("the SMR is observed over expected", {
  d <- smr(40, ptS, rS, rate_per = 1e5)
  E <- sum(ptS * rS / 1e5)
  expect_equal(estimate(d), 40 / E)
  expect_equal(d$observed, 40)
  expect_equal(d$expected, E)
})

test_that("the exact interval matches poisson.test with E as the time base", {
  d <- smr(40, ptS, rS, rate_per = 1e5)
  E <- sum(ptS * rS / 1e5)
  expect_equal(confint(d), as.numeric(stats::poisson.test(40, E)$conf.int),
               tolerance = 1e-10)
  d90 <- smr(40, ptS, rS, rate_per = 1e5, conf_level = 0.9)
  expect_equal(confint(d90),
               as.numeric(stats::poisson.test(40, E, conf.level = 0.9)$conf.int),
               tolerance = 1e-10)
})

test_that("cases per stratum or in total give the same SMR", {
  expect_equal(estimate(smr(c(5, 15, 20), ptS, rS, rate_per = 1e5)),
               estimate(smr(40, ptS, rS, rate_per = 1e5)))
  d <- smr(c(5, 15, 20), ptS, rS, rate_per = 1e5)
  expect_equal(d$steps[[1L]]$table$O_i, c(5, 15, 20))
})

test_that("rate_per only changes the units of the standard rates", {
  expect_equal(estimate(smr(40, ptS, rS, rate_per = 1e5)),
               estimate(smr(40, ptS, rS / 1e5)))
})

test_that("no observed cases give a lower limit of 0", {
  d <- smr(0, ptS, rS, rate_per = 1e5)
  expect_equal(estimate(d), 0)
  expect_equal(confint(d)[1L], 0)
})

test_that("the indirectly adjusted rate is SMR times the standard's crude rate", {
  d <- smr(40, ptS, rS, rate_per = 1e5, standard_crude = 520)
  expect_equal(d$adjusted_rate, estimate(d) * 520)
  expect_equal(estimate(d), estimate(smr(40, ptS, rS, rate_per = 1e5)))
})

test_that("smr validates its inputs", {
  expect_error(smr(-1, ptS, rS), "whole number")
  expect_error(smr(c(1, 2), ptS, rS), "one entry per stratum")
  expect_error(smr(40, ptS, rS[-1]), "standard_rates")
  expect_error(smr(40, ptS, rS, rate_per = 0), "rate_per")
  expect_error(smr(40, ptS, c(0, 0, 0)), "undefined")
  expect_error(smr(40, ptS, rS, standard_crude = c(1, 2)), "standard_crude")
})

test_that("labels come from pt or the standard rates", {
  d <- smr(40, ptS, rS, rate_per = 1e5)
  expect_equal(d$steps[[1L]]$table$Stratum, names(ptS))
})

test_that("the note warns that SMRs are not mutually comparable", {
  d <- smr(40, ptS, rS, rate_per = 1e5)
  expect_true(any(grepl("not, strictly, comparable", d$notes)))
})

## ---- display ---------------------------------------------------------------

test_that("standardization prints and typesets", {
  out <- capture.output(print(direct_standardize(dA, pA, std)))
  expect_true(any(grepl("Weights from the standard population", out)))
  tex <- to_latex(smr(40, ptS, rS, rate_per = 1e5))
  expect_match(tex, "\\lambda_i", fixed = TRUE)
  md <- to_markdown(direct_standardize(dA, pA, std, cases2 = dB, pt2 = pB))
  expect_match(md, "DSR_1", fixed = TRUE)
})
