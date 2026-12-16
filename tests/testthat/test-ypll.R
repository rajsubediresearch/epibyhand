test_that("YPLL adds limit minus age over deaths before the limit", {
  d <- ypll(c(2, 34, 58, 71, 80))
  expect_equal(estimate(d), (75 - 2) + (75 - 34) + (75 - 58) + (75 - 71))
  expect_equal(d$limit, 75)
})

test_that("deaths at or after the limit contribute nothing", {
  d <- ypll(c(75, 80, 90))
  expect_equal(estimate(d), 0)
  expect_match(steps_table(d)$substituted[2L], "no deaths before the limit")
  expect_false(any(steps_table(d)$label == "Average years lost per premature death"))
})

test_that("grouped data multiply by the number of deaths", {
  d <- ypll(c(0.5, 30, 70, 85), deaths = c(4, 10, 60, 90))
  expect_equal(estimate(d), 4 * 74.5 + 10 * 45 + 60 * 5)
  premature <- d$steps[[3L]]$result
  expect_equal(premature, 74)
  expect_equal(d$steps[[4L]]$result, estimate(d) / 74)
})

test_that("individual ages equal the same deaths grouped", {
  expect_equal(estimate(ypll(c(30, 30, 30, 60))),
               estimate(ypll(c(30, 60), deaths = c(3, 1))))
})

test_that("the limit changes the answer", {
  expect_equal(estimate(ypll(c(2, 34, 58, 71, 80), limit = 65)),
               63 + 31 + 7)
})

test_that("the YPLL rate uses population and per", {
  d <- ypll(c(0.5, 30, 70), deaths = c(4, 10, 60), population = 50000)
  expect_equal(d$rate, estimate(d) / 50000 * 1000)
  d2 <- ypll(c(0.5, 30, 70), deaths = c(4, 10, 60), population = 50000,
             per = 1e5)
  expect_equal(d2$rate, estimate(d) / 50000 * 1e5)
  expect_null(ypll(c(30, 60))$rate)
})

test_that("labels appear in the table", {
  d <- ypll(c(10, 50), deaths = c(1, 2), labels = c("1-19", "40-59"))
  expect_equal(d$steps[[1L]]$table$Group, c("1-19", "40-59"))
})

test_that("long individual data are summarised, not spelled out", {
  d <- ypll(1:20)
  expect_match(steps_table(d)$substituted[2L], "the sum of the 20")
})

test_that("ypll validates its inputs", {
  expect_error(ypll(c(30, NA)), "non-missing")
  expect_error(ypll(c(-1, 30)), "zero or more")
  expect_error(ypll(c(30, 60), deaths = c(1, 2, 3)), "each of the 2")
  expect_error(ypll(c(30, 60), deaths = c(1, 1.5)), "whole number")
  expect_error(ypll(30, limit = 0), "limit")
  expect_error(ypll(30, population = -5), "population")
  expect_error(ypll(30, per = 0), "per")
  expect_error(ypll(c(30, 60), labels = "a"), "labels")
})

test_that("ypll prints and typesets", {
  d <- ypll(c(0.5, 30, 70), deaths = c(4, 10, 60), population = 50000)
  out <- capture.output(print(d))
  expect_true(any(grepl("before age 75", out)))
  expect_match(to_latex(d), "\\text{YPLL}", fixed = TRUE)
})
