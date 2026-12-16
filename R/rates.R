## Rates from person-time ----------------------------------------------------
##
## Incidence rates, their ratio and difference, and the Mantel-Haenszel rate
## ratio across strata. Every input is an `epi_persontime` (or an
## `epi_strata` of them).
##
## Rates per person-time are small numbers (0.00079 per person-year), which
## rounded to a few decimals would print as 0.0008 or 0. Every rate here is
## therefore shown per `per` units of person-time -- "7.888 per 10,000
## person-years" -- and the multiplier appears in the formula, so the student
## sees where it enters.

#' Choose a multiplier that makes the smallest non-zero rate at least 1
#' @keywords internal
#' @noRd
auto_per <- function(rates) {
  r <- rates[is.finite(rates) & rates > 0]
  if (!length(r)) return(1)
  max(1, 10^ceiling(-log10(min(r)) - 1e-9))
}

#' @keywords internal
#' @noRd
check_per <- function(per, rates) {
  if (is.null(per)) return(auto_per(rates))
  if (!is.numeric(per) || length(per) != 1L || is.na(per) ||
      !is.finite(per) || per <= 0) {
    stop("`per` must be a single positive number, e.g. 1000.", call. = FALSE)
  }
  per
}

#' "per 10,000 person-years"
#' @keywords internal
#' @noRd
per_phrase <- function(per, time_unit) {
  if (per == 1) return(paste("per", sub("s$", "", time_unit)))
  paste("per", format(per, big.mark = ",", scientific = FALSE, trim = TRUE),
        time_unit)
}

#' Coerce input to an epi_persontime, refusing a table of counts clearly
#' @keywords internal
#' @noRd
as_persontime <- function(x, ...) {
  if (inherits(x, "epi2x2") ||
      (inherits(x, "epi_strata") && !identical(x$kind, "persontime"))) {
    stop("This is a table of counts of people, not person-time. Rates need ",
         "person-time at risk: build the data with `epi_persontime()`. For ",
         "counts of people use `risk_ratio()`, `risk_difference()` or ",
         "`mh_risk_ratio()`.", call. = FALSE)
  }
  epi_persontime(x, ...)
}

#' @keywords internal
#' @noRd
check_zero_cases <- function(x) {
  zero <- c(a = x$a, c = x$c)
  zero <- names(zero)[zero == 0]
  if (!length(zero)) return(character())
  paste0(
    "There are no cases in ", if (length(zero) == 2L) "either group" else
      paste0("the ", if (zero == "a") "exposed" else "unexposed", " group"),
    ", so the rate ratio or its standard error is undefined. epibyhand does ",
    "not silently add a correction. With so few cases, an exact interval is ",
    "the better choice: see `incidence_rate()` for each group's rate."
  )
}

## ---- incidence rate -------------------------------------------------------

#' Incidence rate with an exact Poisson confidence interval
#'
#' The number of new cases divided by the person-time at risk that produced
#' them. The interval is the exact (Garwood) Poisson interval, built from
#' percentiles of the chi-squared distribution with whole-number degrees of
#' freedom, so it can be read from a printed chi-squared table. It is exact
#' in the sense of never covering less than the stated level, and is a
#' little conservative.
#'
#' @param x Either the number of cases, with `pt` the person-time, or an
#'   [epi_persontime()] table, with `group` choosing the row.
#' @param pt Person-time at risk, when `x` is a number of cases.
#' @param group For an `epi_persontime`: the `"exposed"` row, the
#'   `"unexposed"` row, or the `"total"`.
#' @param conf_level Confidence level for the interval.
#' @param per Rates are shown per this much person-time, e.g. `1000` for "per
#'   1,000 person-years". By default the smallest power of ten that makes the
#'   rate at least 1.
#' @param time_unit Name of the person-time unit when `x` is a number of
#'   cases. An `epi_persontime` carries its own.
#'
#' @return An `epibyhand_derivation`. The estimate and interval are per
#'   `per` units of person-time; `$per` holds the multiplier.
#'
#' @references
#' Garwood, F. (1936). Fiducial limits for the Poisson distribution.
#' \emph{Biometrika}, 28(3/4), 437-442. \doi{10.1093/biomet/28.3-4.437}
#'
#' @examples
#' incidence_rate(41, 28010)
#' incidence_rate(41, 28010, per = 1000)
#'
#' pt <- epi_persontime(41, 28010, 15, 19017)
#' incidence_rate(pt, group = "unexposed")
#' @export
incidence_rate <- function(x, pt = NULL,
                           group = c("exposed", "unexposed", "total"),
                           conf_level = 0.95, per = NULL,
                           time_unit = "person-years") {
  group <- match.arg(group)
  if (inherits(x, "epi2x2")) as_persontime(x)

  if (inherits(x, "epi_persontime")) {
    data <- x
    time_unit <- x$time_unit
    cases <- switch(group, exposed = x$a, unexposed = x$c, total = x$a + x$c)
    ptime <- switch(group, exposed = x$pt1, unexposed = x$pt0,
                    total = x$pt1 + x$pt0)
    who <- switch(group,
                  exposed = group_phrase(x, 1L),
                  unexposed = group_phrase(x, 2L),
                  total = "everyone")
  } else {
    if (is.null(pt)) {
      stop("Supply the number of cases and the person-time, or an ",
           "`epi_persontime()` table.", call. = FALSE)
    }
    # Validate through the constructor: same rules, same messages.
    epi_persontime(x, pt, 0, 1, time_unit = time_unit)
    data <- NULL
    cases <- x
    ptime <- pt
    who <- NULL
  }

  digits <- getOption("epibyhand.digits", 4L)
  per <- check_per(per, cases / ptime)
  alpha <- 1 - conf_level
  pct <- round(conf_level * 100)

  rate <- cases / ptime * per
  q_lo <- if (cases == 0) 0 else stats::qchisq(alpha / 2, 2 * cases)
  q_hi <- stats::qchisq(1 - alpha / 2, 2 * cases + 2)
  cases_lo <- q_lo / 2
  cases_hi <- q_hi / 2
  lo <- cases_lo / ptime * per
  hi <- cases_hi / ptime * per

  pp <- per_phrase(per, time_unit)
  label_rate <- paste0("Incidence rate ", pp,
                       if (!is.null(who)) paste0(", among ", who))

  steps <- list(
    derivation_step(
      label = label_rate,
      symbol = "IR",
      formula = "cases / PT * per",
      substituted = paste0(fmt(cases, digits), " / ", fmt(ptime, digits),
                           " * ", fmt(per, digits)),
      result = rate,
      note = if (per != 1) paste0(
        "Multiplying by ", fmt(per, digits), " only changes the units, to ",
        "make the number readable; the rate itself is ",
        fmt_rate(cases / ptime, digits), " ", per_phrase(1, time_unit), ".")
    ),
    derivation_step(
      label = paste0("Lower ", pct, "% limit for the number of cases, exact Poisson"),
      symbol = "cases_L",
      formula = "chi2(alpha/2, df = 2*cases) / 2",
      substituted = if (cases == 0) {
        "no cases were observed, so the lower limit is 0"
      } else {
        paste0("chi2(", fmt(alpha / 2, digits), ", df = ", fmt(2 * cases, digits),
               ") / 2 = ", fmt(q_lo, digits), " / 2")
      },
      result = cases_lo,
      note = if (cases > 0) paste0(
        "chi2(p, df) is the value below which a proportion p of the ",
        "chi-squared distribution with df degrees of freedom lies. Read it ",
        "from a chi-squared table, or in R: qchisq(", fmt(alpha / 2, digits),
        ", ", fmt(2 * cases, digits), ").")
    ),
    derivation_step(
      label = paste0("Upper ", pct, "% limit for the number of cases, exact Poisson"),
      symbol = "cases_U",
      formula = "chi2(1 - alpha/2, df = 2*cases + 2) / 2",
      substituted = paste0("chi2(", fmt(1 - alpha / 2, digits), ", df = ",
                           fmt(2 * cases + 2, digits), ") / 2 = ",
                           fmt(q_hi, digits), " / 2"),
      result = cases_hi
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit"),
      symbol = "lower",
      formula = "cases_L / PT * per",
      substituted = paste0(fmt(cases_lo, digits), " / ", fmt(ptime, digits),
                           " * ", fmt(per, digits)),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit"),
      symbol = "upper",
      formula = "cases_U / PT * per",
      substituted = paste0(fmt(cases_hi, digits), " / ", fmt(ptime, digits),
                           " * ", fmt(per, digits)),
      result = hi
    )
  )

  out <- derivation(
    method = paste("Incidence rate", pp),
    estimate = rate, symbol = "IR",
    ci = c(lo, hi), conf_level = conf_level,
    data = data, steps = steps,
    notes = c(
      "The interval treats the number of cases as a Poisson count: cases occur independently, at a rate that is constant over the person-time.",
      "The exact interval is conservative: its coverage is at least the stated level, usually a little more."
    )
  )
  out$per <- per
  out$time_unit <- time_unit
  out
}

## ---- the two group rates, shared by ratio and difference --------------------

#' @keywords internal
#' @noRd
rate_steps <- function(x, per, digits) {
  ir1 <- x$a / x$pt1 * per
  ir0 <- x$c / x$pt0 * per
  pp <- per_phrase(per, x$time_unit)
  # "Rate of Case" reads badly; name the outcome only when the user did.
  of <- if (identical(x$outcome, "Case")) "" else paste0(" of ", x$outcome)
  list(
    ir1 = ir1, ir0 = ir0, pp = pp,
    steps = list(
      derivation_step(
        label = paste0("Rate", of, " among ", group_phrase(x, 1L),
                       ", ", pp),
        symbol = "IR1",
        formula = "a / PT1 * per",
        substituted = paste0(fmt(x$a, digits), " / ", fmt(x$pt1, digits),
                             " * ", fmt(per, digits)),
        result = ir1
      ),
      derivation_step(
        label = paste0("Rate", of, " among ", group_phrase(x, 2L),
                       ", ", pp),
        symbol = "IR0",
        formula = "c / PT0 * per",
        substituted = paste0(fmt(x$c, digits), " / ", fmt(x$pt0, digits),
                             " * ", fmt(per, digits)),
        result = ir0
      )
    )
  )
}

## ---- rate ratio ---------------------------------------------------------------

#' Incidence rate ratio with worked derivation
#'
#' The rate among the exposed divided by the rate among the unexposed. The
#' interval is built on the log scale with the standard error
#' \eqn{\sqrt{1/a + 1/c}}{sqrt(1/a + 1/c)}, which depends only on the numbers
#' of cases: with person-time as the denominator, all the random variation is
#' in the counts.
#'
#' @param x An [epi_persontime()], or the first of four numbers passed to it
#'   (cases and person-time among the exposed, then the unexposed).
#' @param ... Further numbers if `x` is a bare number.
#' @param conf_level Confidence level for the interval.
#' @param per The two group rates are shown per this much person-time. It
#'   does not change the ratio. By default the smallest power of ten that
#'   makes both rates at least 1.
#'
#' @return An `epibyhand_derivation`.
#'
#' @examples
#' rate_ratio(epi_persontime(41, 28010, 15, 19017))
#' rate_ratio(41, 28010, 15, 19017, per = 1000)
#' @export
rate_ratio <- function(x, ..., conf_level = 0.95, per = NULL) {
  x <- as_persontime(x, ...)
  digits <- getOption("epibyhand.digits", 4L)
  z <- zcrit(conf_level)
  per <- check_per(per, c(x$a / x$pt1, x$c / x$pt0))
  pct <- round(conf_level * 100)

  rs <- rate_steps(x, per, digits)
  irr <- rs$ir1 / rs$ir0
  se <- sqrt(1 / x$a + 1 / x$c)
  lo <- exp(log(irr) - z * se)
  hi <- exp(log(irr) + z * se)

  steps <- c(rs$steps, list(
    derivation_step(
      label = "Rate ratio",
      symbol = "IRR",
      formula = "IR1 / IR0",
      substituted = paste0(fmt(rs$ir1, digits), " / ", fmt(rs$ir0, digits)),
      result = irr,
      note = paste0("The multiplier ", fmt(per, digits), " is in both rates, ",
                    "so it cancels: the ratio has no units.")
    ),
    derivation_step(
      label = "Standard error of log(IRR)",
      symbol = "SE",
      formula = "sqrt(1/a + 1/c)",
      substituted = paste0("sqrt(1/", fmt(x$a, digits), " + 1/",
                           fmt(x$c, digits), ")"),
      result = se,
      note = "Only the numbers of cases enter: person-time is treated as fixed, so all the sampling variation is in the counts."
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit"),
      symbol = "lower",
      formula = "exp(log(IRR) - z * SE)",
      substituted = paste0("exp(", fmt(log(irr), digits), " - ", fmt(z, digits),
                           " * ", fmt(se, digits), ")"),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit"),
      symbol = "upper",
      formula = "exp(log(IRR) + z * SE)",
      substituted = paste0("exp(", fmt(log(irr), digits), " + ", fmt(z, digits),
                           " * ", fmt(se, digits), ")"),
      result = hi
    )
  ))

  out <- derivation(
    method = "Incidence rate ratio",
    estimate = irr, symbol = "IRR",
    ci = c(lo, hi), conf_level = conf_level,
    data = x, steps = steps,
    notes = c(
      check_zero_cases(x),
      "The interval is the large-sample (Wald) interval on the log scale. With very few cases, an exact conditional interval is better, but it cannot be computed by hand."
    )
  )
  out$per <- per
  out
}

## ---- rate difference ------------------------------------------------------

#' Incidence rate difference with worked derivation
#'
#' The rate among the exposed minus the rate among the unexposed: the excess
#' rate of the outcome that goes with exposure, in cases per `per` units of
#' person-time.
#'
#' @inheritParams rate_ratio
#' @param per Rates, and so the difference, are shown per this much
#'   person-time. Unlike the ratio, the difference has units, so `per` changes
#'   the number reported. By default the smallest power of ten that makes
#'   both rates at least 1.
#'
#' @return An `epibyhand_derivation`, with the estimate and interval per
#'   `per` units of person-time.
#'
#' @examples
#' rate_difference(epi_persontime(41, 28010, 15, 19017), per = 1000)
#' @export
rate_difference <- function(x, ..., conf_level = 0.95, per = NULL) {
  x <- as_persontime(x, ...)
  digits <- getOption("epibyhand.digits", 4L)
  z <- zcrit(conf_level)
  per <- check_per(per, c(x$a / x$pt1, x$c / x$pt0))
  pct <- round(conf_level * 100)

  rs <- rate_steps(x, per, digits)
  ird <- rs$ir1 - rs$ir0
  se <- sqrt(x$a / x$pt1^2 + x$c / x$pt0^2) * per
  lo <- ird - z * se
  hi <- ird + z * se

  steps <- c(rs$steps, list(
    derivation_step(
      label = paste("Rate difference,", rs$pp),
      symbol = "IRD",
      formula = "IR1 - IR0",
      substituted = paste0(fmt(rs$ir1, digits), " - ", fmt(rs$ir0, digits)),
      result = ird
    ),
    derivation_step(
      label = paste("Standard error of IRD,", rs$pp),
      symbol = "SE",
      formula = "sqrt(a/PT1^2 + c/PT0^2) * per",
      substituted = paste0("sqrt(", fmt(x$a, digits), "/", fmt(x$pt1, digits),
                           "^2 + ", fmt(x$c, digits), "/", fmt(x$pt0, digits),
                           "^2) * ", fmt(per, digits)),
      result = se,
      note = "Each rate's variance is cases / PT^2, because the number of cases is treated as a Poisson count. The variances of the two independent rates add."
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit"),
      symbol = "lower",
      formula = "IRD - z * SE",
      substituted = paste0(fmt(ird, digits), " - ", fmt(z, digits), " * ",
                           fmt(se, digits)),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit"),
      symbol = "upper",
      formula = "IRD + z * SE",
      substituted = paste0(fmt(ird, digits), " + ", fmt(z, digits), " * ",
                           fmt(se, digits)),
      result = hi
    )
  ))

  notes <- "The interval is the large-sample (Wald) interval; it is unreliable when either group has only a few cases."
  if (x$a == 0 && x$c == 0) {
    notes <- c("There are no cases in either group, so the difference and its standard error are both zero and the interval has no width.", notes)
  }

  out <- derivation(
    method = paste("Incidence rate difference", rs$pp),
    estimate = ird, symbol = "IRD",
    ci = c(lo, hi), conf_level = conf_level,
    data = x, steps = steps, notes = notes
  )
  out$per <- per
  out
}

## ---- Mantel-Haenszel rate ratio ------------------------------------------

#' Mantel-Haenszel rate ratio with worked derivation
#'
#' Pools stratum-specific rate ratios into a single adjusted estimate,
#' showing each stratum's contribution and comparing the result with the
#' crude rate ratio, so that confounding is visible as arithmetic. The
#' interval uses the Greenland-Robins variance, valid for a few large strata
#' and for many small ones.
#'
#' @param x An `epi_strata` of [epi_persontime()] tables, or arguments passed
#'   to [epi_strata()].
#' @param ... Further strata if `x` is not already an `epi_strata`.
#' @param conf_level Confidence level for the interval.
#'
#' @return An `epibyhand_derivation`.
#'
#' @references
#' Greenland, S. and Robins, J. M. (1985). Estimation of a common effect
#' parameter from sparse follow-up data. \emph{Biometrics}, 41, 55-68.
#' \doi{10.2307/2530643}
#'
#' @examples
#' # Coronary deaths among British male doctors, by age and smoking
#' # (Doll and Hill, 1966), the classic example in Breslow and Day (1987).
#' doctors <- epi_strata(
#'   "35-44" = epi_persontime( 32, 52407,  2, 18790),
#'   "45-54" = epi_persontime(104, 43248, 12, 10673),
#'   "55-64" = epi_persontime(206, 28612, 28,  5710),
#'   "65-74" = epi_persontime(186, 12663, 28,  2585),
#'   "75-84" = epi_persontime(102,  5317, 31,  1462)
#' )
#' mh_rate_ratio(doctors)
#' @export
mh_rate_ratio <- function(x, ..., conf_level = 0.95) {
  x <- epi_strata(x, ...)
  if (!identical(x$kind, "persontime")) {
    stop("`mh_rate_ratio()` needs strata of person-time, built with ",
         "`epi_persontime()`. For strata of counts of people use ",
         "`mh_risk_ratio()` or `mh_odds_ratio()`.", call. = FALSE)
  }
  digits <- getOption("epibyhand.digits", 4L)
  z <- zcrit(conf_level)
  pct <- round(conf_level * 100)

  g <- function(f) vapply(x$tables, function(t) t[[f]], numeric(1L))
  a <- g("a"); pt1 <- g("pt1"); cc <- g("c"); pt0 <- g("pt0")
  tt <- pt1 + pt0
  irr_i <- (a / pt1) / (cc / pt0)

  r_i <- a * pt0 / tt
  s_i <- cc * pt1 / tt
  R <- sum(r_i)
  S <- sum(s_i)
  irr_mh <- R / S

  v_i <- (a + cc) * pt1 * pt0 / tt^2
  V <- sum(v_i)
  se <- sqrt(V / (R * S))
  lo <- exp(log(irr_mh) - z * se)
  hi <- exp(log(irr_mh) + z * se)

  crude <- collapse_strata(x)
  irr_crude <- (crude$a / crude$pt1) / (crude$c / crude$pt0)
  diff_pct <- 100 * (irr_crude - irr_mh) / irr_mh

  steps <- list(
    derivation_step(
      label = "Rate ratio within each stratum",
      symbol = "IRR_i", formula = "(a_i/PT1_i) / (c_i/PT0_i)",
      substituted = NULL, result = NA_real_,
      table = data.frame(
        Stratum = x$labels, a = a, PT1 = pt1, c = cc, PT0 = pt0,
        IRR_i = irr_i, stringsAsFactors = FALSE
      )
    ),
    derivation_step(
      label = "Stratum contributions",
      symbol = NULL,
      formula = "R_i = a_i*PT0_i/T_i     S_i = c_i*PT1_i/T_i",
      substituted = NULL, result = NA_real_,
      table = data.frame(
        Stratum = x$labels, T_i = tt, R_i = r_i, S_i = s_i,
        stringsAsFactors = FALSE
      ),
      note = "T_i = PT1_i + PT0_i is the total person-time in stratum i."
    ),
    derivation_step(
      label = "Pooled rate ratio",
      symbol = "IRR_MH", formula = "sum(R_i) / sum(S_i)",
      substituted = paste0(fmt(R, digits), " / ", fmt(S, digits)),
      result = irr_mh,
      note = "This is a weighted average of the stratum rate ratios, with weights S_i."
    ),
    derivation_step(
      label = "Variance contributions",
      symbol = NULL,
      formula = "V_i = (a_i + c_i)*PT1_i*PT0_i/T_i^2",
      substituted = NULL, result = NA_real_,
      table = data.frame(Stratum = x$labels, V_i = v_i,
                         stringsAsFactors = FALSE)
    ),
    derivation_step(
      label = "Standard error of log(IRR_MH), Greenland-Robins",
      symbol = "SE",
      formula = "sqrt( sum(V_i) / (sum(R_i)*sum(S_i)) )",
      substituted = paste0("sqrt(", fmt(V, digits), " / (", fmt(R, digits),
                           " * ", fmt(S, digits), "))"),
      result = se
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit"),
      symbol = "lower", formula = "exp(log(IRR_MH) - z * SE)",
      substituted = paste0("exp(", fmt(log(irr_mh), digits), " - ",
                           fmt(z, digits), " * ", fmt(se, digits), ")"),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit"),
      symbol = "upper", formula = "exp(log(IRR_MH) + z * SE)",
      substituted = paste0("exp(", fmt(log(irr_mh), digits), " + ",
                           fmt(z, digits), " * ", fmt(se, digits), ")"),
      result = hi
    ),
    derivation_step(
      label = "Crude rate ratio, ignoring the strata",
      symbol = "IRR_crude",
      formula = "(A/PT1) / (C/PT0)  on the collapsed table",
      substituted = paste0("(", fmt(crude$a, digits), "/", fmt(crude$pt1, digits),
                           ") / (", fmt(crude$c, digits), "/",
                           fmt(crude$pt0, digits), ")"),
      result = irr_crude,
      note = paste0("The crude estimate differs from the adjusted one by ",
                    fmt(diff_pct, 1L), "%.")
    )
  )

  zero <- which(a == 0 | cc == 0)
  notes <- if (length(zero)) paste0(
    "Stratum ", paste(x$labels[zero], collapse = ", "), " has no cases in one ",
    "group, so its own rate ratio is 0 or infinite. The pooled estimate is ",
    "still defined: the Mantel-Haenszel sums simply take that stratum's ",
    "contribution as it is."
  )

  out <- derivation(
    method = "Mantel-Haenszel rate ratio",
    estimate = irr_mh, symbol = "IRR_MH",
    ci = c(lo, hi), conf_level = conf_level,
    data = x, steps = steps,
    notes = c(
      notes,
      "Pooling assumes one common rate ratio across the strata. If the stratum rate ratios differ a lot, report them separately instead."
    )
  )
  out$stratum_estimates <- stats::setNames(irr_i, x$labels)
  out$crude <- irr_crude
  out
}
