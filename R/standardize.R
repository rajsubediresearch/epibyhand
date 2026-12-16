## Standardization --------------------------------------------------------
##
## Direct standardization applies a population's own stratum rates to a
## standard population's structure; indirect standardization applies a
## standard's rates to the population's own person-time and compares the
## expected count with the observed (the SMR). Both are arithmetic a student
## does with a calculator and a table, and the steps show that table.
##
## Standard populations are always supplied by the user. The package ships
## no standard populations: every choice of standard is a choice the student
## should see being made.

#' @keywords internal
#' @noRd
check_strata_inputs <- function(cases, pt, labels, what = "cases") {
  k <- length(pt)
  if (!is.numeric(cases) || !is.numeric(pt) || anyNA(cases) || anyNA(pt)) {
    stop("`", what, "` and `pt` must be non-missing numbers.", call. = FALSE)
  }
  if (length(cases) != k) {
    stop("`", what, "` and `pt` must have one entry per stratum (",
         length(cases), " and ", k, " given).", call. = FALSE)
  }
  if (any(cases < 0) || any(cases != round(cases))) {
    stop("`", what, "` are counts and must be whole numbers of zero or more.",
         call. = FALSE)
  }
  if (any(!is.finite(pt)) || any(pt <= 0)) {
    stop("Every entry of `pt` must be greater than zero.", call. = FALSE)
  }
  if (is.null(labels)) labels <- names(pt) %||% names(cases)
  if (is.null(labels)) labels <- paste("Stratum", seq_len(k))
  if (length(labels) != k) {
    stop("`labels` must have one entry per stratum.", call. = FALSE)
  }
  as.character(labels)
}

#' The worked direct standardization of one population
#' @keywords internal
#' @noRd
dsr_steps <- function(cases, pt, w, labels, per, digits, z, conf_level,
                      symbol, who) {
  pct <- round(conf_level * 100)
  rate_i <- cases / pt * per
  term_i <- w * rate_i
  dsr <- sum(term_i)
  var_i <- w^2 * cases / pt^2 * per^2
  se <- sqrt(sum(var_i))
  lo <- dsr - z * se
  hi <- dsr + z * se
  crude <- sum(cases) / sum(pt) * per
  suffix <- if (nzchar(who)) paste0(", ", who) else ""

  steps <- list(
    derivation_step(
      label = paste0("Stratum rates and weighted rates", suffix),
      symbol = NULL,
      formula = "rate_i = cases_i / PT_i * per     w_i * rate_i",
      substituted = NULL, result = NA_real_,
      table = data.frame(
        Stratum = labels, cases_i = cases, PT_i = pt, rate_i = rate_i,
        w_i = w, w_rate = term_i,
        stringsAsFactors = FALSE, check.names = FALSE
      )
    ),
    derivation_step(
      label = paste0("Directly standardized rate", suffix),
      symbol = symbol,
      formula = "sum(w_i * rate_i)",
      substituted = paste(fmt(term_i, digits), collapse = " + "),
      result = dsr,
      note = "The population's own rates, averaged with the standard population's weights: the rate this population would have if it had the standard's structure."
    ),
    derivation_step(
      label = paste0("Standard error of ", symbol, suffix),
      symbol = "SE",
      formula = "sqrt( sum(w_i^2 * rate_i^2 / cases_i) )",
      substituted = paste0("sqrt(", paste(fmt_rate(var_i, digits),
                                          collapse = " + "), ")"),
      result = se,
      note = "Treating each stratum's cases as a Poisson count, its rate has variance rate_i^2 / cases_i; the weights are fixed, so they enter squared. A stratum with no cases contributes 0."
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit", suffix),
      symbol = "lower", formula = "DSR - z * SE",
      substituted = paste0(fmt(dsr, digits), " - ", fmt(z, digits), " * ",
                           fmt(se, digits)),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit", suffix),
      symbol = "upper", formula = "DSR + z * SE",
      substituted = paste0(fmt(dsr, digits), " + ", fmt(z, digits), " * ",
                           fmt(se, digits)),
      result = hi
    ),
    derivation_step(
      label = paste0("Crude rate, for comparison", suffix),
      symbol = "crude", formula = "sum(cases_i) / sum(PT_i) * per",
      substituted = paste0(fmt(sum(cases), digits), " / ", fmt(sum(pt), digits),
                           " * ", fmt(per, digits)),
      result = crude,
      note = "The crude rate weights each stratum by the population's own person-time. The difference from the standardized rate is the effect of the population's structure."
    )
  )
  list(dsr = dsr, se = se, lo = lo, hi = hi, crude = crude, steps = steps)
}

#' Direct standardization, with worked derivation
#'
#' Applies a population's stratum-specific rates (usually age-specific) to
#' the structure of a standard population, giving the rate the population
#' would have if it had the standard's make-up. Given a second population,
#' standardizes both to the same standard and reports their ratio, the
#' comparative mortality figure (CMF), which is free of the difference in
#' structure between them.
#'
#' The interval for a standardized rate is the normal approximation with
#' variance \eqn{\sum w_i^2 d_i / PT_i^2}{sum(w_i^2 d_i / PT_i^2)}, which can
#' be computed by hand. The gamma interval of Fay and Feuer (1997) has better
#' coverage when counts are small but cannot be; the derivation says so. The
#' interval for the CMF is built on the log scale.
#'
#' Mid-year population counts may be used in place of person-time: a
#' population of 5,000 followed for one year is 5,000 person-years.
#'
#' @param cases Cases (or deaths) in each stratum.
#' @param pt Person-time, or mid-year population, in each stratum.
#' @param standard The standard population in each stratum: counts or
#'   proportions. They are turned into weights that sum to 1, so either
#'   works. No standard populations are built in; supply your own.
#' @param cases2,pt2 Optional. The same for a second population, to compare
#'   with the first.
#' @param labels Stratum names, e.g. age groups. Taken from the names of
#'   `pt` or `cases` if not given.
#' @param groups Names of the two populations, used when comparing.
#' @param conf_level Confidence level for the intervals.
#' @param per Rates are shown per this much person-time. By default the
#'   smallest power of ten that makes the crude rates at least 1.
#' @param time_unit Name of the person-time unit.
#'
#' @return An `epibyhand_derivation`. Its estimate is the standardized rate
#'   per `per` units, or the CMF when a second population is given; `$dsr`
#'   holds the standardized rate(s) and `$per` the multiplier.
#'
#' @references
#' Breslow, N. E. and Day, N. E. (1987). \emph{Statistical Methods in Cancer
#' Research, Volume II: The Design and Analysis of Cohort Studies}. IARC
#' Scientific Publications No. 82. Lyon: IARC.
#'
#' Fay, M. P. and Feuer, E. J. (1997). Confidence intervals for directly
#' standardized rates: a method based on the gamma distribution.
#' \emph{Statistics in Medicine}, 16(7), 791-801.
#'
#' @examples
#' # Deaths and mid-year population by age in two towns, standardized to a
#' # standard population of your choosing
#' std <- c("0-39" = 60000, "40-64" = 30000, "65+" = 10000)
#' direct_standardize(
#'   cases = c(20, 90, 400), pt = c(40000, 30000, 20000), standard = std
#' )
#'
#' direct_standardize(
#'   cases  = c(20, 90, 400), pt  = c(40000, 30000, 20000),
#'   cases2 = c(45, 60, 100), pt2 = c(60000, 20000, 5000),
#'   standard = std, groups = c("Town A", "Town B")
#' )
#' @export
direct_standardize <- function(cases, pt, standard, cases2 = NULL, pt2 = NULL,
                               labels = NULL,
                               groups = c("Population 1", "Population 2"),
                               conf_level = 0.95, per = NULL,
                               time_unit = "person-years") {
  if (is.null(labels)) labels <- names(standard)
  labels <- check_strata_inputs(cases, pt, labels)
  k <- length(pt)
  if (!is.numeric(standard) || length(standard) != k || anyNA(standard) ||
      any(standard < 0) || sum(standard) <= 0) {
    stop("`standard` must give a non-negative size for each of the ", k,
         " strata, not all zero.", call. = FALSE)
  }
  compare <- !is.null(cases2) || !is.null(pt2)
  if (compare) {
    if (is.null(cases2) || is.null(pt2)) {
      stop("To compare two populations, give both `cases2` and `pt2`.",
           call. = FALSE)
    }
    check_strata_inputs(cases2, pt2, labels, what = "cases2")
    if (length(groups) != 2L) {
      stop("`groups` must name the two populations.", call. = FALSE)
    }
  }

  digits <- getOption("epibyhand.digits", 4L)
  z <- zcrit(conf_level)
  pct <- round(conf_level * 100)
  crude_rates <- sum(cases) / sum(pt)
  if (compare) crude_rates <- c(crude_rates, sum(cases2) / sum(pt2))
  per <- check_per(per, crude_rates)
  pp <- per_phrase(per, time_unit)
  standard <- unname(standard)
  w <- standard / sum(standard)

  weight_step <- derivation_step(
    label = "Weights from the standard population",
    symbol = "w_i", formula = "N_i / sum(N)",
    substituted = NULL, result = NA_real_,
    table = data.frame(Stratum = labels, N_i = standard, w_i = w,
                       stringsAsFactors = FALSE),
    note = "The weights sum to 1. Every population standardized to this standard gets the same weights, which is what makes standardized rates comparable."
  )

  zero <- labels[cases == 0 | (if (compare) cases2 == 0 else FALSE)]
  base_notes <- c(
    if (length(zero)) paste0(
      "Stratum ", paste(zero, collapse = ", "), " has no cases, so its rate ",
      "is 0 and contributes nothing to the variance. The normal interval is ",
      "least reliable when counts are this small."),
    paste0("The interval for a standardized rate is the normal approximation. ",
           "The gamma interval of Fay and Feuer (1997) is preferred, ",
           "especially when some strata have few cases, but it cannot be ",
           "computed by hand.")
  )

  if (!compare) {
    one <- dsr_steps(cases, pt, w, labels, per, digits, z, conf_level,
                     symbol = "DSR", who = "")
    notes <- base_notes
    if (one$lo < 0) notes <- c(paste0(
      "The lower limit is below zero, which no rate can be. That is the ",
      "normal approximation failing with small counts; the gamma interval ",
      "would not do this."), notes)
    out <- derivation(
      method = paste("Directly standardized rate", pp),
      estimate = one$dsr, symbol = "DSR",
      ci = c(one$lo, one$hi), conf_level = conf_level,
      steps = c(list(weight_step), one$steps), notes = notes
    )
    out$dsr <- one$dsr
    out$per <- per
    return(out)
  }

  p1 <- dsr_steps(cases, pt, w, labels, per, digits, z, conf_level,
                  symbol = "DSR1", who = groups[1L])
  p2 <- dsr_steps(cases2, pt2, w, labels, per, digits, z, conf_level,
                  symbol = "DSR2", who = groups[2L])
  # The per-population interval steps are kept for teaching, but the
  # interval reported is the CMF's.
  cmf <- p1$dsr / p2$dsr
  se_log <- sqrt(p1$se^2 / p1$dsr^2 + p2$se^2 / p2$dsr^2)
  lo <- exp(log(cmf) - z * se_log)
  hi <- exp(log(cmf) + z * se_log)
  crude_ratio <- p1$crude / p2$crude

  ratio_steps <- list(
    derivation_step(
      label = paste0("Comparative mortality figure: ", groups[1L], " vs ",
                     groups[2L]),
      symbol = "CMF", formula = "DSR1 / DSR2",
      substituted = paste0(fmt(p1$dsr, digits), " / ", fmt(p2$dsr, digits)),
      result = cmf,
      note = paste0("The crude rate ratio is ", fmt(crude_ratio, digits),
                    ". The difference between the two is the confounding by ",
                    "the strata that standardization removes.")
    ),
    derivation_step(
      label = "Standard error of log(CMF)",
      symbol = "SE",
      formula = "sqrt( SE1^2/DSR1^2 + SE2^2/DSR2^2 )",
      substituted = paste0("sqrt(", fmt(p1$se, digits), "^2/",
                           fmt(p1$dsr, digits), "^2 + ", fmt(p2$se, digits),
                           "^2/", fmt(p2$dsr, digits), "^2)"),
      result = se_log,
      note = "SE1 and SE2 are the standard errors of the two standardized rates, from the steps above."
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit"),
      symbol = "lower", formula = "exp(log(CMF) - z * SE)",
      substituted = paste0("exp(", fmt(log(cmf), digits), " - ", fmt(z, digits),
                           " * ", fmt(se_log, digits), ")"),
      result = lo
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit"),
      symbol = "upper", formula = "exp(log(CMF) + z * SE)",
      substituted = paste0("exp(", fmt(log(cmf), digits), " + ", fmt(z, digits),
                           " * ", fmt(se_log, digits), ")"),
      result = hi
    )
  )

  out <- derivation(
    method = "Comparative mortality figure (ratio of directly standardized rates)",
    estimate = cmf, symbol = "CMF",
    ci = c(lo, hi), conf_level = conf_level,
    steps = c(list(weight_step), p1$steps, p2$steps, ratio_steps),
    notes = c(
      base_notes,
      "The CMF depends on the standard chosen. With a different standard the ratio can change, and if the stratum rate ratios differ a lot it can change a great deal."
    )
  )
  out$dsr <- stats::setNames(c(p1$dsr, p2$dsr), groups)
  out$crude <- crude_ratio
  out$per <- per
  out
}

## ---- indirect standardization: the SMR -----------------------------------

#' Standardized mortality (or incidence) ratio, with worked derivation
#'
#' Indirect standardization: applies a standard population's stratum rates
#' to the study population's own person-time to get the number of cases
#' expected if the study population had the standard's rates, then divides
#' the observed number by it. Useful when the study population is small, so
#' that its own stratum rates are too unstable for direct standardization,
#' or when only its total number of cases is known.
#'
#' The interval is the exact Poisson interval, from percentiles of the
#' chi-squared distribution with whole-number degrees of freedom that can be
#' read from a printed table.
#'
#' @param cases Observed cases: one number per stratum, or the total.
#' @param pt Person-time, or mid-year population, in each stratum of the
#'   study population.
#' @param standard_rates The standard population's rate in each stratum,
#'   per `rate_per` units of person-time.
#' @param rate_per The units of `standard_rates`, e.g. `1e5` for rates per
#'   100,000. Defaults to 1, rates per person-year.
#' @param standard_crude Optional. The standard population's crude rate,
#'   per `rate_per`. If given, the indirectly adjusted rate (SMR times this)
#'   is also shown.
#' @param labels Stratum names. Taken from the names of `pt` if not given.
#' @param conf_level Confidence level for the interval.
#' @param time_unit Name of the person-time unit.
#'
#' @return An `epibyhand_derivation` with the SMR as its estimate. `$observed`
#'   and `$expected` hold O and E; `$adjusted_rate` the indirectly adjusted
#'   rate when `standard_crude` is given.
#'
#' @references
#' Breslow, N. E. and Day, N. E. (1987). \emph{Statistical Methods in Cancer
#' Research, Volume II: The Design and Analysis of Cohort Studies}. IARC
#' Scientific Publications No. 82. Lyon: IARC.
#'
#' @examples
#' # 40 deaths observed in an occupational cohort; national rates per 100,000
#' smr(cases = 40,
#'     pt = c("40-49" = 12000, "50-59" = 8000, "60-69" = 3000),
#'     standard_rates = c(150, 400, 1100), rate_per = 1e5)
#' @export
smr <- function(cases, pt, standard_rates, rate_per = 1,
                standard_crude = NULL, labels = NULL, conf_level = 0.95,
                time_unit = "person-years") {
  k <- length(pt)
  total_only <- length(cases) == 1L && k > 1L
  labels <- check_strata_inputs(if (total_only) rep(0, k) else cases, pt,
                                labels %||% names(standard_rates))
  if (total_only && (!is.numeric(cases) || is.na(cases) || cases < 0 ||
                     cases != round(cases))) {
    stop("`cases` must be a whole number of zero or more.", call. = FALSE)
  }
  if (!is.numeric(standard_rates) || length(standard_rates) != k ||
      anyNA(standard_rates) || any(standard_rates < 0)) {
    stop("`standard_rates` must give a non-negative rate for each of the ", k,
         " strata.", call. = FALSE)
  }
  if (!is.numeric(rate_per) || length(rate_per) != 1L || is.na(rate_per) ||
      rate_per <= 0) {
    stop("`rate_per` must be a single positive number, e.g. 1e5.",
         call. = FALSE)
  }
  if (!is.null(standard_crude) &&
      (!is.numeric(standard_crude) || length(standard_crude) != 1L ||
       is.na(standard_crude) || standard_crude < 0)) {
    stop("`standard_crude` must be a single non-negative rate.", call. = FALSE)
  }

  digits <- getOption("epibyhand.digits", 4L)
  alpha <- 1 - conf_level
  pct <- round(conf_level * 100)
  standard_rates <- unname(standard_rates)

  e_i <- pt * standard_rates / rate_per
  E <- sum(e_i)
  if (E <= 0) {
    stop("The expected number of cases is zero, so the SMR is undefined: ",
         "every standard rate is zero.", call. = FALSE)
  }
  O <- sum(cases)
  ratio <- O / E
  q_lo <- if (O == 0) 0 else stats::qchisq(alpha / 2, 2 * O)
  q_hi <- stats::qchisq(1 - alpha / 2, 2 * O + 2)
  lo <- q_lo / (2 * E)
  hi <- q_hi / (2 * E)

  rp <- per_phrase(rate_per, time_unit)
  tab <- data.frame(Stratum = labels, PT_i = unname(pt),
                    lambda_i = standard_rates, E_i = unname(e_i),
                    stringsAsFactors = FALSE)
  if (!total_only) tab$O_i <- unname(cases)

  steps <- list(
    derivation_step(
      label = "Expected cases in each stratum, at the standard's rates",
      symbol = "E_i", formula = "PT_i * lambda_i / rate_per",
      substituted = NULL, result = NA_real_, table = tab,
      note = paste0("lambda_i is the standard population's rate ", rp,
                    if (rate_per != 1) paste0(", so dividing by ",
                      fmt(rate_per, digits), " turns it into a rate per ",
                      sub("s$", "", time_unit)), ".")
    ),
    derivation_step(
      label = "Observed cases",
      symbol = "O",
      formula = if (total_only) "supplied" else "sum(O_i)",
      substituted = if (total_only) NULL else
        paste(fmt(cases, digits), collapse = " + "),
      result = O
    ),
    derivation_step(
      label = "Expected cases",
      symbol = "E", formula = "sum(E_i)",
      substituted = paste(fmt(e_i, digits), collapse = " + "),
      result = E
    ),
    derivation_step(
      label = "Standardized ratio",
      symbol = "SMR", formula = "O / E",
      substituted = paste0(fmt(O, digits), " / ", fmt(E, digits)),
      result = ratio,
      note = paste0(
        if (ratio > 1) "Above 1: more" else if (ratio < 1) "Below 1: fewer" else "Exactly 1: as many",
        " cases than the standard's rates would produce in this ",
        "population's person-time.")
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, lower limit, exact Poisson"),
      symbol = "lower",
      formula = "chi2(alpha/2, df = 2*O) / (2*E)",
      substituted = if (O == 0) {
        "no cases were observed, so the lower limit is 0"
      } else {
        paste0("chi2(", fmt(alpha / 2, digits), ", df = ", fmt(2 * O, digits),
               ") / (2 * ", fmt(E, digits), ") = ", fmt(q_lo, digits), " / ",
               fmt(2 * E, digits))
      },
      result = lo,
      note = if (O > 0) paste0(
        "chi2(p, df) is the value below which a proportion p of the ",
        "chi-squared distribution with df degrees of freedom lies: from a ",
        "table, or qchisq(", fmt(alpha / 2, digits), ", ", fmt(2 * O, digits),
        ") in R.")
    ),
    derivation_step(
      label = paste0(pct, "% confidence interval, upper limit, exact Poisson"),
      symbol = "upper",
      formula = "chi2(1 - alpha/2, df = 2*O + 2) / (2*E)",
      substituted = paste0("chi2(", fmt(1 - alpha / 2, digits), ", df = ",
                           fmt(2 * O + 2, digits), ") / (2 * ", fmt(E, digits),
                           ") = ", fmt(q_hi, digits), " / ",
                           fmt(2 * E, digits)),
      result = hi
    )
  )

  adjusted <- NULL
  if (!is.null(standard_crude)) {
    adjusted <- ratio * standard_crude
    steps <- c(steps, list(derivation_step(
      label = paste("Indirectly adjusted rate,", rp),
      symbol = "adjusted", formula = "SMR * crude rate of the standard",
      substituted = paste0(fmt(ratio, digits), " * ", fmt(standard_crude, digits)),
      result = adjusted,
      note = paste0("Its interval is the SMR's, times the same crude rate: ",
                    fmt(lo * standard_crude, digits), " to ",
                    fmt(hi * standard_crude, digits), ".")
    )))
  }

  out <- derivation(
    method = "Standardized mortality ratio (indirect standardization)",
    estimate = ratio, symbol = "SMR",
    ci = c(lo, hi), conf_level = conf_level,
    steps = steps,
    notes = c(
      "Each SMR is weighted by its own population's person-time, so SMRs of two different populations against the same standard are not, strictly, comparable with each other. Each compares one population with the standard.",
      "The exact interval treats the observed count as Poisson and the expected count as fixed; it is conservative, its coverage at least the stated level."
    )
  )
  out$observed <- O
  out$expected <- E
  out$adjusted_rate <- adjusted
  out
}
