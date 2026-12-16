## Person-time data ---------------------------------------------------------
##
## The second kind of tabulated data in the package. Where an `epi2x2` holds
## counts of people, an `epi_persontime` holds counts of cases and the
## person-time at risk that produced them:
##
##                Cases   Person-time
##   Exposed         a         PT1
##   Unexposed       c         PT0
##
## There is no "non-case" column: the denominator is time, not people.

#' Build a person-time table
#'
#' Holds the number of cases and the person-time at risk in an exposed and an
#' unexposed group. This is the input to every rate-based method in the
#' package, the counterpart of [epi2x2()] for studies in which people were
#' followed for different lengths of time.
#'
#' @param a Cases among the exposed.
#' @param pt1 Person-time at risk among the exposed.
#' @param c Cases among the unexposed.
#' @param pt0 Person-time at risk among the unexposed.
#' @param exposure Length-2 character vector labelling the rows.
#' @param outcome Length-1 character vector naming the outcome.
#' @param time_unit Name of the person-time unit, used as a column heading,
#'   e.g. `"person-years"` or `"person-months"`.
#'
#' @return An object of class `epi_persontime`.
#'
#' @examples
#' epi_persontime(41, 28010, 15, 19017)
#' epi_persontime(41, 28010, 15, 19017,
#'                exposure = c("Smokers", "Non-smokers"),
#'                outcome = "CHD death")
#' @export
epi_persontime <- function(a, pt1 = NULL, c = NULL, pt0 = NULL,
                           exposure = c("Exposed", "Unexposed"),
                           outcome = "Case",
                           time_unit = "person-years") {

  if (inherits(a, "epi_persontime")) return(a)
  if (inherits(a, "epi2x2") || is.matrix(a) || is.table(a)) {
    stop("`epi_persontime()` takes four numbers: cases and person-time in ",
         "each group. For a 2 x 2 table of counts, use `epi2x2()`.",
         call. = FALSE)
  }
  if (is.null(pt1) || is.null(c) || is.null(pt0)) {
    stop("Supply four numbers: cases and person-time among the exposed ",
         "(a, pt1), then among the unexposed (c, pt0).", call. = FALSE)
  }

  vals <- list(a = a, pt1 = pt1, c = c, pt0 = pt0)
  for (nm in names(vals)) {
    v <- vals[[nm]]
    if (!is.numeric(v) || length(v) != 1L || is.na(v)) {
      stop("`", nm, "` must be a single non-missing number.", call. = FALSE)
    }
  }
  for (nm in c("a", "c")) {
    v <- vals[[nm]]
    if (v < 0 || v != round(v)) {
      stop("`", nm, "` is a count of cases and must be a whole number ",
           "of zero or more.", call. = FALSE)
    }
  }
  for (nm in c("pt1", "pt0")) {
    v <- vals[[nm]]
    if (!is.finite(v) || v <= 0) {
      stop("`", nm, "` is person-time at risk and must be greater than zero.",
           call. = FALSE)
    }
  }
  if (length(exposure) != 2L) {
    stop("`exposure` must have two labels.", call. = FALSE)
  }
  if (length(outcome) != 1L) {
    stop("`outcome` must be a single label: a person-time table has a ",
         "column of cases, not a case/non-case pair.", call. = FALSE)
  }
  if (!is.character(time_unit) || length(time_unit) != 1L) {
    stop("`time_unit` must be a single label, e.g. \"person-years\".",
         call. = FALSE)
  }

  structure(
    list(
      a = a, pt1 = pt1, c = c, pt0 = pt0,
      exposure = as.character(exposure),
      outcome = as.character(outcome),
      time_unit = time_unit
    ),
    class = "epi_persontime"
  )
}

#' A person-time table with totals and rates as a data frame
#' @keywords internal
#' @noRd
persontime_frame <- function(t) {
  cases <- c(t$a, t$c, t$a + t$c)
  pt <- c(t$pt1, t$pt0, t$pt1 + t$pt0)
  df <- data.frame(
    c(t$exposure, "Total"), cases, pt, cases / pt,
    stringsAsFactors = FALSE, check.names = FALSE
  )
  names(df) <- c(" ", t$outcome, sentence_case(t$time_unit), "Rate")
  df
}

#' @keywords internal
#' @noRd
sentence_case <- function(s) {
  paste0(toupper(substring(s, 1L, 1L)), substring(s, 2L))
}

#' Format a rate for display: significant figures, never scientific
#'
#' Rates per person-time are often small (0.00079), so rounding to a fixed
#' number of decimal places would show 0.0008 or even 0.
#' @keywords internal
#' @noRd
fmt_rate <- function(x, digits = getOption("epibyhand.digits", 4L)) {
  vapply(x, function(v) {
    if (is.na(v)) return("NA")
    trimws(format(signif(v, digits), scientific = FALSE, drop0trailing = TRUE))
  }, character(1L))
}

#' Print a person-time table with totals and rates
#'
#' @param x An `epi_persontime`.
#' @param indent Character prefix for each line.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
print.epi_persontime <- function(x, indent = "", ...) {
  df <- persontime_frame(x)
  cols <- list(
    df[[1L]],
    format(df[[2L]], trim = TRUE),
    format(df[[3L]], trim = TRUE, scientific = FALSE, big.mark = ""),
    fmt_rate(df[[4L]])
  )
  heads <- names(df)
  w <- mapply(function(h, v) max(nchar(c(h, v))), heads, cols)

  pad <- function(s, w, left = FALSE) {
    sp <- strrep(" ", pmax(w - nchar(s), 0L))
    if (left) paste0(s, sp) else paste0(sp, s)
  }
  line <- function(vals) {
    paste0(indent, pad(vals[1L], w[1L], left = TRUE), "  ",
           paste(mapply(pad, vals[-1L], w[-1L]), collapse = "  "))
  }
  cat(line(c("", heads[-1L])), "\n", sep = "")
  for (i in 1:3) {
    cat(line(vapply(cols, `[`, "", i)), "\n", sep = "")
  }
  invisible(x)
}

#' Stop if a function for counts is given person-time data
#' @keywords internal
#' @noRd
reject_persontime <- function(x) {
  is_pt <- inherits(x, "epi_persontime") ||
    (inherits(x, "epi_strata") && identical(x$kind, "persontime"))
  if (is_pt) {
    stop("This is person-time data. Risks and odds need counts of people ",
         "(a 2 x 2 table from `epi2x2()`); for person-time use ",
         "`incidence_rate()`, `rate_ratio()`, `rate_difference()` or ",
         "`mh_rate_ratio()`.", call. = FALSE)
  }
  invisible(x)
}
