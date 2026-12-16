## Years of potential life lost ---------------------------------------------
##
## Each death before a chosen age limit counts the years between the age at
## death and the limit; deaths at or after the limit count nothing. Deaths
## at young ages therefore weigh most, which is the point of the measure.

#' Years of potential life lost, with worked derivation
#'
#' Adds up, over every death before the age `limit`, the years between the
#' age at death and the limit. Give either individual ages at death, or the
#' midpoints of age groups with the number of deaths in each. With a
#' population size, the YPLL rate is also shown.
#'
#' For grouped data the usual convention, followed here, is to take each
#' group's midpoint as the age at death: for the group 45-54, use 50. Choose
#' groups so that the limit falls on a boundary between them; a group that
#' straddles the limit is counted entirely before or entirely after it,
#' depending on its midpoint. There is no interval: YPLL is a descriptive
#' count.
#'
#' @param ages Ages at death, one per death; or, with `deaths`, the midpoint
#'   of each age group.
#' @param deaths Optional. Number of deaths in each age group, when `ages`
#'   are group midpoints.
#' @param limit The age limit. Common choices are 65, 75 (the default) and
#'   life expectancy; the choice changes the answer, so state it.
#' @param population Optional. Size of the population the deaths came from,
#'   to give a YPLL rate.
#' @param per The YPLL rate is shown per this many people. Defaults to 1000.
#' @param labels Optional names for the age groups, e.g. `"45-54"`.
#'
#' @return An `epibyhand_derivation` with YPLL as its estimate. `$rate` holds
#'   the YPLL rate when `population` is given.
#'
#' @references
#' Gardner, J. W. and Sanborn, J. S. (1990). Years of potential life lost
#' (YPLL) -- what does it measure? \emph{Epidemiology}, 1(4), 322-329.
#' \doi{10.1097/00001648-199007000-00012}
#'
#' @examples
#' # Five deaths, ages known
#' ypll(c(2, 34, 58, 71, 80))
#'
#' # Deaths by age group, using group midpoints, in a town of 50,000
#' ypll(ages = c(0.5, 10, 30, 50, 70, 85), deaths = c(4, 2, 10, 25, 60, 90),
#'      labels = c("<1", "1-19", "20-39", "40-59", "60-79", "80+"),
#'      population = 50000)
#' @export
ypll <- function(ages, deaths = NULL, limit = 75, population = NULL,
                 per = 1000, labels = NULL) {
  if (!is.numeric(ages) || !length(ages) || anyNA(ages) ||
      any(!is.finite(ages)) || any(ages < 0)) {
    stop("`ages` must be non-missing ages of zero or more.", call. = FALSE)
  }
  grouped <- !is.null(deaths)
  if (grouped) {
    if (!is.numeric(deaths) || length(deaths) != length(ages) ||
        anyNA(deaths) || any(deaths < 0) || any(deaths != round(deaths))) {
      stop("`deaths` must give a whole number of deaths, zero or more, for ",
           "each of the ", length(ages), " age groups.", call. = FALSE)
    }
  } else {
    deaths <- rep(1, length(ages))
  }
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit <= 0) {
    stop("`limit` must be a single age greater than zero.", call. = FALSE)
  }
  if (!is.null(population) &&
      (!is.numeric(population) || length(population) != 1L ||
       is.na(population) || population <= 0)) {
    stop("`population` must be a single number greater than zero.",
         call. = FALSE)
  }
  if (!is.numeric(per) || length(per) != 1L || is.na(per) || per <= 0) {
    stop("`per` must be a single positive number, e.g. 1000.", call. = FALSE)
  }
  if (!is.null(labels) && length(labels) != length(ages)) {
    stop("`labels` must have one entry per age group.", call. = FALSE)
  }

  digits <- getOption("epibyhand.digits", 4L)
  years_i <- pmax(limit - ages, 0)
  ypll_i <- deaths * years_i
  total <- sum(ypll_i)
  premature <- sum(deaths[ages < limit])

  tab <- data.frame(age_i = ages, deaths_i = deaths, years_lost = years_i,
                    YPLL_i = ypll_i, stringsAsFactors = FALSE)
  if (!grouped) tab$deaths_i <- NULL
  if (!is.null(labels)) tab <- cbind(Group = as.character(labels), tab,
                                     stringsAsFactors = FALSE)

  contributing <- ypll_i[ypll_i > 0]
  steps <- list(
    derivation_step(
      label = paste0("Years lost by each death before age ", fmt(limit, digits)),
      symbol = "YPLL_i", formula = "deaths_i * max(limit - age_i, 0)",
      substituted = NULL, result = NA_real_, table = tab,
      note = paste0(
        if (grouped) "Each group's midpoint stands in for the age at death. "
        else "Each death counts once. ",
        "Deaths at or after age ", fmt(limit, digits),
        " lose no years by this measure and contribute 0.")
    ),
    derivation_step(
      label = "Years of potential life lost",
      symbol = "YPLL", formula = "sum(YPLL_i)",
      substituted = if (!length(contributing)) {
        "no deaths before the limit, so nothing is added"
      } else if (length(contributing) <= 12L) {
        paste(fmt(contributing, digits), collapse = " + ")
      } else {
        paste0("the sum of the ", length(contributing),
               " non-zero entries in the table above")
      },
      result = total
    ),
    derivation_step(
      label = paste0("Deaths before age ", fmt(limit, digits)),
      symbol = "premature",
      formula = "sum(deaths_i with age_i < limit)",
      substituted = NULL,
      result = premature
    )
  )

  if (premature > 0) {
    steps <- c(steps, list(derivation_step(
      label = "Average years lost per premature death",
      symbol = "average", formula = "YPLL / premature",
      substituted = paste0(fmt(total, digits), " / ", fmt(premature, digits)),
      result = total / premature
    )))
  }

  rate <- NULL
  if (!is.null(population)) {
    rate <- total / population * per
    steps <- c(steps, list(derivation_step(
      label = paste0("YPLL rate per ",
                     format(per, big.mark = ",", scientific = FALSE, trim = TRUE),
                     " population"),
      symbol = "rate", formula = "YPLL / population * per",
      substituted = paste0(fmt(total, digits), " / ", fmt(population, digits),
                           " * ", fmt(per, digits)),
      result = rate
    )))
  }

  out <- derivation(
    method = paste0("Years of potential life lost before age ", fmt(limit, digits)),
    estimate = total, symbol = "YPLL",
    steps = steps,
    notes = c(
      paste0("The result depends on the age limit (", fmt(limit, digits),
             " here). Always report it; YPLL figures computed with ",
             "different limits cannot be compared."),
      "YPLL weights a death by how early it came, so it emphasises causes that kill the young, such as injuries, more than a death count does."
    )
  )
  out$rate <- rate
  out$limit <- limit
  out
}
