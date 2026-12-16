# epibyhand 0.4.0

## New features

* `epi_persontime()` holds cases and person-time at risk for an exposed and an
  unexposed group: the input for rate-based methods, the counterpart of
  `epi2x2()` for studies in which follow-up time varied. It prints with totals
  and the rate in each row.

* `epi_strata()` accepts strata of person-time built with `epi_persontime()`,
  and records which kind of data it holds. Counts and person-time cannot be
  mixed, and four bare numbers are always read as a 2 x 2 table of counts.
  `collapse_strata()` collapses person-time strata into a crude
  `epi_persontime`.

* `incidence_rate()` gives cases per person-time with the exact (Garwood)
  Poisson interval, worked through the chi-squared percentiles a student
  would look up in a table.

* `rate_ratio()` and `rate_difference()` compare the rates in an
  `epi_persontime`, with log-scale and Wald intervals.

* `mh_rate_ratio()` pools person-time strata with the Mantel-Haenszel
  estimator and the Greenland-Robins variance, showing each stratum's
  contribution and the crude rate ratio beside the adjusted one.

* `direct_standardize()` applies a population's stratum rates to a standard
  population's structure, showing the weights, each stratum's contribution
  and the crude rate beside the standardized one. Given a second population,
  it reports the comparative mortality figure (the ratio of the two
  standardized rates) with a log-scale interval. The interval for a
  standardized rate is the hand-computable normal approximation; the
  derivation says that the Fay-Feuer gamma interval is preferred.

* `smr()` computes the standardized mortality (or incidence) ratio by
  indirect standardization, with the exact Poisson interval and, given the
  standard's crude rate, the indirectly adjusted rate. Observed cases may be
  given per stratum or as a total.

* No standard populations are built in: the standard is always supplied.

* Rates are shown per `per` units of person-time ("14.64 per 10,000
  person-years") so that small rates stay readable. By default `per` is the
  smallest power of ten that makes the rates at least 1.

* `ypll()` computes years of potential life lost before an age limit, from
  individual ages at death or from deaths by age group (at the group
  midpoints), with the average years lost per premature death and, given a
  population, the YPLL rate.

* Strata passed to `epi_strata()` as named arguments take their names as
  labels, e.g. `epi_strata(Men = c(10, 20, 5, 40), Women = c(30, 15, 20, 25))`.

* A second vignette, "Rates, person-time and standardization", works one
  cohort through the crude rate ratio, the Mantel-Haenszel rate ratio, direct
  and indirect standardization, and years of potential life lost.

## Bug fixes

* `predictive_value()`'s reading note said "really are case" with the default
  outcome labels. It now reads "really have the outcome" (or "really do not
  have the outcome"), with a custom label added in parentheses.

## Other changes

* Risk- and odds-based functions, and the Mantel-Haenszel functions for
  counts, now stop with a message naming the rate functions when given
  person-time data, instead of failing with an unrelated error.

# epibyhand 0.3.0

## New features

* Derivations now render as typeset mathematics. In a Quarto or R Markdown
  document, a derivation that is the value of a code chunk is displayed with
  fractions, square roots and subscripts instead of console text, and its
  tables become real tables. This works for HTML, PDF and Word output and
  needs no change to existing code. Set `options(epibyhand.knit = "console")`
  to keep the old console style in documents.

* `to_latex()` returns a derivation as a LaTeX fragment for problem sets,
  exams and lecture notes written in LaTeX directly. It needs only
  `\usepackage{amsmath}`. `standalone = TRUE` gives a complete document.

* `to_markdown()` returns the Markdown that documents display, for use outside
  knitr.

* `derivation_step()` gains a `latex` argument, so measures written with
  `derivation()` and `derivation_step()` can typeset their formulas too.

## Internal

* knitr remains in Suggests. The `knit_print()` method is registered lazily and
  exists only when knitr is loaded; `Imports` is still `stats` alone.

* The LaTeX for every built-in formula is written by hand and keyed by the
  exact plain-text formula, so the console and typeset versions cannot drift
  apart silently: editing a formula without updating its LaTeX fails the test
  suite.

# epibyhand 0.2.0

## New features

* `predictive_value()` computes the positive or negative predictive value of a
  diagnostic test, showing sensitivity, specificity and prevalence as separate
  steps. Supplying `prevalence` applies the test to a population other than the
  one in the table, via Bayes' theorem, which is how a test validated in a
  clinic is assessed as a population screen.

## Bug fixes

* `confint()` no longer silently ignores its `level` argument. Intervals are
  computed when the measure is computed, because the derivation displays the
  arithmetic that produced them, so `level` still cannot change the result --
  but it now warns and names the fix (`conf_level` on the measure) instead of
  returning an interval at a different level than the one asked for.

* Step labels no longer paste a custom exposure label directly after "the",
  which produced text such as "Odds of Ill among the ate potato salad". Labels
  now name the epidemiological role and give the user's label in parentheses:
  "Odds of Ill among the exposed (Ate potato salad)". Output is unchanged when
  the default `exposure` labels are used.

# epibyhand 0.1.0

First release.

* `epi2x2()` builds a 2 x 2 table in standard epidemiological orientation.
* `risk_ratio()`, `odds_ratio()` and `risk_difference()` return the measure
  together with the full worked derivation.
* `attributable_fraction()` computes the fraction among the exposed or in the
  population, showing that the direct, Levin and Miettinen formulas agree.
* `epi_strata()` and `collapse_strata()` handle stratified data.
* `mh_odds_ratio()` and `mh_risk_ratio()` pool across strata, printing the
  stratum weights and the crude estimate alongside the adjusted one.
* `homogeneity()` implements the Breslow-Day test with Tarone's correction.
* `check_work()` compares a hand calculation against every step of a
  derivation and reports where it diverged.
* `steps_table()` returns a derivation as a data frame.
* Output detail is controlled with `options(epibyhand.verbose = )` and
  `options(epibyhand.digits = )`.
