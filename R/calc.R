# calc.R
#
# Pure helper functions behind the AU calculation and the column guessing.
# They hold no Shiny state, so the modules call them and the test suite can
# check them directly without starting a session.

#' Conversion constant from grams per square foot to pounds per acre
#'
#' 1 g/ft^2 = 43,560 ft^2/acre / 453.592 g/lb = 96.033 lb/acre.
#' @keywords internal
K_CONST <- 96.033

#' Coerce a vector to numeric
#'
#' Numbers stored as text (including thousands separators such as "1,250")
#' are converted; anything that cannot be parsed becomes `NA`.
#'
#' @param x A vector.
#' @return A numeric vector the same length as `x`.
#' @keywords internal
numify <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", "", as.character(x))))
}

#' Find the first column name matching any of several patterns
#'
#' Patterns are tried in order and the first match wins. If nothing matches,
#' the first remaining candidate is returned.
#'
#' @param nm Character vector of column names.
#' @param patterns Regular expressions, most specific first.
#' @param exclude Column names that must never be chosen.
#' @return A single column name, or `NULL` if no candidates remain.
#' @keywords internal
guess_column <- function(nm, patterns, exclude = character()) {
  candidates <- setdiff(nm, exclude)
  for (pat in patterns) {
    hits <- candidates[grepl(pat, candidates, ignore.case = TRUE)]
    if (length(hits) > 0) return(hits[1])
  }
  if (length(candidates) > 0) candidates[1] else NULL
}

#' Guess the grass % and dry weight columns
#'
#' @param nm Character vector of (cleaned) column names.
#' @return A list with elements `grass` and `dry`, each a single column name
#'   or `NULL` when `nm` is empty.
#' @keywords internal
guess_au_columns <- function(nm) {
  if (!length(nm)) return(list(grass = NULL, dry = NULL))

  grass_guess <- guess_column(
    nm,
    patterns = c(
      "grass.*(pct|percent|percentage|prop)",
      "(pct|percent).*grass",
      "^grasses$",
      "^grass$",
      "grasses",
      "grass"
    ),
    exclude = c("prairie_unit")
  )

  dry_guess <- guess_column(
    nm,
    patterns = c(
      "^dry_wegith$",
      "dry.*weight",
      "dry.*wt",
      "weight.*dry",
      "gram",
      "g_sq",
      "gper",
      "dry"
    ),
    exclude = c("prairie_unit", grass_guess)
  )

  fallback_grass <- setdiff(nm, "prairie_unit")
  if (!length(fallback_grass)) fallback_grass <- nm
  fallback_grass <- fallback_grass[1]

  fallback_dry <- setdiff(nm, c("prairie_unit", grass_guess))
  if (!length(fallback_dry)) fallback_dry <- setdiff(nm, "prairie_unit")
  if (!length(fallback_dry)) fallback_dry <- nm
  fallback_dry <- fallback_dry[1]

  list(
    grass = if (is.null(grass_guess)) fallback_grass else grass_guess,
    dry = if (is.null(dry_guess)) fallback_dry else dry_guess
  )
}

#' Normalize grass values to percents between 0 and 100
#'
#' Values that look like proportions (all at most 1.05, or at least 80% of
#' them at most 1) are multiplied by 100. Values outside 0-100 are then
#' clamped to the bounds. `NA` stays `NA`.
#'
#' @param x Numeric vector of grass values.
#' @return A list with `pct` (the normalized values), `converted` (`TRUE` if
#'   proportions were scaled to percents) and `clamped` (`TRUE` if any value
#'   was clamped).
#' @keywords internal
normalize_grass_pct <- function(x) {
  converted <- FALSE
  clamped <- FALSE

  if (any(!is.na(x))) {
    prop_like <- (max(x, na.rm = TRUE) <= 1.05) ||
      (mean(x <= 1, na.rm = TRUE) >= 0.80)
    if (prop_like) {
      x <- x * 100
      converted <- TRUE
    }
  }

  if (any(x < 0 | x > 100, na.rm = TRUE)) {
    x <- pmin(pmax(x, 0), 100)
    clamped <- TRUE
  }

  list(pct = x, converted = converted, clamped = clamped)
}

#' Per-sample contribution to the AU numerator
#'
#' Computes \eqn{w_i \cdot g_i \cdot K} for each sample, with \eqn{g_i} as a
#' proportion. Samples missing either value give `NA`.
#'
#' @param dry_weight Dry weight of each sample, grams per ft^2.
#' @param grass_pct Grass percent of each sample, 0-100.
#' @param k_const Conversion constant, see [K_CONST].
#' @return A numeric vector of components, pounds per acre.
#' @keywords internal
au_components <- function(dry_weight, grass_pct, k_const = K_CONST) {
  usable <- !is.na(grass_pct) & !is.na(dry_weight)
  ifelse(usable, dry_weight * (grass_pct / 100) * k_const, NA_real_)
}

#' Animal units supported by a pasture
#'
#' \deqn{AUs = \frac{A \cdot L \cdot \sum (w_i g_i K)}{C \cdot n}}
#'
#' @param acreage Pasture acreage, A.
#' @param sum_component Sum of [au_components()] over usable samples.
#' @param n_usable Number of usable samples, n.
#' @param intake Forage consumed per AU per year in pounds, C.
#' @param limit_factor Percent of forage available to grazing animals, L
#'   (for example 40 for 40%).
#' @return A single number, or `NA` if it cannot be computed.
#' @keywords internal
calc_aus <- function(acreage, sum_component, n_usable, intake, limit_factor) {
  if (is.na(n_usable) || n_usable <= 0) return(NA_real_)
  acreage * sum_component * (limit_factor / 100) / (intake * n_usable)
}
