#' Odette's Model (EPRI NP-3319) for Transition Temperature Shift (TTS) Calculation
#'
#' Computes the Transition Temperature Shift (TTS), Chemistry Factor (CF),
#' or Fluence Factor (FF) using the model described in EPRI NP-3319 (1984).
#'
#' This model estimates radiation-induced embrittlement in reactor pressure vessel materials
#' based on copper and nickel content and neutron fluence. It distinguishes between base and weld metals.
#'
#' EPRI NP-3319 equations (5-3) and (5-5) give CF in degrees Celsius.
#' TTS uses the recommended fluence factors on page S-1. For Fahrenheit
#' output, CF and TTS are temperature differences and are multiplied by 9/5.
#' At zero copper, CF and TTS use their limiting value of zero, including
#' when nickel is also zero. FF is independent of composition.
#'
#' @details The recommended weld factor matches Randall (1986, p. 153).
#' @param product_form Character vector. One of \code{"B"}, \code{"F"}, \code{"P"}, or \code{"W"}.
#'   \code{"F"} (forgings) and \code{"P"} (plates) are treated as base metal (\code{"B"}).
#' @param Cu Numeric vector. Copper content in weight percent (wt%). Must be between 0 and 100.
#' @param Ni Numeric vector. Nickel content in weight percent (wt%). Must be between 0 and 100.
#' @param fluence Numeric vector. Neutron fluence in n/cm².
#' @param output Character. One of:
#'   \itemize{
#'     \item \code{"TTS"} – Transition Temperature Shift
#'     \item \code{"CF"} – Chemistry Factor
#'     \item \code{"FF"} – Fluence Factor
#'   }
#' @param output_unit Character. Unit of the output result. One of:
#'   \itemize{
#'     \item \code{"Celsius"} – Return results in degrees Celsius (default)
#'     \item \code{"Fahrenheit"} – Return results in degrees Fahrenheit
#'   }
#'
#' @return A numeric vector. TTS and CF use \code{output_unit}. FF is unitless.
#'
#' @examples
#' # Compute TTS in Celsius
#' Odette_1984(
#'   product_form = "B", Cu = 0.1, Ni = 0.6, fluence = 1e19,
#'   output = "TTS", output_unit = "Celsius"
#' )
#'
#' # Compute CF in Fahrenheit
#' Odette_1984(
#'   product_form = "W", Cu = 0.2, Ni = 0.5,
#'   output = "CF", output_unit = "Fahrenheit"
#' )
#'
#' # Compute FF for fluence only
#' Odette_1984(
#'   product_form = "F", fluence = 1e19,
#'   output = "FF"
#' )
#'
#' @seealso \code{\link{CR3391}}, \code{\link{RG199R2_1988_TTS}}
#' @export
Odette_1984 <- function(product_form = NULL,
                   Cu = NULL,
                   Ni = NULL,
                   fluence = NULL,
                   output = c("TTS", "CF", "FF"),
                   output_unit = c("Celsius", "Fahrenheit")) {
  # Input requirement checks
  if (identical(output, "SD")) {
    stop("Odette_1984 does not support 'SD'. No verified SD is available.",
         call. = FALSE)
  }
  output <- match.arg(output, several.ok = FALSE)
  output_unit <- match.arg(output_unit, several.ok = FALSE)

  if (output %in% c("TTS", "CF") &&
    (is.null(product_form) || is.null(Cu) || is.null(Ni))) {
    stop("For 'TTS' or 'CF' calculation, 'product_form', 'Cu', and 'Ni' must be provided.")
  }
  if (output %in% c("TTS", "FF") && (is.null(product_form) || is.null(fluence))) {
    stop("For 'TTS' or 'FF' calculation, both 'product_form' and 'fluence' must be provided.")
  }

  # Standardize product_form
  product_form <- to_baseweld(product_form)

  # Expand vectors
  expanded <- expand_vectors(product_form, Cu, Ni, fluence)
  pf <- expanded[[1]]
  cu <- expanded[[2]]
  ni <- expanded[[3]]
  fl <- expanded[[4]]

  # Error function (erf)
  erf <- function(x) {
    2 * stats::pnorm(x * sqrt(2)) - 1
  }

  # CF calculation
  calc_cf <- function(product_form, Cu, Ni) {
    stopifnot(is.numeric(Cu), all(Cu >= 0 & Cu <= 100))
    stopifnot(is.numeric(Ni), all(Ni >= 0 & Ni <= 100))

    # Evaluate Ni / Cu only where Cu is positive.
    cf <- numeric(length(Cu))
    positive <- Cu > 0
    Cu <- Cu[positive]
    Ni <- Ni[positive]
    base_cf <- Cu * 216 * (1 + 0.33 * (erf(0.77 * Ni / Cu - 1) + 1))
    weld_cf <- Cu * 200 * (1 + 1.38 * (erf(0.30 * Ni / Cu - 1) + 1))
    cf[positive] <- ifelse(product_form[positive] == "W", weld_cf, base_cf)
    cf
  }

  # FF calculation
  calc_ff <- function(product_form, fluence) {
    stopifnot(is.numeric(fluence), all(fluence >= 0))
    f <- fluence / 1e19
    base_ff <- f^0.28
    weld_ff <- (1 - exp(-f / 0.11))^1.36 * f^0.18

    ifelse(product_form == "B", base_ff,
      ifelse(product_form == "W", weld_ff, NA_real_)
    )
  }

  # TTS calculation
  calc_tts <- function(product_form, Cu, Ni, fluence) {
    cf <- calc_cf(product_form, Cu, Ni)
    ff <- calc_ff(product_form, fluence)
    cf * ff
  }

  # Output calculation
  result <- switch(output,
    "CF" = calc_cf(pf, cu, ni),
    "FF" = calc_ff(pf, fl),
    "TTS" = calc_tts(pf, cu, ni, fl)
  )

  # Equations (5-3) and (5-5) give CF in degC. FF is dimensionless.
  if (output != "FF" && output_unit == "Fahrenheit") {
    result <- unitconv$dC_to_dF(result)
  }

  unname(result)
}

#' @rdname Odette_1984
#' @export
NP3319_1984 <- Odette_1984

#' @rdname Odette_1984
#' @export
NP3319 <- Odette_1984
