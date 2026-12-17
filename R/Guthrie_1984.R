#' Guthrie (1984) plate and weld Charpy trend curves
#'
#' Predicts the 41 J transition temperature shift in degrees Celsius by
#' default. Uses the printed coefficients in equations (5a)-(6b), including
#' separate fluence exponents for plate and weld metal.
#' [CR3391()] also uses this implementation.
#'
#' @param product_form Plate ("P") or weld ("W"). Package base metal codes
#'   "B" and "F" select the plate equation. No forging equation was fitted.
#' @param Cu,Ni Copper and nickel in weight percent, required for CF and TTS.
#' @param fluence Neutron fluence above 1 MeV in n/cm^2, for FF and TTS.
#' @param output Shift ("TTS"), chemistry factor ("CF"), dimensionless
#'   fluence factor ("FF"), or published residual standard deviation ("SD").
#' @param output_unit Unit for TTS, CF and SD. SD is 17.2 degrees Fahrenheit
#'   for plate and 28.2 for weld. It is not a prediction interval.
#' @details Scalar inputs are expanded to the common vector length.
#'   At zero copper and zero fluence the respective limits are used.
#'   No lower bound is applied to the chemistry factor.
#' @return A numeric vector.
#' @references Guthrie, G. L. (1984). Charpy Trend Curves Based on 177 PWR
#'   Data Points. NUREG/CR-3391, Vol. 2, HEDL-3 to HEDL-15, April 1984.
#' @examples
#' Guthrie_1984(c("P", "W"), 0.2, 0.5, 1e18)
#' Guthrie_1984("W", fluence = 1e18, output = "FF")
#' Guthrie_1984("P", output = "SD", output_unit = "Fahrenheit")
#' @export
Guthrie_1984 <- function(product_form, Cu = NULL, Ni = NULL, fluence = NULL,
                         output = c("TTS", "CF", "FF", "SD"),
                         output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  stopifnot(length(product_form) > 0)
  if (output %in% c("TTS", "CF")) {
    stopifnot(is.numeric(Cu), length(Cu) > 0, all(Cu >= 0 & Cu <= 100))
    stopifnot(is.numeric(Ni), length(Ni) > 0, all(Ni >= 0 & Ni <= 100))
  }
  if (output %in% c("TTS", "FF")) {
    stopifnot(is.numeric(fluence), length(fluence) > 0,
              all(is.finite(fluence) & fluence >= 0))
  }
  x <- expand_vectors(weld = to_baseweld(product_form) == "W",
                      Cu = Cu, Ni = Ni, fluence = fluence)
  if (output %in% c("TTS", "CF")) {
    Cu <- x$Cu
    Ni <- x$Ni
    plate <- ifelse(Cu == 0, -38.39,
                    -38.39 + 555.6 * Cu + 480.1 * Cu * tanh(0.353 * Ni / Cu))
    weld <- 624 * Cu - 333.1 * sqrt(Cu * Ni) + 251.2 * Ni
    cf <- ifelse(x$weld, weld, plate)
  }
  if (output %in% c("TTS", "FF")) {
    f <- x$fluence / 1e19
    n <- ifelse(x$weld, 0.28185 - 0.0409 * log(f), 0.2661 - 0.0449 * log(f))
    ff <- f^n
    if (output == "FF") return(unname(ff))
  }
  value <- switch(
    output, TTS = cf * ff, CF = cf, SD = ifelse(x$weld, 28.2, 17.2)
  )
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}

#' @rdname Guthrie_1984
#' @export
CR3391V2_1984 <- Guthrie_1984

#' Guthrie's NUREG/CR-3391 plate and weld correlations
#'
#' Uses [Guthrie_1984()] for the equations in NUREG/CR-3391, Vol. 2
#' (April 1984), HEDL-12. Earlier implementations used the plate exponent
#' for welds. Weld FF and TTS now use equation (5b).
#'
#' @param product_form Plate ("P", "B" or "F") or weld ("W").
#'   For FF only, omitting this argument retains the historical plate default.
#' @inheritParams Guthrie_1984
#' @return A numeric vector. TTS, CF and SD default to degrees Celsius.
#'   FF is dimensionless.
#' @examples
#' CR3391("B", 0.1, 0.6, 1e19)
#' CR3391(c("P", "W"), fluence = 1e18, output = "FF")
#' CR3391(fluence = 1e18, output = "FF")
#' @seealso [Guthrie_1984()], [Odette_1984()], [RG199R2_TTS()]
#' @export
CR3391 <- function(product_form = NULL,
                   Cu = NULL,
                   Ni = NULL,
                   fluence = NULL,
                   output = c("TTS", "CF", "FF", "SD"),
                   output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  if (is.null(product_form)) {
    if (output != "FF") stop("'product_form' is required for CF, TTS and SD.")
    product_form <- "B"
  }
  Guthrie_1984(product_form, Cu, Ni, fluence, output, output_unit)
}
