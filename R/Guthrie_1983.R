#' Guthrie (1983) plate and weld Charpy trend curves
#'
#' Predicts the 41 J transition temperature shift using the combined
#' chemistry and fluence terms in HEDL-SA-3011, equations (4) and (5).
#'
#' @param product_form Plate ("P") or weld ("W"). As in [Guthrie_1984()],
#'   "B" and "F" select the plate equation.
#' @param Cu,Ni Copper and nickel in weight percent, required for CF and TTS.
#' @param fluence Neutron fluence above 1 MeV in n/cm^2 for FF and TTS.
#' @param output Temperature shift ("TTS", the product of CF and FF),
#'   chemistry factor ("CF"), fluence factor ("FF"), or published residual
#'   standard deviation ("SD").
#' @param output_unit Unit for TTS, CF and SD, defaulting to Celsius.
#'   FF is dimensionless. Specify this argument by name when selecting a unit.
#' @details The plate equation uses Cu * tanh(0.30421 * Ni / Cu) from
#'   the seventh candidate term in Section II. Equation (5a) as printed
#'   omits the Cu multiplier. Including it reproduces the reported plate
#'   residual standard deviation of 15.56 degrees Fahrenheit.
#'
#'   Scalar inputs are expanded to the common vector length. The limiting
#'   values are used at zero copper and zero fluence.
#'   SD uses the published fit values of 15.56 degrees Fahrenheit for plate
#'   and 26.42 for weld. Individual prediction uncertainties are separate.
#'
#'   Passing a unit as the fifth positional argument still returns TTS
#'   with a warning. Use `output_unit = "F"` for a Fahrenheit result.
#' @return A numeric vector.
#' @references Guthrie, G. L. (1983). Charpy Trend-Curve Development Based
#'   on PWR Surveillance Data. HEDL-SA-3011, Sections II and III.
#' @examples
#' Guthrie_1983(c("P", "W"), Cu = 0.2, Ni = 0.5, fluence = 1e18)
#' Guthrie_1983("W", 0.35, 0.60, 6.22e18, output_unit = "Fahrenheit")
#' Guthrie_1983("P", Cu = 0.2, Ni = 0.5, output = "CF")
#' Guthrie_1983("W", fluence = 1e18, output = "FF")
#' Guthrie_1983(c("P", "W"), output = "SD", output_unit = "Fahrenheit")
#' @export
Guthrie_1983 <- function(product_form, Cu = NULL, Ni = NULL, fluence = NULL,
                         output = c("TTS", "CF", "FF", "SD"),
                         output_unit = c("Celsius", "Fahrenheit")) {
  # The original fifth argument was a unit. Avoid matching "F" to "FF".
  if (missing(output_unit) && length(output) == 1L &&
      output %in% c("C", "F", "Celsius", "Fahrenheit") &&
      !"output" %in% names(sys.call())) {
    warning("The fifth argument is now 'output'. Use 'output_unit' by name.",
            call. = FALSE)
    output_unit <- output
    output <- "TTS"
  }
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  stopifnot(length(product_form) > 0)
  x <- expand_vectors(weld = to_baseweld(product_form) == "W",
                      Cu = Cu, Ni = Ni, fluence = fluence)

  if (output %in% c("TTS", "CF")) {
    Cu <- x$Cu
    Ni <- x$Ni
    stopifnot(is.numeric(Cu), length(Cu) > 0, all(Cu >= 0 & Cu <= 100))
    stopifnot(is.numeric(Ni), length(Ni) > 0, all(Ni >= 0 & Ni <= 100))
    plate <- ifelse(Cu == 0, -37.8,
                    -37.8 + 539.8 * Cu + 522.2 * Cu * tanh(0.30421 * Ni / Cu))
    weld <- 582 * Cu - 322.3 * sqrt(Cu * Ni) + 261.3 * Ni
    cf <- ifelse(x$weld, weld, plate)
  }
  if (output %in% c("TTS", "FF")) {
    stopifnot(is.numeric(fluence), length(fluence) > 0,
              all(is.finite(fluence) & fluence >= 0))
    f <- x$fluence / 1e19
    n <- ifelse(x$weld, 0.2868 - 0.0472 * log(f), 0.2718 - 0.0457 * log(f))
    ff <- f^n
    if (output == "FF") return(unname(ff))
  }
  value <- switch(
    output, TTS = cf * ff, CF = cf, SD = ifelse(x$weld, 26.42, 15.56)
  )
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}
