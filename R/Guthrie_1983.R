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
#' @details The plate term uses `Cu * tanh(0.30421 * Ni / Cu)` from
#'   Section II, consistent with the reported plate residual SD.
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
      call. = FALSE
    )
    output_unit <- output
    output <- "TTS"
  }
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  x <- trend_inputs(product_form, Cu, Ni, fluence, output)

  if (output %in% c("CF", "TTS")) {
    Cu <- x$Cu
    Ni <- x$Ni
    cf <- ifelse(
      x$weld,
      582 * Cu - 322.3 * sqrt(Cu * Ni) + 261.3 * Ni,
      ifelse(Cu == 0, -37.8,
        -37.8 + 539.8 * Cu + 522.2 * Cu * tanh(0.30421 * Ni / Cu)
      )
    )
  }
  if (output %in% c("FF", "TTS")) {
    log_f <- log(x$f)
    n <- ifelse(x$weld, 0.2868 - 0.0472 * log_f, 0.2718 - 0.0457 * log_f)
    ff <- x$f^n
    if (output == "FF") {
      return(unname(ff))
    }
  }

  value <- switch(output,
    CF = cf,
    TTS = cf * ff,
    SD = ifelse(x$weld, 26.42, 15.56)
  )
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}
