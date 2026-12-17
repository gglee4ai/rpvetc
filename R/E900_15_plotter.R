#' E900-15 transition temperature shift from the PLOTTER spreadsheet
#'
#' This deprecated function reproduces the legacy VBA calculation.
#' Use [ASTM_E900_15()] for the coefficients printed in the standard.
#'
#' @inheritParams ASTM_E900_15
#' @inherit ASTM_E900_15 return
#' @details PLOTTER uses fluence in n/cm^2 with a TTS1 coefficient of
#'   `3.593e-10`. The rounded coefficient gives slightly different TTS1,
#'   TTS and SD values from [ASTM_E900_15()]. The copper term starts at
#'   `4.5e16` n/cm^2, equivalent to `4.5e20` n/m^2 in the standard.
#' @references Mark Kirk, E900-15 PLOTTER spreadsheet, VBA module.
#' @seealso [ASTM_E900_15()], [E900_15_flux()]
#' @examples
#' E900_15_plotter("P", 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18)
#' E900_15_plotter(
#'   c("F", "P", "W"), 0.2, 0.18, 1.36, 0.012, 290, 1e19,
#'   output = "SD", use_names = TRUE
#' )
#' @export
E900_15_plotter <- function(product_form, Cu, Ni, Mn, P, temperature, fluence,
                            output = c("TTS", "TTS1", "TTS2", "SD"),
                            output_unit = c("Celsius", "Fahrenheit"),
                            temperature_unit = c("Celsius", "Fahrenheit"),
                            use_names = FALSE) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  temperature_unit <- match.arg(temperature_unit)
  x <- e900_inputs(
    product_form, Cu, Ni, Mn, P, temperature, fluence, temperature_unit
  )

  result <- e900_15_shift(x, output, coefficient = 3.593e-10, onset = 4.5e16)
  if (output_unit == "Fahrenheit") result <- unitconv$dC_to_dF(result)
  if (use_names) result else unname(result)
}

# Legacy helpers take Celsius and n/cm^2 and retain product names.
e900_15_plotter_tts1 <- function(product_form, Ni, Mn, P, temperature,
                                 fluence) {
  tr <- unitconv$C_to_F(temperature) / 550
  e900_15_matrix(as.character(product_form), Ni, Mn, P, tr, fluence, 3.593e-10)
}

e900_15_plotter_tts2 <- function(product_form, Cu, Ni, P, temperature,
                                 fluence) {
  tr <- unitconv$C_to_F(temperature) / 550
  dose <- e900_15_dose(fluence, 4.5e16)
  e900_15_copper(as.character(product_form), Cu, Ni, P, tr, dose)
}

e900_15_plotter_tts <- function(product_form, Cu, Ni, Mn, P, temperature,
                                fluence) {
  e900_15_plotter_tts1(product_form, Ni, Mn, P, temperature, fluence) +
    e900_15_plotter_tts2(product_form, Cu, Ni, P, temperature, fluence)
}

e900_15_plotter_sd <- function(product_form, tts) {
  astm_e900_15_sd(as.character(product_form), tts)
}

# Normalize TTS1 at 1e19 n/cm^2 and TTS2 at the dose cap of 612.6.
e900_15_plotter_cf1 <- function(product_form, Ni, Mn, P, temperature) {
  tr <- unitconv$C_to_F(temperature) / 550
  reference <- 3.593e-10 * 1e19^0.5695
  e900_15_matrix(
    as.character(product_form), Ni, Mn, P, tr,
    fluence = 1, coefficient = reference
  )
}

e900_15_plotter_cf2 <- function(product_form, Cu, Ni, P, temperature) {
  tr <- unitconv$C_to_F(temperature) / 550
  e900_15_copper(as.character(product_form), Cu, Ni, P, tr, dose = 612.6)
}

e900_15_plotter_ff1 <- function(fluence) {
  (3.593e-10 * fluence^0.5695) / (3.593e-10 * 1e19^0.5695)
}

e900_15_plotter_ff2 <- function(fluence) {
  e900_15_dose(fluence, 4.5e16) / 612.6
}

e900_15_plotter_tts_by_cf <- function(cf1, cf2, fluence) {
  cf1 * e900_15_plotter_ff1(fluence) + cf2 * e900_15_plotter_ff2(fluence)
}
