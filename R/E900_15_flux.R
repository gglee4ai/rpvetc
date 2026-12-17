#' E900-Flux transition temperature shift with E900-15 term ordering
#'
#' Uses the two terms in MRP-462, Appendix B, Eq. B-5a. Here TTS1 is
#' matrix damage and TTS2 includes the effective copper multiplier.
#' The report uses the reverse numbering. See [MRP462_2021()].
#'
#' @inheritParams ASTM_E900_15
#' @param flux Finite neutron flux in n/cm^2/s. Must exceed 1 for TTS,
#'   TTS2 and SD. TTS1 alone also permits 1.
#' @return A numeric vector in `output_unit`. Scalars expand to the common
#'   input length.
#' @details TTS is the sum of TTS1 and TTS2. Effective copper is
#'   `pmax(pmin(Cu, 0.30) - 0.046, 0)`. SD uses the same Eq. B-5b
#'   calculation as [MRP462_2021()], with total TTS in Celsius.
#'
#'   Earlier versions indexed coefficients by the integer codes of a
#'   factor. If levels differed from F, P, W, a different product's
#'   coefficients could be selected. Product labels now determine the fit.
#' @references EPRI MRP-462 (2021), Appendix B, p. B-17, Eqs. B-5a and B-5b.
#' @seealso [ASTM_E900_15()], [MRP462_2021()]
#' @examples
#' E900_15_flux("P", 0.2, 0.18, 1.36, 0.012, 290, 2.5e18, 1e13)
#' E900_15_flux(
#'   c("F", "P", "W"), 0.2, 0.18, 1.36, 0.012, 554, 1e19, 1e13,
#'   output = "SD", temperature_unit = "F"
#' )
#' @export
E900_15_flux <- function(product_form, Cu, Ni, Mn, P, temperature,
                         fluence, flux,
                         output = c("TTS", "SD", "TTS1", "TTS2"),
                         output_unit = c("Celsius", "Fahrenheit"),
                         temperature_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  temperature_unit <- match.arg(temperature_unit)
  if (!is.numeric(flux) || !length(flux) || any(!is.finite(flux) | flux < 1)) {
    stop("'flux' must be finite and at least 1 n/cm^2/s.", call. = FALSE)
  }
  if (output != "TTS1" && any(flux == 1)) {
    stop("'flux' must exceed 1 n/cm^2/s for TTS2, TTS and SD.", call. = FALSE)
  }
  x <- e900_inputs(
    product_form, Cu, Ni, Mn, P, temperature, fluence, temperature_unit, flux
  )

  # Keep the original term-by-term conversion to Celsius before summing.
  if (output != "TTS2") tts1 <- mrp462_matrix(x) * (5 / 9)
  if (output != "TTS1") {
    tts2 <- mrp462_effective_cu(x$Cu) * mrp462_copper(x) * (5 / 9)
  }
  result <- switch(output,
    TTS = tts1 + tts2,
    TTS1 = tts1,
    TTS2 = tts2,
    SD = mrp462_sd(x$form, tts1 + tts2)
  )
  if (output_unit == "Fahrenheit") result <- unitconv$dC_to_dF(result)
  unname(result)
}
