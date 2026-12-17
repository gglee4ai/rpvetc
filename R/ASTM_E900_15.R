#' ASTM E900-15e2 transition temperature shift
#'
#' Uses the printed coefficients and converts fluence to n/m^2 before
#' evaluating the two terms. See [E900_15_plotter()] for the VBA version.
#'
#' @param product_form Forging ("F"), plate ("P") or weld ("W").
#'   Character vectors and factors are matched by product code.
#' @param Cu,Ni,Mn,P Element contents in wt%.
#' @param temperature Finite irradiation temperature in `temperature_unit`.
#'   The model raises the Fahrenheit temperature ratio to fractional
#'   powers and requires a temperature above 0 degrees Fahrenheit.
#' @param fluence Finite, non-negative neutron fluence above 1 MeV in n/cm^2.
#' @param output Total shift ("TTS"), matrix damage ("TTS1"), copper
#'   contribution ("TTS2") or standard deviation of the shift ("SD").
#' @param output_unit Unit for the returned temperature difference.
#' @param temperature_unit Input temperature unit, independent of output.
#' @param use_names Keep names on the result when available.
#' @return A numeric vector. Scalars expand to the common input length.
#' @details TTS is the sum of TTS1 and TTS2. The effective copper content
#'   is `pmax(pmin(Cu, 0.28) - 0.053, 0)`. SD uses total TTS in Celsius
#'   before the requested output conversion.
#' @references ASTM E900-15e2 (2020), transition temperature shift
#'   and standard deviation equations.
#' @seealso [E900_15_plotter()], [E900_15_flux()]
#' @examples
#' ASTM_E900_15(c("F", "P", "W"), 0.2, 0.18, 1.36, 0.012, 290, 2.5e18)
#' ASTM_E900_15(
#'   "F", 0.15, 0.2, 1.4, 0.01, 570, 1e19,
#'   output = "SD", temperature_unit = "F"
#' )
#' @export
ASTM_E900_15 <- function(product_form, Cu, Ni, Mn, P, temperature, fluence,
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

  x$fluence <- x$fluence * 1e4 # n/cm^2 to n/m^2
  result <- e900_15_shift(x, output, coefficient = 1.8943e-12, onset = 4.5e20)
  if (output_unit == "Fahrenheit") result <- unitconv$dC_to_dF(result)
  if (use_names) result else unname(result)
}

# Use product codes for the coefficient lookup, including factor inputs.
e900_inputs <- function(product_form, Cu, Ni, Mn, P, temperature, fluence,
                        temperature_unit, flux = NULL) {
  form <- as.character(product_form)
  if (!length(form) || any(!form %in% c("F", "P", "W"))) {
    stop("Invalid 'product_form'. Use 'F', 'P' or 'W'.", call. = FALSE)
  }
  elements <- list(Cu = Cu, Ni = Ni, Mn = Mn, P = P)
  for (name in names(elements)) {
    value <- elements[[name]]
    if (!is.numeric(value) || !length(value) || anyNA(value) ||
      min(value) < 0 || max(value) > 100) {
      stop(name, " must be between 0 and 100 wt%.", call. = FALSE)
    }
  }
  check_fluence(fluence)
  if (!is.numeric(temperature) || !length(temperature)) {
    stop("Provide a numeric irradiation temperature.", call. = FALSE)
  }

  # Preserve the Celsius input of the original E900 implementations.
  if (temperature_unit == "Fahrenheit") {
    temperature <- unitconv$F_to_C(temperature)
  }
  tr <- unitconv$C_to_F(temperature) / 550
  if (any(!is.finite(tr) | tr <= 0)) {
    stop("The temperature ratio must be finite and positive.", call. = FALSE)
  }
  x <- list(
    form = form, Cu = Cu, Ni = Ni, Mn = Mn, P = P, tr = tr, fluence = fluence,
    log_flux = if (!is.null(flux)) log10(flux)
  )
  # Product coefficients and effective Cu carry the output names.
  # Keep other scalars short so their powers are evaluated only once.
  n <- common_length(lengths(x))
  if (length(form) < n) x$form <- rep(form, n)
  if (length(Cu) < n) x$Cu <- rep(Cu, n)
  x
}

# ASTM and PLOTTER use different fluence units, coefficients and onsets.
e900_15_shift <- function(x, output, coefficient, onset) {
  if (output != "TTS2") {
    tts1 <- e900_15_matrix(
      x$form, x$Ni, x$Mn, x$P, x$tr, x$fluence, coefficient
    )
    if (output == "TTS1") {
      return(tts1)
    }
  }
  dose <- e900_15_dose(x$fluence, onset)
  tts2 <- e900_15_copper(x$form, x$Cu, x$Ni, x$P, x$tr, dose)
  if (output == "TTS2") {
    return(tts2)
  }

  tts <- tts1 + tts2
  if (output == "SD") astm_e900_15_sd(x$form, tts) else tts
}

e900_15_matrix <- function(form, Ni, Mn, P, tr, fluence, coefficient) {
  a <- c(F = 1.011, P = 1.080, W = 0.919)[form]
  a * coefficient * fluence^0.5695 * tr^(-5.47) *
    (0.09 + P / 0.012)^0.216 * (1.66 + Ni^8.54 / 0.63)^0.39 *
    (Mn / 1.36)^0.3 * (5 / 9)
}

e900_15_dose <- function(fluence, onset) {
  pmax(pmin(113.87 * (log(fluence) - log(onset)), 612.6), 0)
}

e900_15_copper <- function(form, Cu, Ni, P, tr, dose) {
  b <- c(F = 0.738, P = 0.819, W = 0.968)[form]
  m <- b * dose * tr^(-5.45) * (0.1 + P / 0.012)^(-0.098) *
    (0.168 + Ni^0.58 / 0.63)^0.73
  pmax(pmin(Cu, 0.28) - 0.053, 0) * m * (5 / 9)
}

astm_e900_15_sd <- function(product_form, tts) {
  C <- c(F = 6.972, P = 6.593, W = 7.681)[product_form]
  D <- c(F = 0.199, P = 0.163, W = 0.181)[product_form]
  C * tts^D
}
