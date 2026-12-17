#' MRP-462 (2021) E900-Flux transition temperature shift and standard deviation
#'
#' Implements Appendix B, Eqs. B-5a and B-5b, with the report's term numbering.
#' @param product_form Forging ("F"), plate ("P"), or weld ("W").
#' @param Cu,Ni,Mn,P Element contents in weight percent.
#' @param temperature Irradiation temperature in `temperature_unit`.
#' @param fluence Neutron fluence in n/cm^2.
#' @param flux Neutron flux in n/cm^2/s. Must exceed 1 for TTS, TTS1 and SD.
#'   TTS2 also permits 1.
#' @param output Total shift ("TTS"), copper term before multiplication by
#'   effective Cu ("TTS1"), matrix damage term ("TTS2") or standard
#'   deviation of the total shift ("SD").
#' @param output_unit Temperature difference scale for all outputs.
#'   Select "Fahrenheit" for the terms before the printed 5/9 conversion.
#' @param temperature_unit Input temperature scale, independent of output.
#' @return A numeric vector. With a common output unit, the total is
#'   `pmax(pmin(Cu, 0.30) - 0.046, 0) * TTS1 + TTS2`.
#' @details Eq. B-5b uses `SD = C * TTS^D` with total TTS in Celsius.
#'   Both coefficients depend on product form. Only the resulting SD
#'   is converted to Fahrenheit when requested.
#'
#'   [E900_15_flux()] labels matrix damage TTS1 and includes the copper
#'   multiplier in its TTS2. Both functions give the same total shift and SD.
#' @references EPRI MRP-462 (2021), Appendix B, p. B-17, Eqs. B-5a and B-5b.
#' @examples
#' MRP462_2021("P", 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13)
#' MRP462_2021(
#'   c("F", "P", "W"), 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13,
#'   output = "SD"
#' )
#' MRP462_2021("W", 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13,
#'   output = "TTS1", output_unit = "Fahrenheit"
#' )
#' @export
MRP462_2021 <- function(product_form, Cu, Ni, Mn, P, temperature, fluence, flux,
                        output = c("TTS", "TTS1", "TTS2", "SD"),
                        output_unit = c("Celsius", "Fahrenheit"),
                        temperature_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  temperature_unit <- match.arg(temperature_unit)

  form <- as.character(product_form)
  if (!length(form) || any(!form %in% c("F", "P", "W"))) {
    stop("Invalid 'product_form'. Use 'F', 'P' or 'W'.", call. = FALSE)
  }
  for (x in list(Cu, Ni, Mn, P)) {
    stopifnot(is.numeric(x), length(x) > 0, all(x >= 0 & x <= 100))
  }
  stopifnot(is.numeric(temperature), length(temperature) > 0)
  check_fluence(fluence)
  if (!is.numeric(flux) || !length(flux) || any(!is.finite(flux)) ||
    any(flux < 1) || (output != "TTS2" && any(flux == 1))) {
    stop("Use finite flux > 1 n/cm^2/s (>= 1 for TTS2).", call. = FALSE)
  }

  if (temperature_unit == "Celsius") temperature <- unitconv$C_to_F(temperature)
  tr <- temperature / 550
  if (any(!is.finite(tr)) || any(tr <= 0)) {
    stop("The temperature ratio in Eq. B-5a must be positive.", call. = FALSE)
  }

  x <- expand_vectors(
    form = form, Cu = Cu, Ni = Ni, Mn = Mn, P = P, tr = tr,
    fluence = fluence, log_flux = log10(flux)
  )

  result <- switch(output,
    SD = ,
    TTS = mrp462_effective_cu(x$Cu) * mrp462_copper(x) + mrp462_matrix(x),
    TTS1 = mrp462_copper(x),
    TTS2 = mrp462_matrix(x)
  )

  if (output == "SD") {
    result <- mrp462_sd(x$form, unitconv$dF_to_dC(result))
    if (output_unit == "Fahrenheit") result <- unitconv$dC_to_dF(result)
  } else if (output_unit == "Celsius") {
    result <- unitconv$dF_to_dC(result)
  }
  unname(result)
}

# Eq. B-5a gives both terms in Fahrenheit. Only the sum uses effective Cu.
mrp462_effective_cu <- function(Cu) {
  pmax(pmin(Cu, 0.30) - 0.046, 0)
}

mrp462_copper <- function(x) {
  a <- c(W = 0.595, P = 0.592, F = 0.519)[x$form]
  dose <- 73.67 * (log(x$fluence) - log(3.6e16))
  a * pmax(pmin(dose, 604), 0) * x$tr^(-3.27) *
    (0.01 + x$P / 0.012)^(-0.026) * (0.705 + x$Ni^0.64 / 0.63)^1.24 *
    (x$log_flux / 15.9)^(-0.52)
}

mrp462_matrix <- function(x) {
  b <- c(W = 0.798, P = 0.774, F = 0.785)[x$form]
  b * 4.074e-10 * x$fluence^0.5724 * x$tr^(-4.10) *
    (1.62 + x$P / 0.012)^0.461 * (0.29 + x$Ni^17.63 / 0.63)^0.107 *
    (x$Mn / 1.36)^0.44 * (x$log_flux / 11.8)^1.64
}

# Eq. B-5b uses the total shift from Eq. B-5a in degrees Celsius.
mrp462_sd <- function(form, tts_C) {
  C <- c(F = 6.818, P = 6.293, W = 6.862)[form]
  D <- c(F = 0.238, P = 0.202, W = 0.237)[form]
  C * tts_C^D
}
