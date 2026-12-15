#' Guthrie and Odette correlations as printed in Randall (1986)
#'
#' Reproduces the equations on p. 153, including Guthrie's weld coefficient
#' of -331 and Odette's base metal coefficient of 389. These are the cited
#' correlations, before the adjustments used to construct the RG 1.99 tables.
#'
#' @param product_form Base metal ("B", "P", "F") or weld metal ("W").
#' @param Cu,Ni Copper and nickel in weight percent, required for CF and TTS.
#' @param fluence Neutron fluence above 1 MeV in n/cm^2, required for FF and TTS.
#' @param output Temperature shift ("TTS", the product of CF and FF), chemistry
#'   factor ("CF"), fluence factor ("FF"), or standard deviation ("SD").
#' @param output_unit Temperature difference unit. SD uses the printed Fahrenheit
#'   values converted without rounding. FF is dimensionless.
#' @details Scalar inputs are expanded to the length of vector inputs.
#'   At zero copper or fluence the limiting values of the equations are used.
#'   No lower bound is applied to Guthrie's base metal CF.
#' @return A numeric vector.
#' @references Randall, P. N. (1986). Basis for Revision 2 of the U.S. Nuclear
#'   Regulatory Commission's Regulatory Guide 1.99, p. 153.
#' @examples
#' Randall_1986_Guthrie(c("P", "W"), 0.2, 0.5, 1e18)
#' Randall_1986_Odette("W", fluence = c(1e18, 1e19), output = "FF")
#' @export
Randall_1986_Guthrie <- function(product_form, Cu = NULL, Ni = NULL,
                                 fluence = NULL,
                                 output = c("TTS", "CF", "FF", "SD"),
                                 output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  inputs <- randall_inputs(product_form, Cu, Ni, fluence, output)
  weld <- inputs$weld

  if (output %in% c("CF", "TTS")) {
    Cu <- inputs$Cu
    Ni <- inputs$Ni
    base <- -38 + 556 * Cu + 480 * Cu * tanh(0.353 * Ni / Cu)
    cf <- ifelse(weld, 624 * Cu - 331 * sqrt(Cu * Ni) + 251 * Ni,
                 ifelse(Cu == 0, -38, base))
  }
  if (output %in% c("FF", "TTS")) {
    f <- inputs$f
    ff <- ifelse(weld, f^(0.282 - 0.0409 * log(f)),
                 f^(0.266 - 0.0449 * log(f)))
    if (output == "FF") return(unname(ff))
  }
  value <- switch(output, TTS = cf * ff, CF = cf, SD = ifelse(weld, 28, 17))
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}

#' @rdname Randall_1986_Guthrie
#' @export
Randall_1986_Odette <- function(product_form, Cu = NULL, Ni = NULL,
                                fluence = NULL,
                                output = c("TTS", "CF", "FF", "SD"),
                                output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  inputs <- randall_inputs(product_form, Cu, Ni, fluence, output)
  weld <- inputs$weld

  if (output %in% c("CF", "TTS")) {
    Cu <- inputs$Cu
    Ni <- inputs$Ni
    erf <- function(x) 2 * stats::pnorm(x * sqrt(2)) - 1
    base <- 389 * Cu * (1 + 0.33 * (erf(0.77 * Ni / Cu - 1) + 1))
    weld_cf <- 360 * Cu * (1 + 1.38 * (erf(0.30 * Ni / Cu - 1) + 1))
    cf <- ifelse(Cu == 0, 0, ifelse(weld, weld_cf, base))
  }
  if (output %in% c("FF", "TTS")) {
    f <- inputs$f
    ff <- ifelse(weld, (-expm1(-f / 0.11))^1.36 * f^0.18, f^0.28)
    if (output == "FF") return(unname(ff))
  }
  value <- switch(output, TTS = cf * ff, CF = cf, SD = ifelse(weld, 27, 23))
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}

randall_inputs <- function(product_form, Cu, Ni, fluence, output) {
  stopifnot(length(product_form) > 0)
  if (output %in% c("CF", "TTS")) {
    stopifnot(is.numeric(Cu), length(Cu) > 0, all(Cu >= 0 & Cu <= 100))
    stopifnot(is.numeric(Ni), length(Ni) > 0, all(Ni >= 0 & Ni <= 100))
  }
  if (output %in% c("FF", "TTS")) {
    stopifnot(is.numeric(fluence), length(fluence) > 0,
              all(is.finite(fluence) & fluence >= 0))
  }
  expand_vectors(weld = to_baseweld(product_form) == "W", Cu = Cu, Ni = Ni,
                 f = fluence / 1e19)
}
