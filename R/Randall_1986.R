#' Guthrie and Odette correlations as printed in Randall (1986)
#'
#' Reproduces the equations on p. 153, including Guthrie's weld coefficient
#' of -331 and Odette's base metal coefficient of 389. These are the cited
#' correlations, before the adjustments used to construct the RG 1.99 tables.
#'
#' @param product_form Base metal ("B", "P", "F") or weld metal ("W").
#' @param Cu,Ni Copper and nickel in weight percent, required for CF and TTS.
#' @param fluence Neutron fluence above 1 MeV in n/cm^2 for FF and TTS.
#' @param output Temperature shift ("TTS", the product of CF and FF), chemistry
#'   factor ("CF"), fluence factor ("FF"), or standard deviation ("SD").
#' @param output_unit Unit for TTS, CF and SD. SD uses the printed
#'   Fahrenheit values without rounding. FF is dimensionless.
#' @details Scalar inputs are expanded to the length of vector inputs.
#'   At zero copper or fluence the limiting values of the equations are used.
#'   Guthrie uses SDs of 17 and 28 degrees Fahrenheit for base and weld
#'   metal. Odette uses 23 and 27. The cited Odette equation shares its
#'   fluence factor with [Odette_1984()] but uses rounded coefficients in
#'   degrees Fahrenheit. Guthrie's base metal CF has no lower bound.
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
  x <- trend_inputs(product_form, Cu, Ni, fluence, output)

  if (output %in% c("CF", "TTS")) {
    Cu <- x$Cu
    Ni <- x$Ni
    cf <- ifelse(
      x$weld,
      624 * Cu - 331 * sqrt(Cu * Ni) + 251 * Ni,
      ifelse(Cu == 0, -38, -38 + 556 * Cu + 480 * Cu * tanh(0.353 * Ni / Cu))
    )
  }
  if (output %in% c("FF", "TTS")) {
    log_f <- log(x$f)
    n <- ifelse(x$weld, 0.282 - 0.0409 * log_f, 0.266 - 0.0449 * log_f)
    ff <- x$f^n
    if (output == "FF") {
      return(unname(ff))
    }
  }

  value <- switch(output,
    CF = cf,
    TTS = cf * ff,
    SD = ifelse(x$weld, 28, 17)
  )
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
  x <- trend_inputs(product_form, Cu, Ni, fluence, output)

  if (output %in% c("CF", "TTS")) {
    cf <- odette_cf(x, base_coef = 389, weld_coef = 360)
  }
  if (output %in% c("FF", "TTS")) {
    ff <- odette_ff(x)
    if (output == "FF") {
      return(unname(ff))
    }
  }

  value <- switch(output,
    CF = cf,
    TTS = cf * ff,
    SD = ifelse(x$weld, 27, 23)
  )
  if (output_unit == "Celsius") value <- unitconv$dF_to_dC(value)
  unname(value)
}
