#' Guthrie's 1982 Charpy transition temperature shift correlation
#'
#' Equation (5) uses the same coefficients for base and weld metal.
#' The printed coefficients are used without refitting or a lower bound.
#'
#' @param Cu,Ni Copper and nickel in weight percent, required for CF and TTS.
#' @param fluence Neutron fluence above 1 MeV in n/cm^2, required for FF and TTS.
#' @param output Temperature shift ("TTS"), chemistry factor ("CF"), or
#'   dimensionless fluence factor ("FF").
#' @param output_unit Temperature difference unit for CF and TTS.
#' @details Scalar inputs are expanded to match vector inputs. The limiting
#'   CF at zero copper is -28.5 degrees Fahrenheit. FF is zero at zero fluence
#'   and one at 1e19 n/cm^2.
#' @return A numeric vector.
#' @references Guthrie, G. L. (1982). NUREG/CR-2805, Vol. 2, equation (5),
#'   Table HEDL-2, run 2.
#' @examples
#' Guthrie_1982(0.2, 0.5, c(1e18, 1e19))
#' Guthrie_1982(0.2, 0.5, output = "CF", output_unit = "Fahrenheit")
#' Guthrie_1982(fluence = 1e18, output = "FF")
#' @export
Guthrie_1982 <- function(Cu = NULL, Ni = NULL, fluence = NULL,
                         output = c("TTS", "CF", "FF"),
                         output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)

  if (output != "FF") {
    stopifnot(is.numeric(Cu), length(Cu) > 0, all(Cu >= 0 & Cu <= 100))
    stopifnot(is.numeric(Ni), length(Ni) > 0, all(Ni >= 0 & Ni <= 100))
    x <- expand_vectors(Cu = Cu, Ni = Ni)
    cf <- ifelse(x$Cu == 0, -28.5,
                 -28.5 + 521 * x$Cu + 449 * x$Cu * tanh(0.277 * x$Ni / x$Cu))
    if (output_unit == "Celsius") cf <- unitconv$dF_to_dC(cf)
    if (output == "CF") return(unname(cf))
  }

  stopifnot(is.numeric(fluence), length(fluence) > 0,
            all(is.finite(fluence) & fluence >= 0))
  f <- fluence / 1e19
  ff <- f^(0.262 - 0.030847 * log(f))
  if (output == "FF") return(unname(ff))

  x <- expand_vectors(cf = cf, ff = ff)
  unname(x$cf * x$ff)
}
