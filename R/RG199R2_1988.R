#' RG 1.99 Rev. 2 (1988) Position 1.1
#'
#' Combines the chemistry factors in Tables 1 and 2 with the fluence
#' factor in Eq. (2). For surveillance data, see [RG199R2_P21()].
#'
#' @param product_form Base metal ("B", "P", "F") or weld ("W").
#'   May be omitted for FF.
#' @param Cu,Ni Copper and nickel in wt%, required for CF and TTS.
#' @param fluence Fluence at the evaluation depth in n/cm^2 (E > 1 MeV),
#'   required for FF and TTS. See [RG199R2_fluence()].
#' @param output Shift ("TTS"), chemistry factor ("CF"), dimensionless
#'   fluence factor ("FF") or nominal shift standard deviation ("SD").
#' @param output_unit Unit for TTS, CF and SD. Nominal SD is 17 degrees
#'   Fahrenheit for base metal and 28 for welds, before the margin cap.
#' @return A numeric vector. Scalar inputs expand to the common length.
#' @references U.S. NRC, Radiation Embrittlement of Reactor Vessel Materials,
#'   Regulatory Guide 1.99, Revision 2, May 1988, pp. 1.99-3 to 1.99-5.
#' @seealso [RG199R2_P11()], [RG199R2_TTS()]
#' @examples
#' RG199R2_1988(c("P", "W"), 0.20, 0.60, 1e19)
#' RG199R2_1988(fluence = c(1e18, 1e19), output = "FF")
#' @export
RG199R2_1988 <- function(product_form, Cu = NULL, Ni = NULL, fluence = NULL,
                         output = c("TTS", "CF", "FF", "SD"),
                         output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  if (output == "FF" && missing(product_form)) product_form <- NULL
  if (output != "FF") stopifnot(length(product_form) > 0)
  if (output %in% c("TTS", "CF")) {
    stopifnot(length(Cu) > 0, length(Ni) > 0)
  }
  if (output %in% c("TTS", "FF")) {
    stopifnot(is.numeric(fluence), length(fluence) > 0,
              all(is.finite(fluence) & fluence >= 0))
  }

  if (output == "TTS") {
    cf <- RG199R2_P11(product_form, Cu, Ni, output_unit = "Fahrenheit")
    return(RG199R2_TTS(cf, fluence, input_unit = "Fahrenheit",
                       output_unit = output_unit))
  }

  x <- expand_vectors(form = product_form, Cu = Cu, Ni = Ni, fluence = fluence)
  if (output == "FF") return(RG199R2_TTS(fluence = x$fluence, output = "FF"))
  RG199R2_P11(x$form, x$Cu, x$Ni, output = output, output_unit = output_unit)
}

#' Neutron fluence at depth in the vessel wall
#'
#' Applies the exponential attenuation in RG 1.99 Rev. 2 (1988),
#' Position 1.1, Eq. (3).
#'
#' @param fluence Inner wetted surface fluence in n/cm^2 (E > 1 MeV).
#' @param depth_in Depth from the inner wetted surface in inches.
#' @return A numeric vector of fluences in n/cm^2 at the specified depths.
#' @examples
#' RG199R2_fluence(1e19, depth_in = c(0, 1, 2))
#' @export
RG199R2_fluence <- function(fluence, depth_in) {
  stopifnot(is.numeric(fluence), length(fluence) > 0,
            all(is.finite(fluence) & fluence >= 0))
  stopifnot(is.numeric(depth_in), length(depth_in) > 0,
            all(is.finite(depth_in) & depth_in >= 0))
  x <- expand_vectors(fluence = fluence, depth_in = depth_in)
  unname(x$fluence * exp(-0.24 * x$depth_in))
}
