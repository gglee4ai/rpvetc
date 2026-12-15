#' Guthrie's NUREG/CR-3391 plate and weld correlations
#'
#' Uses [Guthrie_1984()] for the equations in NUREG/CR-3391, Vol. 2
#' (April 1984), HEDL-12. Earlier implementations used the plate exponent
#' for welds. Weld FF and TTS now use equation (5b).
#'
#' @param product_form Plate ("P", "B" or "F") or weld ("W").
#'   For FF only, omitting this argument retains the historical plate default.
#' @inheritParams Guthrie_1984
#' @return A numeric vector. TTS, CF and SD default to degrees Celsius.
#'   FF is dimensionless.
#' @examples
#' CR3391("B", 0.1, 0.6, 1e19)
#' CR3391(c("P", "W"), fluence = 1e18, output = "FF")
#' CR3391(fluence = 1e18, output = "FF")
#' @seealso [Guthrie_1984()], [NP3319()], [RG199R2_TTS()]
#' @export
CR3391 <- function(product_form = NULL,
                   Cu = NULL,
                   Ni = NULL,
                   fluence = NULL,
                   output = c("TTS", "CF", "FF", "SD"),
                   output_unit = c("Celsius", "Fahrenheit")) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  if (is.null(product_form)) {
    if (output != "FF") stop("'product_form' is required for CF, TTS and SD.")
    product_form <- "B"
  }
  Guthrie_1984(product_form, Cu, Ni, fluence, output, output_unit)
}
