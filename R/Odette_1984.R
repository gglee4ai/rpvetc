#' Odette (1984) Charpy transition temperature shift
#'
#' Uses the chemistry factors in EPRI NP-3319, Eqs. (5-3) and (5-5),
#' and the recommended fluence factors on p. S-1. The weld fluence
#' factor also appears in [Randall_1986_Odette()].
#'
#' @param product_form Base metal ("B", "P", "F") or weld ("W").
#' @param Cu,Ni Copper and nickel in wt%, required for CF and TTS.
#' @param fluence Finite, non-negative fluence in n/cm^2 for FF and TTS.
#' @param output Temperature shift ("TTS"), chemistry factor ("CF") or
#'   dimensionless fluence factor ("FF").
#' @param output_unit Unit for CF and TTS. The original equations use Celsius.
#' @return A numeric vector. At zero copper, both CF and TTS are zero.
#' @references Odette et al. (1984), EPRI NP-3319, p. S-1 and Section 5.
#' @examples
#' Odette_1984(c("P", "W"), 0.1, 0.6, 1e18)
#' Odette_1984("W", 0.2, 0.5, output = "CF", output_unit = "Fahrenheit")
#' @seealso [CR3391()], [RG199R2_1988()]
#' @export
Odette_1984 <- function(product_form = NULL, Cu = NULL, Ni = NULL,
                        fluence = NULL, output = c("TTS", "CF", "FF"),
                        output_unit = c("Celsius", "Fahrenheit")) {
  if (identical(output, "SD")) {
    stop("Odette_1984 does not support 'SD'. No verified SD is available.",
      call. = FALSE
    )
  }
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  x <- trend_inputs(product_form, Cu, Ni, fluence, output)

  if (output == "FF") {
    return(unname(odette_ff(x)))
  }
  cf <- odette_cf(x, base_coef = 216, weld_coef = 200)
  value <- if (output == "TTS") cf * odette_ff(x) else cf
  if (output_unit == "Fahrenheit") value <- unitconv$dC_to_dF(value)
  unname(value)
}

#' @rdname Odette_1984
#' @export
NP3319_1984 <- Odette_1984

#' @rdname Odette_1984
#' @export
NP3319 <- Odette_1984

# NP-3319 and Randall use different coefficients for the same functional form.
odette_cf <- function(x, base_coef, weld_coef) {
  erf <- function(z) 2 * stats::pnorm(z * sqrt(2)) - 1
  cf <- numeric(length(x$Cu))
  base <- !x$weld & x$Cu > 0
  weld <- x$weld & x$Cu > 0
  cf[base] <- base_coef * x$Cu[base] *
    (1 + 0.33 * (erf(0.77 * x$Ni[base] / x$Cu[base] - 1) + 1))
  cf[weld] <- weld_coef * x$Cu[weld] *
    (1 + 1.38 * (erf(0.30 * x$Ni[weld] / x$Cu[weld] - 1) + 1))
  cf
}

odette_ff <- function(x) {
  f <- x$f
  # Keep 1 - exp(-f / 0.11) accurate at very low fluence.
  ifelse(x$weld, (-expm1(-f / 0.11))^1.36 * f^0.18, f^0.28)
}
