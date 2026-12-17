#' RG 1.99 Rev. 2 (1988) shift, fluence factor and margin
#'
#' Calculates TTS from a chemistry factor and fluence using Eq. (2).
#' The margin in Eq. (4) combines the initial reference temperature SD
#' and the shift SD in quadrature, then multiplies the result by two.
#'
#' @param cf Chemistry factor for TTS or margin, in `input_unit`.
#' @param fluence Finite, non-negative neutron fluence above 1 MeV in n/cm^2.
#' @param sd Shift standard deviation for the margin, in `input_unit`.
#'   Only this SD is capped at half the predicted TTS.
#' @param output Temperature shift ("TTS"), fluence factor ("FF") or "Margin".
#' @param output_unit Unit for the shift and margin.
#' @param input_unit Unit for `cf`, `sd` and `sd_initial`.
#' @param use_names Keep names on the result when available.
#' @param sd_initial Standard deviation of the initial reference temperature.
#'   Zero gives the shift-only margin. Ignored for TTS and FF.
#' @return A numeric vector. FF is dimensionless.
#' @inherit RG199R2_1988 references
#' @seealso [RG199R2_1988()], [RG199R2_P11()], [RG199R2_P21()]
#' @examples
#' RG199R2_TTS(cf = 100, fluence = c(1e18, 1e19))
#' RG199R2_TTS(80, 2e19, 17, "Margin", input_unit = "F", sd_initial = 10)
#' @export
RG199R2_TTS <- function(cf = NULL, fluence = NULL, sd = NULL,
                        output = c("TTS", "FF", "Margin"),
                        output_unit = c("Celsius", "Fahrenheit"),
                        input_unit = c("Celsius", "Fahrenheit"),
                        use_names = FALSE, sd_initial = 0) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  input_unit <- match.arg(input_unit)
  check_fluence(fluence)
  if (output != "FF" && is.null(cf)) stop("Provide 'cf' for TTS or Margin.")
  if (!is.null(cf)) {
    stopifnot(is.numeric(cf))
    if (any(cf < 0, na.rm = TRUE)) stop("CF values must be non-negative.")
  }
  if (output == "Margin") {
    if (is.null(sd)) stop("Provide 'sd' for Margin.")
    stopifnot(
      is.numeric(sd_initial), length(sd_initial) > 0,
      all(is.finite(sd_initial) & sd_initial >= 0)
    )
  } else {
    sd_initial <- NULL
  }
  if (!is.null(sd)) stopifnot(is.numeric(sd), all(sd >= 0))

  x <- expand_vectors(cf = cf, fluence = fluence, sd = sd, initial = sd_initial)
  ff <- rg199r2_ff(x$fluence)
  if (output == "FF") {
    return(if (use_names) ff else unname(ff))
  }

  result <- x$cf * ff
  if (output == "Margin") {
    sd_delta <- ifelse(x$sd > result / 2, result / 2, x$sd)
    result <- 2 * sqrt(x$initial^2 + sd_delta^2)
  }
  if (input_unit != output_unit) {
    result <- if (output_unit == "Celsius") {
      unitconv$dF_to_dC(result)
    } else {
      unitconv$dC_to_dF(result)
    }
  }
  if (use_names) result else unname(result)
}

rg199r2_ff <- function(fluence) {
  f <- fluence / 1e19
  f^(0.28 - 0.10 * log10(f))
}

#' RG 1.99 Rev. 2 (1988) Position 1.1 chemistry factor and shift SD
#'
#' The package interpolates Tables 1 and 2 first in Cu and then in Ni.
#' Above the grid it uses the nearest edge and reports the number of
#' affected values for each element. See Position 1.3 for limitations.
#'
#' @param product_form Base metal ("B", "P", "F") or weld ("W").
#' @param Cu,Ni Copper and nickel in wt%, required for CF. The table limits
#'   are 0.40 wt% Cu and 1.20 wt% Ni.
#' @param output Chemistry factor ("CF") or nominal standard deviation ("SD").
#' @param output_unit Unit for the returned temperature difference.
#' @param use_names Keep names on the result when available.
#' @return A numeric vector. SD is 17 degrees Fahrenheit for base metal
#'   and 28 for welds, before the cap in [RG199R2_TTS()].
#' @inherit RG199R2_1988 references
#' @seealso [RG199R2_1988()], [RG199R2_P21()]
#' @examples
#' RG199R2_P11(c("P", "W"), 0.2, 0.6, output_unit = "F")
#' RG199R2_P11("W", output = "SD")
#' @export
RG199R2_P11 <- function(product_form, Cu = NULL, Ni = NULL,
                        output = c("CF", "SD"),
                        output_unit = c("Celsius", "Fahrenheit"),
                        use_names = FALSE) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  stopifnot(length(product_form) > 0)
  form <- to_baseweld(product_form)
  if (output == "CF") {
    check_cu_ni(Cu, Ni)
    x <- expand_vectors(form = form, Cu = Cu, Ni = Ni)
    result <- rg199r2_p11_cf_degF(x$form, x$Cu, x$Ni)
  } else {
    result <- rg199r2_sd[form]
  }

  if (output_unit == "Celsius") result <- unitconv$dF_to_dC(result)
  if (use_names) result else unname(result)
}

rg199r2_sd <- c(B = 17, W = 28)

rg199r2_p11_cf_degF <- function(form, Cu, Ni) {
  n_cu <- sum(Cu > max(rg199r2_cu))
  n_ni <- sum(Ni > max(rg199r2_ni))
  if (n_cu > 0) message("Cu capped at 0.40 wt% for CF (n = ", n_cu, ").")
  if (n_ni > 0) message("Ni capped at 1.20 wt% for CF (n = ", n_ni, ").")

  cf <- numeric(length(form))
  for (type in unique(form)) {
    i <- form == type
    table <- if (type == "W") rg199r2_weld else rg199r2_base
    cf[i] <- rg199r2_interpolate(table, Cu[i], Ni[i])
  }
  cf
}

rg199r2_interpolate <- function(table, Cu, Ni) {
  # Rows sharing Cu also share the same seven CF values along the Ni axis.
  rows <- seq_along(Cu)
  if (anyDuplicated(Cu)) {
    levels_cu <- unique(Cu)
    rows <- split(rows, match(Cu, levels_cu))
    Cu <- levels_cu
  }
  at_cu <- matrix(NA_real_, nrow = length(Cu), ncol = length(rg199r2_ni))
  for (j in seq_along(rg199r2_ni)) {
    at_cu[, j] <- stats::approx(
      rg199r2_cu, table[, j], Cu,
      rule = 2, ties = "ordered"
    )$y
  }

  cf <- numeric(length(Ni))
  for (k in seq_along(Cu)) {
    i <- rows[[k]]
    cf[i] <- stats::approx(
      rg199r2_ni, at_cu[k, ], Ni[i],
      rule = 2, ties = "ordered"
    )$y
  }
  cf
}

#' RG 1.99 Rev. 2 (1988) Position 2.1 surveillance fit
#'
#' Fits one chemistry factor through the origin for a single material.
#' Supply shifts corrected for weld chemistry when required by Position 2.1.
#'
#' @param SV_flu Finite, non-negative fluences in n/cm^2 with at least two
#'   positive values. A zero fluence requires a zero shift.
#' @param SV_tts Finite measured shifts in `SV_tts_unit`, paired with `SV_flu`.
#' @param product_form A single product code ("B", "F", "P" or "W") for SD.
#' @param output Fitted chemistry factor ("CF") or assigned shift SD ("SD").
#' @param output_unit Unit of the returned temperature difference.
#' @param SV_tts_unit Unit of the measured temperature differences.
#' @param use_names Keep names on the result when available.
#' @details For each observation, FF is the fluence factor in Eq. (2).
#'   The fitted CF is `sum(FF * SV_tts) / sum(FF^2)` in the measurement unit.
#'   The package returns half the nominal SD when the largest absolute
#'   residual is at most 17 degrees Fahrenheit for base metal or 28 for welds.
#'   Otherwise it returns the nominal SD. This calculation checks only scatter.
#'   Assess surveillance data credibility separately.
#' @return One numeric value in `output_unit`.
#' @references U.S. NRC, Regulatory Guide 1.99, Revision 2, May 1988,
#'   Position 2.1.
#' @seealso [RG199R2_P11()], [RG199R2_TTS()]
#' @examples
#' RG199R2_P21(c(1e19, 2e19), c(30, 45))
#' RG199R2_P21(c(1e19, 2e19), c(30, 45), "B", output = "SD")
#' @export
RG199R2_P21 <- function(SV_flu, SV_tts, product_form = NULL,
                        output = c("CF", "SD"),
                        output_unit = c("Celsius", "Fahrenheit"),
                        SV_tts_unit = c("Celsius", "Fahrenheit"),
                        use_names = FALSE) {
  output <- match.arg(output)
  output_unit <- match.arg(output_unit)
  SV_tts_unit <- match.arg(SV_tts_unit)
  check_fluence(SV_flu)
  stopifnot(
    is.numeric(SV_tts), length(SV_flu) == length(SV_tts),
    all(is.finite(SV_tts)), all(SV_tts[SV_flu == 0] == 0),
    sum(SV_flu > 0) >= 2
  )
  if (output == "CF" && !is.null(product_form)) {
    warning("'product_form' is ignored when output = 'CF'.")
  }

  if (SV_tts_unit == "Celsius") SV_tts <- unitconv$dC_to_dF(SV_tts)
  ff <- rg199r2_ff(SV_flu)
  cf <- sum(ff * SV_tts) / sum(ff^2)
  if (output == "SD") {
    if (is.null(product_form)) stop("Provide 'product_form' for SD.")
    product_unique <- unique(product_form)
    stopifnot(length(product_unique) == 1L)
    sd <- rg199r2_sd[to_baseweld(product_unique)]
    max_scatter <- max(abs(SV_tts - cf * ff))
    result <- if (max_scatter > sd) sd else sd / 2
  } else {
    result <- cf
  }

  if (output_unit == "Celsius") result <- unitconv$dF_to_dC(result)
  if (use_names) result else unname(result)
}

# RG 1.99 Rev. 2, Tables 1 and 2. CF in degrees Fahrenheit.
rg199r2_cu <- seq(0, 0.40, 0.01)
rg199r2_ni <- seq(0, 1.20, 0.20)

# Keep the Ni columns aligned with the printed tables.
# styler: off
# Table 1. Weld metal
rg199r2_weld <- matrix(
  c(
    # Ni (wt%)                           Cu (wt%)
    # 0  0.2  0.4  0.6  0.8  1.0  1.2
     20,  20,  20,  20,  20,  20,  20, # 0.00
     20,  20,  20,  20,  20,  20,  20, # 0.01
     21,  26,  27,  27,  27,  27,  27, # 0.02
     22,  35,  41,  41,  41,  41,  41, # 0.03
     24,  43,  54,  54,  54,  54,  54, # 0.04
     26,  49,  67,  68,  68,  68,  68, # 0.05
     29,  52,  77,  82,  82,  82,  82, # 0.06
     32,  55,  85,  95,  95,  95,  95, # 0.07
     36,  58,  90, 106, 108, 108, 108, # 0.08
     40,  61,  94, 115, 122, 122, 122, # 0.09
     44,  65,  97, 122, 133, 135, 135, # 0.10
     49,  68, 101, 130, 144, 148, 148, # 0.11
     52,  72, 103, 135, 153, 161, 161, # 0.12
     58,  76, 106, 139, 162, 172, 176, # 0.13
     61,  79, 109, 142, 168, 182, 188, # 0.14
     66,  84, 112, 146, 175, 191, 200, # 0.15
     70,  88, 115, 149, 178, 199, 211, # 0.16
     75,  92, 119, 151, 184, 207, 221, # 0.17
     79,  95, 122, 154, 187, 214, 230, # 0.18
     83, 100, 126, 157, 191, 220, 238, # 0.19
     88, 104, 129, 160, 194, 223, 245, # 0.20
     92, 108, 133, 164, 197, 229, 252, # 0.21
     97, 112, 137, 167, 200, 232, 257, # 0.22
    101, 117, 140, 169, 203, 236, 263, # 0.23
    105, 121, 144, 173, 206, 239, 268, # 0.24
    110, 126, 148, 176, 209, 243, 272, # 0.25
    113, 130, 151, 180, 212, 246, 276, # 0.26
    119, 134, 155, 184, 216, 249, 280, # 0.27
    122, 138, 160, 187, 218, 251, 284, # 0.28
    128, 142, 164, 191, 222, 254, 287, # 0.29
    131, 146, 167, 194, 225, 257, 290, # 0.30
    136, 151, 172, 198, 228, 260, 293, # 0.31
    140, 155, 175, 202, 231, 263, 296, # 0.32
    144, 160, 180, 205, 234, 266, 299, # 0.33
    149, 164, 184, 209, 238, 269, 302, # 0.34
    153, 168, 187, 212, 241, 272, 305, # 0.35
    158, 172, 191, 216, 245, 275, 308, # 0.36
    162, 177, 196, 220, 248, 278, 311, # 0.37
    166, 182, 200, 223, 250, 281, 314, # 0.38
    171, 185, 203, 227, 254, 285, 317, # 0.39
    175, 189, 207, 231, 257, 288, 320  # 0.40
  ),
  ncol = 7, byrow = TRUE
)

# Table 2. Base metal
rg199r2_base <- matrix(
  c(
    # Ni (wt%)                           Cu (wt%)
    # 0  0.2  0.4  0.6  0.8  1.0  1.2
     20,  20,  20,  20,  20,  20,  20, # 0.00
     20,  20,  20,  20,  20,  20,  20, # 0.01
     20,  20,  20,  20,  20,  20,  20, # 0.02
     20,  20,  20,  20,  20,  20,  20, # 0.03
     22,  26,  26,  26,  26,  26,  26, # 0.04
     25,  31,  31,  31,  31,  31,  31, # 0.05
     28,  37,  37,  37,  37,  37,  37, # 0.06
     31,  43,  44,  44,  44,  44,  44, # 0.07
     34,  48,  51,  51,  51,  51,  51, # 0.08
     37,  53,  58,  58,  58,  58,  58, # 0.09
     41,  58,  65,  65,  67,  67,  67, # 0.10
     45,  62,  72,  74,  77,  77,  77, # 0.11
     49,  67,  79,  83,  86,  86,  86, # 0.12
     53,  71,  85,  91,  96,  96,  96, # 0.13
     57,  75,  91, 100, 105, 106, 106, # 0.14
     61,  80,  99, 110, 115, 117, 117, # 0.15
     65,  84, 104, 118, 123, 125, 125, # 0.16
     69,  88, 110, 127, 132, 135, 135, # 0.17
     73,  92, 115, 134, 141, 144, 144, # 0.18
     78,  97, 120, 142, 150, 154, 154, # 0.19
     82, 102, 125, 149, 159, 164, 165, # 0.20
     86, 107, 129, 155, 167, 172, 174, # 0.21
     91, 112, 134, 161, 176, 181, 184, # 0.22
     95, 117, 138, 167, 184, 190, 194, # 0.23
    100, 121, 143, 172, 191, 199, 204, # 0.24
    104, 126, 148, 176, 199, 208, 214, # 0.25
    109, 130, 151, 180, 205, 216, 221, # 0.26
    114, 134, 155, 184, 211, 225, 230, # 0.27
    119, 138, 160, 187, 216, 233, 239, # 0.28
    124, 142, 164, 191, 221, 241, 248, # 0.29
    129, 146, 167, 194, 225, 249, 257, # 0.30
    134, 151, 172, 198, 228, 255, 266, # 0.31
    139, 155, 175, 202, 231, 260, 274, # 0.32
    144, 160, 180, 205, 234, 264, 282, # 0.33
    149, 164, 184, 209, 238, 268, 290, # 0.34
    153, 168, 187, 212, 241, 272, 298, # 0.35
    158, 173, 191, 216, 245, 275, 303, # 0.36
    162, 177, 196, 220, 248, 278, 308, # 0.37
    166, 182, 200, 223, 250, 281, 313, # 0.38
    171, 185, 203, 227, 254, 285, 317, # 0.39
    175, 189, 207, 231, 257, 288, 320  # 0.40
  ),
  ncol = 7, byrow = TRUE
)
# styler: on
