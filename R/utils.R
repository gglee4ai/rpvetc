common_length <- function(sizes) {
  n <- max(0L, sizes)
  if (any(sizes > 1L & sizes != n)) {
    stop("Nonempty inputs must have length one or the same length.")
  }
  n
}

# Only scalars are repeated. Keep omitted arguments (NULL) in place.
expand_vectors <- function(...) {
  args <- list(...)
  sizes <- lengths(args)
  n <- common_length(sizes)
  if (n > 1L) {
    for (i in which(sizes == 1L)) args[[i]] <- rep(args[[i]], n)
  }
  args
}

to_baseweld <- function(product_form) {
  form <- as.character(product_form)
  if (any(!form %in% c("B", "F", "P", "W"))) {
    stop("Invalid 'product_form'. Must be one of: 'B', 'F', 'P', or 'W'.")
  }
  form[form != "W"] <- "B"
  form
}

check_cu_ni <- function(Cu, Ni) {
  stopifnot(is.numeric(Cu), length(Cu) > 0, all(Cu >= 0 & Cu <= 100))
  stopifnot(is.numeric(Ni), length(Ni) > 0, all(Ni >= 0 & Ni <= 100))
}

check_fluence <- function(fluence) {
  if (!is.numeric(fluence) || !length(fluence) ||
    any(!is.finite(fluence) | fluence < 0)) {
    stop("Use finite, non-negative fluence values in n/cm^2.", call. = FALSE)
  }
}

# The Guthrie, Odette and Randall equations use f in 10^19 n/cm^2.
trend_inputs <- function(product_form, Cu, Ni, fluence, output) {
  stopifnot(length(product_form) > 0)
  if (output %in% c("CF", "TTS")) check_cu_ni(Cu, Ni)
  if (output %in% c("FF", "TTS")) {
    check_fluence(fluence)
    fluence <- fluence / 1e19
  }
  expand_vectors(
    weld = to_baseweld(product_form) == "W",
    Cu = Cu, Ni = Ni, f = fluence
  )
}

#' Temperature, stress and energy conversions
#'
#' Use `F_to_C` and `C_to_F` for temperatures. Use `dF_to_dC` and
#' `dC_to_dF` for shifts, chemistry factors and standard deviations.
#' @return A named list of vectorized conversion functions.
#' @references NIST Guide to the SI, Appendix B.9.
#' @examples
#' unitconv$F_to_C(212)
#' unitconv$dF_to_dC(18)
#' unitconv$ksi_to_MPa(10)
#' unitconv$ftlb_to_J(20)
#' @export
unitconv <- list(
  F_to_C = function(x) (5 / 9) * (x - 32),
  C_to_F = function(x) (9 / 5) * x + 32,
  dF_to_dC = function(x) x * 5 / 9,
  dC_to_dF = function(x) x * 9 / 5,
  ksi_to_MPa = function(x) x * 6.894757,
  MPa_to_ksi = function(x) x / 6.894757,
  ftlb_to_J = function(x) x * 1.355818,
  J_to_ftlb = function(x) x / 1.355818
)
