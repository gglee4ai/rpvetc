test_that("Factor levels cannot change the E900-Flux product coefficients", {
  # With levels P, W, F the old integer lookup returned forging TTS
  # (29.17939 C) for plate. Reference values use character codes in 7dd61f5.
  form <- c("P", "W", "F")
  expected <- list(
    TTS = c(31.8107891792299, 32.2155473540093, 29.1793886189595),
    TTS1 = c(9.38909484058285, 9.68022956432186, 9.52253158896323),
    TTS2 = c(22.421694338647, 22.5353177896875, 19.6568570299963),
    SD = c(12.6583695195348, 15.6265188681808, 15.2175637453941)
  )
  predict_flux <- function(product, output) {
    E900_15_flux(product, 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13, output)
  }
  for (out in names(expected)) {
    expect_equal(predict_flux(form, out), expected[[out]])
    expect_equal(predict_flux(factor(form), out), expected[[out]])
    expect_equal(
      predict_flux(factor(form, levels = form), out), expected[[out]]
    )
    expect_equal(predict_flux(factor("W"), out), expected[[out]][2])
  }
})

test_that("Flux is checked before taking fractional powers of its logarithm", {
  predict_flux <- function(flux, output = "TTS") {
    E900_15_flux("P", 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, flux, output)
  }
  for (flux in list(-1, 0, 0.5, Inf, NA_real_, c(1e13, 0), numeric())) {
    expect_error(predict_flux(flux), "flux")
  }
  for (output in c("TTS", "TTS2", "SD")) {
    expect_error(predict_flux(1, output), "flux")
  }
  expect_equal(predict_flux(1, "TTS1"), 0)
})

test_that("E900-Flux computes SD in Celsius before output conversion", {
  form <- c("F", "P", "W")
  fluence <- c(0, 1e18, 1e19)
  pred <- function(output, unit = "C") {
    E900_15_flux(form, 0.2, 0.18, 1.36, 0.012, 290, fluence, 1e13, output, unit)
  }
  tts <- pred("TTS")
  expect_equal(round(tts, 2), c(0, 22.94, 50.79))
  expect_equal(tts, pred("TTS1") + pred("TTS2"))
  sd <- c(6.818, 6.293, 6.862) * tts^c(0.238, 0.202, 0.237)
  expect_equal(round(pred("SD"), 2), c(0, 11.85, 17.41))
  expect_equal(pred("SD", "F"), sd * 1.8)
  expect_equal(pred("TTS", "F"), tts * 1.8)
})

test_that("The flux vector determines length even with scalar chemistry", {
  flux <- c(1e10, 1e12, 1e14)
  calc <- function(x) {
    E900_15_flux("W", 0.2, 0.3, 1.36, 0.01, 290, 1e19, x)
  }
  expect_equal(calc(flux), vapply(flux, calc, numeric(1)))
  expect_error(
    E900_15_flux("W", 0.2, 0.3, 1.36, 0.01, 290, 1:2, flux), "length"
  )
})
