test_that("ASTM uses the printed fluence unit and coefficient", {
  # At 550 degF and Mn = 1.36 the temperature and Mn factors are one.
  fluence <- 2.5e18
  tts1 <- 1.080 * 1.8943e-12 * (fluence * 1e4)^0.5695 *
    1.09^0.216 * 1.66^0.39 * 5 / 9
  tts2 <- 0.147 * 0.819 * 113.87 * log(fluence / 4.5e16) *
    1.1^(-0.098) * 0.168^0.73 * 5 / 9
  plate <- function(output) {
    ASTM_E900_15(
      "P", 0.2, 0, 1.36, 0.012, 550, fluence,
      output = output, temperature_unit = "F"
    )
  }
  expect_equal(plate("TTS1"), tts1)
  expect_equal(plate("TTS2"), tts2)
  expect_equal(plate("TTS"), tts1 + tts2)
  expect_equal(plate("SD"), 6.593 * (tts1 + tts2)^0.163)
})

test_that("The printed and PLOTTER coefficients give distinct matrix terms", {
  # Plate reference values from the implementations before the refactor.
  plate <- function(model, output) {
    model("P", 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, output)
  }
  expect_equal(plate(ASTM_E900_15, "TTS1"), 7.84633303222191)
  expect_equal(plate(E900_15_plotter, "TTS1"), 7.84648584204173)
  expect_equal(plate(ASTM_E900_15, "TTS2"), plate(E900_15_plotter, "TTS2"))
  expect_equal(plate(ASTM_E900_15, "SD"), 11.583860087845)
  expect_equal(plate(E900_15_plotter, "SD"), 11.5838691772082)
})

test_that("ASTM and PLOTTER respect the copper and dose limits", {
  for (model in list(ASTM_E900_15, E900_15_plotter)) {
    cu <- c(0, 0.053, 0.28, 0.4)
    tts2 <- model("W", cu, 0.6, 1, 0.01, 290, 1e19, "TTS2")
    expect_equal(tts2[1:2], c(0, 0))
    expect_gt(tts2[3], 0)
    expect_equal(tts2[3], tts2[4])

    fluence <- c(0, 4.5e16, 1e19, 2e20)
    tts2 <- model("F", 0.2, 0.6, 1, 0.01, 290, fluence, "TTS2")
    expect_equal(tts2[1:2], c(0, 0))
    expect_equal(tts2[3], tts2[4])
  }
})

test_that("E900 preserves names and checks vector lengths and units", {
  form <- c("P", "W", "F")
  for (model in list(ASTM_E900_15, E900_15_plotter)) {
    for (out in c("TTS", "TTS1", "TTS2", "SD")) {
      ref <- model(form, 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, out)
      expect_null(names(ref))
      actual <- model(
        factor(form, levels = form), 0.2, 0.18, 1.36, 0.012, 554, 2.56894e18,
        output = out, output_unit = "F", temperature_unit = "F",
        use_names = TRUE
      )
      expect_named(actual, form)
      expect_equal(unname(actual), ref * 1.8)
    }
    expect_error(model("P", 0.2, 0.5, 1:2, 0.01, 290, 1:3), "length")
    expect_error(model("P", 0.2, 0.5, 1, 0.01, 290, Inf), "fluence")
    expect_error(model("P", 0.2, 0.5, 1, 0.01, -20, 1e19), "temperature")
    expect_error(model("B", 0.2, 0.5, 1, 0.01, 290, 1e19), "product_form")
    expect_error(model("P", 0.2, 0.5, NA_real_, 0.01, 290, 1e19), "Mn")
  }
})
