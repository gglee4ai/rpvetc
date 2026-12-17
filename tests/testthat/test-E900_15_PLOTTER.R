test_that("PLOTTER reproduces the spreadsheet reference values", {
  form <- c("F", "P", "W")
  plotter <- function(product, fluence = 2.56894e18, output = "TTS",
                      unit = "C", use_names = FALSE) {
    E900_15_plotter(
      product, 0.2, 0.18, 1.36, 0.012, 290, fluence, output, unit,
      use_names = use_names
    )
  }
  expect_equal(round(plotter(form), 2), c(28.88, 31.74, 34.92))
  expect_equal(round(plotter("P", unit = "F"), 2), 57.14)
  expect_equal(round(plotter("P", output = "TTS1"), 2), 7.85)
  expect_equal(round(plotter("P", output = "TTS2"), 2), 23.90)
  expect_equal(round(plotter("P", output = "SD"), 2), 11.58)

  fluence <- c(0, 1e18, 1e19)
  expect_equal(round(plotter(form, fluence), 2), c(0, 22.91, 52.05))
  sd <- plotter(form, fluence, "SD", use_names = TRUE)
  expect_equal(round(sd, 2), c(F = 0, P = 10.98, W = 15.71))
})

test_that("The legacy PLOTTER terms retain their units and names", {
  fluence <- 2.56894e18
  tts1 <- e900_15_plotter_tts1("P", 0.18, 1.36, 0.012, 290, fluence)
  tts2 <- e900_15_plotter_tts2("P", 0.2, 0.18, 0.012, 290, fluence)
  total <- e900_15_plotter_tts("P", 0.2, 0.18, 1.36, 0.012, 290, fluence)
  expect_equal(round(tts1, 2), c(P = 7.85))
  expect_equal(round(tts2, 2), c(P = 23.90))
  expect_equal(round(total, 2), c(P = 31.74))
  expect_equal(total, tts1 + tts2)
  expect_equal(round(e900_15_plotter_sd("P", 31.74), 2), c(P = 11.58))
})

test_that("Normalized PLOTTER factors reconstruct TTS for each product", {
  form <- factor(c("P", "W", "F"), levels = c("P", "W", "F"))
  fluence <- c(2.56894e18, 1e17, 1e19)
  cf1 <- e900_15_plotter_cf1(form, 0.18, 1.36, 0.012, 290)
  cf2 <- e900_15_plotter_cf2(form, 0.2, 0.18, 0.012, 290)
  expect_equal(round(cf1[1], 3), c(P = 17.015))
  expect_equal(round(cf2[1], 4), c(P = 31.7866))
  expect_equal(round(e900_15_plotter_ff1(fluence[1]), 4), 0.4612)
  raw <- 113.87 * (log(fluence) - log(4.5e16))
  expect_equal(e900_15_plotter_ff2(fluence), pmin(raw / 612.6, 1))
  reference <- e900_15_plotter_tts_by_cf(0.2437, 0.7405, fluence[1])
  expect_equal(round(reference, 2), 0.67)

  tts <- e900_15_plotter_tts_by_cf(cf1, cf2, fluence)
  direct <- function(output) {
    E900_15_plotter(
      form, 0.2, 0.18, 1.36, 0.012, 290, fluence, output,
      use_names = TRUE
    )
  }
  expect_equal(tts, direct("TTS"))
  expect_equal(e900_15_plotter_sd(form, tts), direct("SD"))
  expect_equal(
    e900_15_plotter_tts(form, 0.2, 0.18, 1.36, 0.012, 290, fluence), tts
  )
})
