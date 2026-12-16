test_that("HEDL-SA-3011 combines the plate and weld terms in each unit", {
  form <- c("P", "W")
  expected_F <- c(57.56468836930265, 58.38140648278753)
  expect_equal(
    Guthrie_1983(form, 0.2, 0.5, 1e18, output_unit = "F"), expected_F
  )
  expect_equal(Guthrie_1983(form, 0.2, 0.5, 1e18), expected_F * 5 / 9)
  expect_equal(
    Guthrie_1983("W", 0.35, 0.60, 6.22e18, output_unit = "Fahrenheit"),
    183.7281846421275
  )
})

test_that("the plate saturation term includes Cu at reference fluence", {
  plate <- -37.8 + 539.8 * 0.2 + 522.2 * 0.2 * tanh(0.30421 * 0.5 / 0.2)
  expect_equal(
    Guthrie_1983(c("P", "B", "F"), 0.2, 0.5, 1e19, output_unit = "F"),
    rep(plate, 3)
  )
})

test_that("CF and FF use only their respective inputs and reproduce TTS", {
  form <- c("P", "W")
  cf <- Guthrie_1983(form, 0.2, 0.5, output = "CF", output_unit = "F")
  ff <- Guthrie_1983(form, fluence = 1e18, output = "FF")
  expect_equal(cf, c(137.1463635306854, 145.1297910127731))
  expect_equal(ff, c(0.4197317879042631, 0.4022703131822830))
  expect_equal(Guthrie_1983(form, 0.2, 0.5, output = "CF"), cf * 5 / 9)
  expect_equal(
    Guthrie_1983(form, fluence = 1e18, output = "FF", output_unit = "F"), ff
  )
  expect_equal(Guthrie_1983(form, 0.2, 0.5, 1e18, "TTS", "F"), cf * ff)
  expect_equal(Guthrie_1983("W", fluence = c(0, 1e19), output = "FF"), c(0, 1))
  expect_error(Guthrie_1983("W", Cu = 0.2, output = "CF"))
  expect_error(Guthrie_1983("P", output = "FF"))
  expect_error(Guthrie_1983("P", 0.2, 0.5, output = "TTS"))
})

test_that("SD uses the published residual SD for each product", {
  form <- c("B", "F", "P", "W")
  sd_F <- c(15.56, 15.56, 15.56, 26.42)
  expect_equal(Guthrie_1983(form, output = "SD", output_unit = "F"), sd_F)
  expect_equal(Guthrie_1983(form, output = "SD"), sd_F * 5 / 9)
  expect_equal(Guthrie_1983("W", fluence = 1:2, output = "SD"),
               rep(26.42 * 5 / 9, 2))
})

test_that("legacy positional units cannot silently select a factor", {
  expect_warning(
    old_F <- Guthrie_1983("P", 0.2, 0.5, 1e18, "F"), "output_unit"
  )
  expect_warning(
    old_C <- Guthrie_1983("P", 0.2, 0.5, 1e18, "Celsius"), "output_unit"
  )
  expect_equal(old_F, 57.56468836930265)
  expect_equal(old_C, old_F * 5 / 9)
})

test_that("scalar expansion and limiting values follow package conventions", {
  expect_equal(
    Guthrie_1983("P", c(0, 0.2), c(0, 0.65), c(1e19, 3e19), output_unit = "F"),
    c(-37.8, 190.3252045716795)
  )
  expect_equal(Guthrie_1983(c("P", "W"), 0.2, 0.5, 0), c(0, 0))
  expect_equal(Guthrie_1983("W", 0, 0.5, 1e19, output_unit = "F"), 130.65)
})

test_that("invalid inputs and incompatible lengths are rejected", {
  expect_error(Guthrie_1983("X", 0.2, 0.5, 1e19))
  expect_error(Guthrie_1983("P", -0.1, 0.5, 1e19))
  expect_error(Guthrie_1983("W", 0.2, NA_real_, 1e19))
  expect_error(Guthrie_1983("W", 0.2, 0.5, Inf))
  expect_error(Guthrie_1983("P", 0.2, 0.5, -1))
  expect_error(Guthrie_1983("P", 0.2, 1:2, 1:3))
})
