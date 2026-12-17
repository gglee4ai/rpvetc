test_that("Guthrie equation (5) reproduces chemistry and fluence factors", {
  cf <- 129.54279079540945
  ff <- c(0, 0.46448549637645, 1)
  f <- c(0, 1e18, 1e19)
  expect_equal(
    Guthrie_1982(0.2, 0.5, output = "CF", output_unit = "Fahrenheit"), cf
  )
  expect_equal(Guthrie_1982(fluence = f, output = "FF"), ff)
  expect_equal(Guthrie_1982(0.2, 0.5, f), cf * ff * 5 / 9)
  expect_equal(
    Guthrie_1982(c(0, 0.2), 0.5, 1e19, output_unit = "Fahrenheit"),
    c(-28.5, cf)
  )
  expect_equal(Guthrie_1982(0, 0, output = "CF"), -28.5 * 5 / 9)
})

test_that("Guthrie requires valid inputs of compatible lengths", {
  expect_error(Guthrie_1982(0.2, 0.5))
  expect_error(Guthrie_1982(-0.1, 0.5, 1e19))
  expect_error(Guthrie_1982(fluence = -1, output = "FF"))
  expect_error(Guthrie_1982(c(0.1, 0.2), 0.5, 1:3))
  expect_error(Guthrie_1982(0.1, 1:2, 1:3))
})
