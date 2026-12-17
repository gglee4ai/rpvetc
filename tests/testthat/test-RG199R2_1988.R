test_that("Position 1.1 uses the published CFs and nominal SDs", {
  form <- c("B", "F", "P", "W")
  cf <- c(149, 149, 149, 160)
  sd <- c(17, 17, 17, 28)
  expect_equal(RG199R2_1988(form, 0.20, 0.60, output = "CF",
                            output_unit = "F"), cf)
  expect_equal(RG199R2_1988(form, 0.20, 0.60, 1e19), cf * 5 / 9)
  expect_equal(RG199R2_1988(form, output = "SD", output_unit = "F"), sd)
  expect_equal(RG199R2_1988(form, output = "SD"), sd * 5 / 9)
  expect_equal(RG199R2_1988("P", 0.15, 0.59, output = "CF"), 109.45 * 5 / 9)
})

test_that("Eq. (2) handles scalar and paired inputs with dimensionless FF", {
  fluence <- c(0, 1e18, 1e19, 1e20)
  ff <- c(0, 0.416869383470335, 1, 1.51356124843621)
  for (unit in c("C", "F")) {
    expect_equal(
      RG199R2_1988(fluence = fluence, output = "FF", output_unit = unit), ff
    )
  }
  expect_equal(
    RG199R2_1988("W", 0.2, 0.6, fluence, output_unit = "F"), 160 * ff
  )
  expect_equal(
    RG199R2_1988(c("P", "W"), 0.2, c(0.4, 0.6), fluence[2:3]),
    c(125, 160) * ff[2:3] * 5 / 9
  )
  expect_equal(RG199R2_1988("W", fluence = fluence, output = "SD"),
               rep(28 * 5 / 9, 4))
})

test_that("Position 1.1 checks the inputs needed for each output", {
  expect_error(RG199R2_1988("W", 0.2, 0.6))
  expect_error(RG199R2_1988("W", 0.2, output = "CF"))
  expect_error(RG199R2_1988("X", output = "SD"))
  expect_error(RG199R2_1988(fluence = Inf, output = "FF"))
  expect_error(RG199R2_1988("W", 0.2, 0.6, -1))
  expect_error(RG199R2_1988(c("P", "W"), 0.2, 0.6, 1:3))
  expect_error(RG199R2_1988("P", output = "Margin"))
})

test_that("Eq. (3) uses inches and preserves the surface fluence unit", {
  f <- RG199R2_fluence(1e19, depth_in = c(0, 1, 2))
  expect_equal(f / 1e19, c(1, 0.786627861066554, 0.618783391806141))
  expect_equal(RG199R2_fluence(c(0, 1e19), 2), c(0, f[3]))
  expect_equal(RG199R2_fluence(c(1e19, 2e19), c(0, 1)), c(f[1], 2 * f[2]))
  expect_equal(RG199R2_1988("W", 0.2, 0.6, f[3], output_unit = "F"),
               138.485782976697)
  expect_error(RG199R2_fluence(1:2, 1:3))
  for (bad in list(-1, Inf, NA_real_, numeric())) {
    expect_error(RG199R2_fluence(bad, 1))
    expect_error(RG199R2_fluence(1e19, bad))
  }
})
