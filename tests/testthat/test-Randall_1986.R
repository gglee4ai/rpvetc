# Independent evaluations of Randall (1986), p. 153, in degrees Fahrenheit.
test_that("Guthrie uses the printed weld coefficient and separate exponents", {
  pf <- c("B", "W")
  expect_equal(
    Randall_1986_Guthrie(pf, 0.2, 0.5, output = "CF", output_unit = "F"),
    c(141.1362757637, 145.6286094484)
  )
  expect_equal(
    Randall_1986_Guthrie(pf, fluence = 1e18, output = "FF"),
    c(0.42718296849, 0.42055642253)
  )
  expect_equal(
    Randall_1986_Guthrie(pf, 0.2, 0.5, 1e18, output_unit = "F"),
    c(60.2910132424, 61.2450470081)
  )
  expect_equal(Randall_1986_Guthrie(pf, output = "SD"), c(17, 28) * 5 / 9)
})

test_that("Odette uses Randall's Fahrenheit coefficients and recommended FF", {
  pf <- c("B", "W")
  expect_equal(
    Randall_1986_Odette(pf, 0.2, 0.5, output = "CF", output_unit = "F"),
    c(124.2488033741, 143.9042098729)
  )
  expect_equal(
    Randall_1986_Odette(pf, fluence = 1e18, output = "FF"),
    c(0.52480746025, 0.32766766815)
  )
  expect_equal(
    Randall_1986_Odette(pf, 0.2, 0.5, 1e18),
    c(65.2066989378, 47.1527568866) * 5 / 9
  )
  expect_equal(Randall_1986_Odette(pf, output = "SD"), c(23, 27) * 5 / 9)
})

test_that("zero copper limits preserve the unadjusted equations", {
  pf <- c("P", "W")
  expect_equal(
    Randall_1986_Guthrie(pf, 0, 0, output = "CF", output_unit = "F"),
    c(-38, 0)
  )
  expect_equal(Randall_1986_Odette(pf, 0, 0, output = "CF"), c(0, 0))
})

test_that("both correlations expand scalars and validate inputs", {
  for (model in list(Randall_1986_Guthrie, Randall_1986_Odette)) {
    expect_equal(model("P", fluence = c(0, 1e19), output = "FF"), c(0, 1))
    expect_equal(model("F", 0.2, 0.5, 1e18), model("B", 0.2, 0.5, 1e18))
    expect_error(model("W", 0.2, 0.5), "fluence")
    expect_error(model("X", output = "SD"), "product_form")
    expect_error(model("W", 0.2, 0.5, -1), "fluence")
    expect_error(model("W", 1:2, 1:3, 1e18), "length")
  }
})
