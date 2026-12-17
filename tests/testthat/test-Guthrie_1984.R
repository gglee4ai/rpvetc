test_that("printed equations give distinct plate and weld factors", {
  form <- c("P", "W")
  cf <- c(140.680429154487, 145.064531139791)
  ff <- c(0.427084617300374, 0.420701702663314)
  tts <- c(60.0824472470964, 61.0288952465656)
  expect_equal(
    Guthrie_1984(form, 0.2, 0.5, output = "CF", output_unit = "F"), cf
  )
  expect_equal(Guthrie_1984(form, fluence = 1e18, output = "FF"), ff)
  expect_equal(Guthrie_1984(form, 0.2, 0.5, 1e18, output_unit = "F"), tts)
  expect_equal(Guthrie_1984(form, 0.2, 0.5, 1e18), tts * 5 / 9)
  expect_equal(Guthrie_1984(form, output = "SD"), c(17.2, 28.2) * 5 / 9)
})

test_that("limiting values and scalar expansion follow package conventions", {
  expect_equal(Guthrie_1984("W", fluence = c(0, 1e19), output = "FF"), c(0, 1))
  expect_equal(Guthrie_1984(c("B", "F", "W"), 0, 0, 1e19, output_unit = "F"),
               c(-38.39, -38.39, 0))
  expect_equal(Guthrie_1984("W", 0, 0.5, 1e19, output_unit = "F"), 125.6)
  expect_error(Guthrie_1984("W", 0.2, 0.5))
  expect_error(Guthrie_1984("P", 0.2, -1, 1e19))
  expect_error(Guthrie_1984("P", fluence = Inf, output = "FF"))
  expect_error(Guthrie_1984("X", output = "SD"))
  expect_error(Guthrie_1984("P", 1:2, 1:3, 1e18))
})

test_that("CR3391 Vol. 2는 Guthrie_1984와 같은 식이다", {
  expect_identical(Guthrie_1984, CR3391V2_1984)
})
