test_that("temperature and temperature differences use distinct conversions", {
  expect_equal(unitconv$F_to_C(c(32, 212, NA)), c(0, 100, NA))
  expect_equal(unitconv$C_to_F(c(0, 100)), c(32, 212))
  expect_equal(unitconv$dF_to_dC(c(0, 180)), c(0, 100))
  expect_equal(unitconv$dC_to_dF(c(0, 100)), c(0, 180))
})

test_that("stress and energy conversions work in both directions", {
  expect_equal(unitconv$ksi_to_MPa(10), 68.94757)
  expect_equal(unitconv$MPa_to_ksi(68.94757), 10)
  expect_equal(unitconv$ftlb_to_J(20), 27.11636)
  expect_equal(unitconv$J_to_ftlb(27.11636), 20)
})
