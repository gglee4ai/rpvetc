test_that("B-5a의 Cu 승수는 최종 TTS에서만 적용한다", {
  cu <- c(0, 0.046, 0.2, 0.3, 0.4)
  term <- function(output) {
    MRP462_2021("P", cu, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13,
      output,
      output_unit = "Fahrenheit"
    )
  }
  expect_equal(term("TTS1"), rep(262.07175201, 5))
  expect_equal(term("TTS2"), rep(16.90037071, 5))
  expect_equal(term("TTS"), c(0, 0, 0.154, 0.254, 0.254) * term("TTS1") +
    term("TTS2"))
})

test_that("B-5b는 섭씨 총 TTS에 제품별 계수를 적용한 뒤 SD를 환산한다", {
  form <- factor(c("P", "W", "F"), levels = c("P", "W", "F"))
  # MRP-462, p. B-17. Apply Eq. B-5b to the reference shifts from Eq. B-5a.
  tts_C <- c(31.8107891792299, 32.2155473540093, 29.1793886189595)
  sd_C <- c(6.293, 6.862, 6.818) * tts_C^c(0.202, 0.237, 0.238)
  for (model in list(MRP462_2021, E900_15_flux)) {
    sd_shift <- function(unit) {
      model(
        form, 0.2, 0.18, 1.36, 0.012, 290, 2.56894e18, 1e13,
        output = "SD", output_unit = unit
      )
    }
    expect_equal(sd_shift("C"), sd_C, tolerance = 1e-12)
    expect_equal(sd_shift("F"), sd_C * 1.8, tolerance = 1e-12)
  }
})

test_that("두 모델의 항별 기여분과 최종 TTS, SD가 일치한다", {
  grid <- expand.grid(
    product_form = c("F", "P", "W"),
    Cu = c(0, 0.045, 0.046, 0.047, 0.2, 0.3, 0.4),
    Ni = c(0.18, 0.8, 1.2), Mn = c(0.9, 1.36), P = c(0.005, 0.012),
    temperature = c(275, 290, 320),
    fluence = c(0, 1e16, 3.6e16, 2.56894e18, 1e19, 2e20),
    flux = c(1e10, 1e12, 1e14),
    stringsAsFactors = FALSE
  )
  effective_cu <- pmax(pmin(grid$Cu, 0.30) - 0.046, 0)
  reference <- do.call(E900_15_flux, grid)
  for (input in c("Celsius", "Fahrenheit")) {
    args <- as.list(grid)
    if (input == "Fahrenheit") {
      args$temperature <- unitconv$C_to_F(grid$temperature)
    }
    for (unit in c("Celsius", "Fahrenheit")) {
      calc <- function(fn, item) {
        do.call(fn, c(args, list(
          output = item, output_unit = unit,
          temperature_unit = input
        )))
      }
      total <- calc(MRP462_2021, "TTS")
      expected <- if (unit == "Celsius") reference else reference * 1.8
      expect_lt(max(abs(total - expected)), 1e-10)
      expect_lt(max(abs(total - calc(E900_15_flux, "TTS"))), 1e-10)
      sd_mrp <- calc(MRP462_2021, "SD")
      sd_flux <- calc(E900_15_flux, "SD")
      expect_length(sd_mrp, nrow(grid))
      expect_length(sd_flux, nrow(grid))
      expect_lt(max(abs(sd_mrp - sd_flux)), 1e-10)
      expect_equal(calc(MRP462_2021, "TTS2"), calc(E900_15_flux, "TTS1"))
      expect_equal(
        effective_cu * calc(MRP462_2021, "TTS1"),
        calc(E900_15_flux, "TTS2")
      )
    }
  }
})

test_that("조사량과 중성자속의 경계 및 입력 길이를 확인한다", {
  shift <- function(flux, output = "TTS", f = 1e19) {
    MRP462_2021("W", 0.2, 0.5, 1.36, 0.012, 290, f, flux, output)
  }
  expect_equal(shift(1e12, f = 0), 0)
  expect_equal(shift(1e12, "SD", f = 0), 0)
  expect_equal(shift(1, "TTS2"), 0)
  expect_error(shift(1), "flux")
  expect_error(shift(1, "TTS1"), "flux")
  expect_error(shift(1, "SD"), "flux")
  expect_error(shift(NA_real_), "flux")
  expect_error(shift(1:3 + 1, f = c(1e18, 1e19)), "length")
})
