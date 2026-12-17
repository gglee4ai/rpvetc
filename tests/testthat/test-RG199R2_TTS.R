# Input Data for Testing
flu1 <- c(0.54, 1.12, 1.23, 2.94, 3.89, 5.52) * 1e19
tts1 <- c(-9.27, -11.05, 3.12, 12.80, 24.03, 37.56)

flu2 <- c(1e18, 1e19, 1e20)
tts2 <- c(50, 142, 200)

flu3 <- c(0, 1e18, 1e19, 1e20)
tts3 <- c(0, 100, 200, 250)

test_that("RG199R2_TTS default call returns value", {
  test1 <- RG199R2_TTS(20, 1e19)
  expect_equal(round(test1, 2), c(20))
})

test_that("RG199R2_TTS converts Celsius input to Fahrenheit output", {
  test1 <- RG199R2_TTS(20, 1e19, output_unit = "F", input_unit = "C")
  expect_equal(round(test1, 2), c(36))
})

test_that("RG199R2_TTS returns FF output as 1", {
  test1 <- RG199R2_TTS(NULL, 1e19, output = "FF")
  expect_equal(round(test1, 2), c(1))
})

test_that("FF is invariant to temperature units while Margin is converted", {
  fluence <- c(low = 1e18, reference = 1e19)
  ff <- c(low = 0.1^0.38, reference = 1)
  for (input in c("C", "F")) {
    for (output in c("C", "F")) {
      expect_equal(
        RG199R2_TTS(
          fluence = fluence, output = "FF", input_unit = input,
          output_unit = output, use_names = TRUE
        ),
        ff
      )
    }
  }
  expect_equal(
    RG199R2_TTS(36, 1e19, 9, "Margin", output_unit = "C", input_unit = "F"),
    10
  )
})

test_that("RG199R2_TTS returns expected margin value", {
  test1 <- RG199R2_TTS(20, 1e19, 8, output = "Margin")
  expect_equal(round(test1, 2), c(16))
})

test_that("Eq. (4) caps only the shift SD before adding the initial SD", {
  cf <- c(0, 20, 100)
  expect_equal(
    RG199R2_TTS(cf, 1e19, 28, "Margin", "F", "F", FALSE),
    c(0, 20, 56)
  )
  expected <- c(20, 28.2842712474619, 59.464274989274)
  expect_equal(
    RG199R2_TTS(cf, 1e19, 28, "Margin", "F", "F", sd_initial = 10), expected
  )
  expect_equal(
    RG199R2_TTS(cf, 1e19, 28, "Margin", "C", "F", sd_initial = 10),
    expected * 5 / 9
  )
  expect_equal(
    RG199R2_TTS(40, 1e19, 4, "Margin", "F", "C", sd_initial = c(0, 3)),
    c(8, 10) * 1.8
  )
})

test_that("sd_initial applies only to the margin and respects vector lengths", {
  expect_equal(RG199R2_TTS(20, 1e19, sd_initial = c(3, 4)), 20)
  expect_equal(RG199R2_TTS(fluence = 1e19, output = "FF", sd_initial = 1:2), 1)
  expect_error(RG199R2_TTS(20, 1:2, 8, "Margin", sd_initial = 1:3))
  for (bad in list(-1, Inf, NA_real_, numeric())) {
    expect_error(RG199R2_TTS(20, 1e19, 8, "Margin", sd_initial = bad))
  }
})

test_that("RG199R2_P11 computes Chemistry Factor for B and W", {
  test1 <- RG199R2_P11(c("B", "W"), 0.1, 0.4, output_unit = "F")
  expect_equal(round(test1, 2), c(65, 97))
})

test_that("RG199R2_P11 matches the corrected CFs in Tables 1 and 2", {
  cf <- RG199R2_P11(
    product_form = c("W", "B", "B"),
    Cu = c(0.07, 0.11, 0.21),
    Ni = c(1.00, 0.60, 1.20),
    output_unit = "Fahrenheit"
  )
  expect_equal(cf, c(95, 74, 174))
})

test_that("P1.1 interpolates both axes and keeps mixed materials in order", {
  # Tables 1 and 2 at the midpoint of Cu 0.20-0.21 and Ni 0.40-0.60.
  weld <- mean(c(129, 133, 160, 164))
  base <- mean(c(125, 129, 149, 155))
  cf <- RG199R2_P11(c("W", "P", "B", "W", "F"), 0.205, 0.5, output_unit = "F")
  expect_equal(cf, c(weld, base, base, weld, base))
  expect_equal(RG199R2_P11("W", 0.205, 0.5), weld * 5 / 9)
})

test_that("Repeated Cu values retain their own Ni and original row order", {
  cf <- RG199R2_P11(
    c("W", "W", "P", "W", "W", "F"),
    Cu = c(0.20, 0.10, 0.20, 0.20, 0.10, 0.20),
    Ni = c(0.60, 0.40, 0.40, 0.50, 0.60, 0.60),
    output_unit = "F"
  )
  expect_equal(cf, c(160, 97, 125, 144.5, 122, 149))
})

test_that("CF uses table limits and reports each affected element once", {
  expect_silent(RG199R2_P11("W", c(0, 0.40), c(0, 1.20)))
  form <- c("W", "P", "W", "F")
  cu <- c(0.41, 0.30, 0.42, 0.40)
  ni <- c(0.60, 1.30, 1.70, 1.20)
  messages <- capture.output(
    cf <- RG199R2_P11(form, cu, ni, output_unit = "F"),
    type = "message"
  )
  expect_length(messages, 2)
  expect_match(messages[1], "Cu.*0[.]40 wt%.*n = 2")
  expect_match(messages[2], "Ni.*1[.]20 wt%.*n = 2")
  expect_equal(cf, c(231, 257, 320, 320))
  expect_equal(suppressMessages(RG199R2_P11(form, cu, ni)), cf * 5 / 9)
  expect_error(RG199R2_P11("W", -0.01, 0.60))
  expect_error(RG199R2_P11("W", 0.20, 101))
})

test_that("RG199R2_P11 returns SD for all product forms", {
  test1 <- RG199R2_P11(c("B", "F", "P", "W"), output = "SD", output_unit = "F")
  expect_equal(round(test1, 2), c(17, 17, 17, 28))
})

test_that("RG199R2_P11 throws error on invalid product_form", {
  expect_error(
    RG199R2_P11("X", 0.2, 0.2),
    regexp = "Invalid"
  )
})

test_that("Invalid fluences and non-finite surveillance shifts are rejected", {
  for (bad in c(-1, Inf, NA_real_, NaN)) {
    expect_error(RG199R2_TTS(fluence = bad, output = "FF"), "fluence")
    expect_error(RG199R2_P21(c(flu2, bad), c(tts2, 30)), "fluence")
  }
  expect_error(RG199R2_P21(flu2, c(20, 30, Inf)), "SV_tts")
  expect_error(RG199R2_P21(flu2, tts2, output = "SD"), "product_form")
})

test_that("P2.1 halves SD up to and including the scatter limit", {
  # Both FFs are 1, so the fitted CF is 100 and the residuals are +/- d.
  assigned_sd <- function(form, d) {
    RG199R2_P21(
      c(1e19, 1e19), c(100 - d, 100 + d), form,
      output = "SD",
      output_unit = "F", SV_tts_unit = "F"
    )
  }
  expect_equal(assigned_sd("P", 17), 8.5)
  expect_equal(assigned_sd("P", 18), 17)
  expect_equal(assigned_sd("W", 28), 14)
  expect_equal(assigned_sd("W", 29), 28)
})

test_that("RG199R2_P21 computes CF from SV data", {
  test1 <- RG199R2_P21(flu2, tts2)
  expect_equal(round(test1, 2), c(134.37))
})

test_that("RG199R2_P21 returns SD for base metal in Celsius", {
  test1 <- RG199R2_P21(flu2, tts2, "B", output = "SD")
  expect_equal(round(test1, 2), c(4.72))
})

test_that("RG199R2_P21 returns SD for base metal in Fahrenheit", {
  test1 <- RG199R2_P21(flu2, tts2, "B", output = "SD", output_unit = "F")
  expect_equal(round(test1, 2), c(8.5))
})

test_that("RG199R2_P21 returns SD for weld metal in Celsius", {
  test1 <- RG199R2_P21(flu2, tts2, "W", output = "SD")
  expect_equal(round(test1, 2), c(7.78))
})

test_that("RG199R2_P21 returns SD for weld metal in Fahrenheit", {
  test1 <- RG199R2_P21(flu2, tts2, "W", output = "SD", output_unit = "F")
  expect_equal(round(test1, 2), c(14))
})

test_that("RG199R2_P21 returns max SD when data scatter is large", {
  test1 <- RG199R2_P21(flu1, tts1, "W", output = "SD", output_unit = "F")
  expect_equal(round(test1, 2), c(28))
})

test_that("RG199R2_P21 throws error when product_form is not unique for SD", {
  expect_error(
    RG199R2_P21(flu2, tts2, c("B", "W"), output = "SD"),
    regexp = "product_unique"
  )
})

test_that("RG199R2_P21 warns on unnecessary product_form for CF", {
  expect_warning(
    RG199R2_P21(flu2, tts2, c("B", "W")),
    regexp = "ignored"
  )
})

test_that("RG199R2_P11 interpolates TTS over fluence", {
  test1 <- RG199R2_TTS(RG199R2_P11("B", 0.1, 0.5), flu1)
  expect_equal(round(test1, 2), c(29.89, 37.25, 38.19, 46.43, 48.76, 51.33))
})

test_that("RG199R2_P21 estimates CF from surveillance data", {
  test1 <- RG199R2_P21(flu1, tts1, output = "CF")
  expect_equal(round(test1, 2), 10.34)
})

test_that("RG199R2_P21 default fluence uses SV fluence", {
  test1 <- RG199R2_P21(flu3, tts3)
  expect_equal(round(test1, 2), 178.97)
})

test_that("RG199R2_P21 calculates margin using full pipeline", {
  test1 <- RG199R2_TTS(
    cf = RG199R2_P21(flu2, tts2),
    fluence = c(1e17, 1e18, 1e19, 1e20),
    sd = RG199R2_P21(flu2, tts2, "W", output = "SD"),
    output = "Margin"
  )
  expect_equal(round(test1, 2), c(14.73, 15.56, 15.56, 15.56))
})

test_that("RG199R2_P21 returns CF in both Celsius and Fahrenheit", {
  test_c <- RG199R2_P21(flu2, tts2, output_unit = "C")
  test_f <- RG199R2_P21(flu2, tts2, output_unit = "F")
  expect_equal(round(test_c, 2), round(unitconv$dF_to_dC(test_f), 2))
})

test_that("RG199R2_P11 SD is constant across fluence", {
  test1 <- RG199R2_P11("B", output = "SD", output_unit = "F")
  expect_equal(round(test1, 2), rep(17))
})

test_that("RG199R2_TTS margin computation for multiple fluences", {
  test1 <- RG199R2_TTS(
    cf = RG199R2_P21(flu2, tts2),
    fluence = 10^(17:21),
    sd = RG199R2_P21(flu2, tts2, "W", output = "SD"),
    output = "Margin"
  )
  expect_equal(round(test1, 2), c(14.73, 15.56, 15.56, 15.56, 15.56))
})
