fNP3319 <- function(...) NP3319(..., output_unit = "F")

test_that("검증된 SD가 없으면 임시값을 반환하지 않는다", {
  expect_error(NP3319("B", output = "SD"), "SD")
  expect_error(fNP3319(c("P", "W"), output = "SD"), "SD")
  expect_equal(
    NP3319("W", fluence = 1e18, output = "FF"),
    fNP3319("W", fluence = 1e18, output = "FF")
  )
})

test_that("극저조사량에서도 용접재 FF의 저조사량 극한이 유지된다", {
  f <- 1e-19
  limit <- (f / 0.11)^1.36 * f^0.18
  for (model in list(Odette_1984, Randall_1986_Odette)) {
    ff <- model("W", fluence = 1, output = "FF")
    expect_equal(ff / limit, 1)
    expect_error(model("W", fluence = Inf, output = "FF"), "fluence")
  }
})

## 단일값 계산
test_that("조사량이 0이면 TTS가 0이다", {
  test1 <- NP3319("B", 0.1, 0.6, 0)
  expect_equal(round(test1, 2), c(0))
})

test_that("Cu와 Ni가 모두 0이면 모든 제품의 CF와 TTS가 0이다", {
  forms <- c("B", "P", "F", "W")
  for (unit in c("Celsius", "Fahrenheit")) {
    cf <- NP3319(forms, 0, 0, output = "CF", output_unit = unit)
    tts <- NP3319(forms, 0, 0, 1e19, output_unit = unit)
    expect_equal(cf, numeric(4))
    expect_equal(tts, numeric(4))
  }
  expect_equal(NP3319("P", 0, 0, 1e19, output = "FF"), 1)
})

test_that("벡터에서 Cu가 0인 행만 CF의 극한값을 사용한다", {
  cu <- c(0, 0.1, 0, 0.1)
  ni <- c(0, 0.6, 0.6, 0)
  tts <- NP3319("W", cu, ni, 1e19)
  expect_equal(round(tts, 2), c(0, 68.07, 0, 24.34))
})

test_that("NP3319 원식의 TTS는 섭씨 온도 차이다", {
  test1 <- NP3319("B", 0.1, 0.6, 1e18, output_unit = "C")
  expect_equal(round(test1, 2), 18.82)
})

test_that("fluence 있을 경우, NP3319 TTS 화씨 계산", {
  test1 <- NP3319("B", 0.1, 0.6, 1e18, output_unit = "F")
  expect_equal(round(test1, 2), 33.87)
})

test_that("NP-3319 식 (5-3), (5-5)의 CF가 표 7-1a, 7-1b와 일치한다", {
  cf <- NP3319(c("P", "W"), 0.10, 0.60, output = "CF")
  expect_equal(round(cf), c(36, 68))
  expect_equal(round(cf, 2), c(35.86, 68.08))
})

test_that("CF와 TTS만 화씨 온도 차이로 변환한다", {
  for (item in c("CF", "TTS", "FF")) {
    deg_c <- NP3319(c("P", "W"), 0.1, 0.6, 1e18, output = item)
    deg_f <- fNP3319(c("P", "W"), 0.1, 0.6, 1e18, output = item)
    expect_equal(deg_f, if (item == "FF") deg_c else deg_c * 9 / 5)
  }
})

test_that("FF 계산", {
  test1 <- fNP3319("B", 0.1, 0.6, 1e19, output = "FF")
  expect_equal(round(test1, 2), c(1))
})

test_that("보조함수 fNP3319 TTS 계산", {
  test1 <- fNP3319("B", 0.1, 0.6, 0, output = "FF")
  expect_equal(round(test1, 2), c(0))
})

## 벡터 테스트
test_that("모재와 용접재의 기본 TTS 단위는 섭씨다", {
  test1 <- NP3319(c("B", "W"), 0.1, 0.6, 1e18)
  y <- c(18.82, 22.31)
  expect_equal(round(test1, 2), y)
})

test_that("모재와 용접재의 CF를 화씨로 계산한다", {
  test1 <- fNP3319(c("B", "W"), 0.1, 0.6, 1e19, output = "CF")
  y <- c(64.54, 122.55)
  expect_equal(round(test1, 2), y)
})

test_that("조사량별 용접재 TTS를 화씨로 계산한다", {
  test1 <- fNP3319("W", 0.1, 0.6, c(0, 1e18, 1e19), output = "TTS")
  y <- c(0, 40.15, 122.53)
  expect_equal(round(test1, 2), y)
})

test_that("제품 형태와 조사량이 다른 벡터의 TTS를 섭씨로 계산한다", {
  test1 <- NP3319(c("B", "W", "W"), 0.1, 0.6, c(1e18, 1e18, 1e19))
  y <- c(18.82, 22.31, 68.07)
  expect_equal(round(test1, 2), y)
})

test_that("Odette_1984는 NP3319와 동일하고 용접재는 Randall 식과 일치한다", {
  expect_identical(Odette_1984, NP3319)
  expect_identical(Odette_1984, NP3319_1984)
  f <- c(0, 0.1, 1, 6, 8.84) * 1e19
  for (item in c("CF", "FF", "TTS")) {
    for (unit in c("Celsius", "Fahrenheit")) {
      expect_equal(
        Odette_1984("W", 0.36, 0.78, f, item, unit),
        Randall_1986_Odette("W", 0.36, 0.78, f, item, unit)
      )
    }
  }
})
