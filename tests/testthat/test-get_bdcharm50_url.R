test_that("get_bdcharm50_url uses fallback when BRGM is unavailable", {

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      stop("Connection failed")
    },
    .package = "curl"
  )

  res <- get_bdcharm50_url(c("08", "59", "75"), verbose = FALSE)

  expected_names <- c(
    "GEO050K_HARM_008.zip",
    "GEO050K_HARM_059_062.zip",
    "GEO050K_HARM_075_077_078_091_092_093_094_095.zip"
  )

  expect_type(res, "character")
  expect_named(res, expected_names)
  expect_length(res, 3)
  expect_true(all(startsWith(
    unname(res),
    "https://data.cquest.org/brgm/bd_charm_50/2019/"
  )))
})


test_that("get_bdcharm50_url uses BRGM when available", {

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(status_code = 200L)
    },
    .package = "curl"
  )

  res <- get_bdcharm50_url(c("08", "59", "75"), verbose = FALSE)

  expected_names <- c(
    "GEO050K_HARM_008.zip",
    "GEO050K_HARM_059_062.zip",
    "GEO050K_HARM_075_077_078_091_092_093_094_095.zip"
  )

  expect_type(res, "character")
  expect_named(res, expected_names)
  expect_length(res, 3)
  expect_true(all(startsWith(
    unname(res),
    "http://infoterre.brgm.fr/telechargements/BDCharm50/"
  )))
})
