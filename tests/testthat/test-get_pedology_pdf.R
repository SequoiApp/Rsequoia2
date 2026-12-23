test_that("get_pedology_pdf() validates token_ucs", {

  cache <- tempfile()
  dir.create(cache)

  expect_error(
    get_pedology_pdf(NULL, dirname = cache),
    "must contain at least one token"
  )

  expect_error(
    get_pedology_pdf(character(0), dirname = cache),
    "must contain at least one token"
  )

  unlink(cache, recursive = TRUE)

})


test_that("get_pedology_pdf() downloads files", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  tracker <- list(called = 0)

  local_mocked_bindings(
    curl_fetch_disk = function(url, path, handle) {

      tracker$called <<- tracker$called + 1

      id <- if (grepl("/A$", url)) "6078" else "6079"

      file.create(path)

      list(
        status_code = 200,
        headers = charToRaw(
          paste0(
            "HTTP/2 200\r\n",
            'content-disposition: attachment; filename="no_ucs_',
            id,
            '.pdf"\r\n'
          )
        )
      )
    },
    .package = "curl"
  )

  result <- withVisible(
    get_pedology_pdf(
      c("A", "B"),
      dirname = cache,
      verbose = FALSE
    )
  )

  paths <- result$value

  expect_false(result$visible)
  expect_length(paths, 2)
  expect_true(all(file.exists(paths)))
  expect_named(paths, c("no_ucs_6078.pdf", "no_ucs_6079.pdf"))
  expect_equal(tracker$called, 2)

})


test_that("get_pedology_pdf() removes duplicate tokens", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  tracker <- list(called = 0)

  local_mocked_bindings(
    curl_fetch_disk = function(url, path, handle) {

      tracker$called <<- tracker$called + 1

      file.create(path)

      list(
        status_code = 200,
        headers = charToRaw(
          'HTTP/2 200\r\ncontent-disposition: attachment; filename="no_ucs_6078.pdf"\r\n'
        )
      )
    },
    .package = "curl"
  )

  paths <- get_pedology_pdf(
    c("A", "A"),
    dirname = cache,
    verbose = FALSE
  )

  expect_length(paths, 1)
  expect_equal(tracker$called, 1)

})


test_that("get_pedology_pdf() handles download errors", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  local_mocked_bindings(
    curl_fetch_disk = function(...) {
      stop("download failed")
    },
    .package = "curl"
  )

  expect_silent(
    paths <- get_pedology_pdf(
      "A",
      dirname = cache,
      verbose = FALSE
    )
  )

  expect_length(paths, 0)

})


test_that("get_pedology_pdf() handles missing Content-Disposition", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  local_mocked_bindings(
    curl_fetch_disk = function(url, path, handle) {

      file.create(path)

      list(
        status_code = 200,
        headers = charToRaw("HTTP/2 200\r\n")
      )
    },
    .package = "curl"
  )

  expect_silent(
    paths <- get_pedology_pdf(
      "A",
      dirname = cache,
      verbose = FALSE
    )
  )

  expect_length(paths, 0)
  expect_length(list.files(cache), 0)

})


test_that("get_pedology_pdf() keeps existing files", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  filepath <- file.path(cache, "no_ucs_6078.pdf")
  writeLines("existing file", filepath)

  local_mocked_bindings(
    curl_fetch_disk = function(url, path, handle) {

      file.create(path)

      list(
        status_code = 200,
        headers = charToRaw(
          'HTTP/2 200\r\ncontent-disposition: attachment; filename="no_ucs_6078.pdf"\r\n'
        )
      )
    },
    .package = "curl"
  )

  paths <- get_pedology_pdf(
    "A",
    dirname = cache,
    verbose = FALSE
  )

  expect_length(paths, 1)
  expect_identical(unname(paths), filepath)
  expect_named(paths, "no_ucs_6078.pdf")
  expect_identical(readLines(filepath), "existing file")

})


test_that("get_pedology_pdf() is silent when verbose is FALSE", {

  cache <- tempfile()
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  local_mocked_bindings(
    curl_fetch_disk = function(url, path, handle) {

      file.create(path)

      list(
        status_code = 200,
        headers = charToRaw(
          'HTTP/2 200\r\ncontent-disposition: attachment; filename="no_ucs_6078.pdf"\r\n'
        )
      )
    },
    .package = "curl"
  )

  expect_silent(
    get_pedology_pdf(
      "A",
      dirname = cache,
      verbose = FALSE
    )
  )

})
