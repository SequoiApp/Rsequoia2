test_that("get_pedology_pdf() validates id_ucs", {

  expect_error(get_pedology_pdf(NULL), "must be a non-empty vector")
  expect_error(get_pedology_pdf(character(0)),"must be a non-empty vector")

})


test_that("get_pedology_pdf() downloads files", {

  cache <- file.path(tempdir(), "pedology_pdf")
  dir.create(cache, showWarnings = FALSE)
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
            'HTTP/2 200\r\n',
            'content-disposition: attachment; filename="no_ucs_',
            id,
            '.pdf"\r\n'
          )
        )
      )
    },
    .package = "curl"
  )

  tokens <- c("A", "B")

  paths <- get_pedology_pdf(
    tokens,
    dirname = cache,
    verbose = FALSE
  )

  expect_length(paths, 2)
  expect_true(all(file.exists(paths)))
  expect_named(paths, c("no_ucs_6078", "no_ucs_6079"))
  expect_equal(tracker$called, 2)

})


test_that("get_pedology_pdf() removes duplicate tokens", {

  cache <- file.path(tempdir(), "pedology_pdf")
  dir.create(cache, showWarnings = FALSE)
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

  cache <- file.path(tempdir(), "pedology_pdf")
  dir.create(cache, showWarnings = FALSE)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)

  local_mocked_bindings(
    curl_fetch_disk = function(...) {
      stop("download failed")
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


test_that("get_pedology_pdf() quiet is silent", {

  cache <- file.path(tempdir(), "pedology_pdf")
  dir.create(cache, showWarnings = FALSE)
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

  expect_no_message(
    get_pedology_pdf(
      "A",
      dirname = cache,
      verbose = FALSE
    )
  )

})
