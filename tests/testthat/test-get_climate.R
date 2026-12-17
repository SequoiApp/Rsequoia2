test_that("get_climate() reads and filters climate data", {

  raster_path <- tempfile(fileext = ".tif")
  on.exit(unlink(raster_path), add = TRUE)

  climate_raster <- terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = 0,
    xmax = 30,
    ymin = 0,
    ymax = 30,
    crs = "EPSG:2154"
  )

  terra::values(climate_raster) <- 1:9

  terra::writeRaster(
    climate_raster,
    raster_path,
    overwrite = TRUE
  )

  x <- sf::st_as_sf(
    data.frame(id = 1),
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(0, 0),
        c(20, 0),
        c(20, 20),
        c(0, 20),
        c(0, 0)
      ))),
      crs = 2154
    )
  )

  tracker <- new.env(parent = emptyenv())
  tracker$called <- FALSE

  testthat::local_mocked_bindings(
    download_climate = function(
    cache = NULL,
    overwrite = FALSE,
    verbose = TRUE
    ) {
      tracker$called <- TRUE
      raster_path
    }
  )

  out <- get_climate(
    x = x,
    buffer = 0,
    verbose = FALSE
  )

  expect_true(tracker$called)
  expect_s3_class(out, "sf")
  expect_true(all(c("code", "label", "hex_color") %in% names(out)))
  expect_true(nrow(out) > 0)
  expect_true(all(out$code %in% 1:9))
  expect_true(all(!is.na(out$label)))
  expect_true(all(!is.na(out$hex_color)))

  expect_equal(
    unique(out$label[out$code == 4]),
    "Climat oc\u00E9anique alt\u00E9r\u00E9"
  )

  expect_equal(
    unique(out$label[out$code == 8]),
    "Climat m\u00E9diterran\u00E9en"
  )

  bbox <- sf::st_bbox(out)

  expect_true(bbox["xmin"] >= 0)
  expect_true(bbox["ymin"] >= 0)
  expect_true(bbox["xmax"] <= 20)
  expect_true(bbox["ymax"] <= 20)
})

test_that("get_climate() forwards download arguments", {

  raster_path <- tempfile(fileext = ".tif")
  on.exit(unlink(raster_path), add = TRUE)

  climate_raster <- terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = 0,
    xmax = 30,
    ymin = 0,
    ymax = 30,
    crs = "EPSG:2154"
  )

  terra::values(climate_raster) <- 1:9

  terra::writeRaster(
    climate_raster,
    raster_path,
    overwrite = TRUE
  )

  x <- sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(0, 0),
      c(20, 0),
      c(20, 20),
      c(0, 20),
      c(0, 0)
    ))),
    crs = 2154
  )

  tracker <- new.env(parent = emptyenv())

  testthat::local_mocked_bindings(
    download_climate = function(
    cache = NULL,
    overwrite = FALSE,
    verbose = TRUE
    ) {
      tracker$cache <- cache
      tracker$overwrite <- overwrite
      tracker$verbose <- verbose
      raster_path
    }
  )

  get_climate(
    x = x,
    buffer = 0,
    cache = "custom_cache",
    overwrite = TRUE,
    verbose = FALSE
  )

  expect_identical(tracker$cache, "custom_cache")
  expect_true(tracker$overwrite)
  expect_false(tracker$verbose)
})

test_that("get_climate() requires positive buffer for points and lines", {

  x <- sf::st_sfc(
    sf::st_point(c(10, 10)),
    crs = 2154
  )

  expect_error(
    get_climate(
      x = x,
      buffer = 0,
      verbose = FALSE
    ),
    "buffer.*positive"
  )
})

test_that("get_climate() errors when raster has several layers", {

  raster_path <- tempfile(fileext = ".tif")
  on.exit(unlink(raster_path), add = TRUE)

  r <- terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = 0,
    xmax = 30,
    ymin = 0,
    ymax = 30,
    crs = "EPSG:2154"
  )

  terra::values(r) <- 1:9

  terra::writeRaster(
    c(r, r),
    raster_path,
    overwrite = TRUE
  )

  x <- sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(0, 0),
      c(20, 0),
      c(20, 20),
      c(0, 20),
      c(0, 0)
    ))),
    crs = 2154
  )

  testthat::local_mocked_bindings(
    download_climate = function(...) raster_path
  )

  expect_error(
    get_climate(
      x = x,
      buffer = 0,
      verbose = FALSE
    ),
    "exactly one layer"
  )
})

test_that("get_climate() errors when raster does not overlap x", {

  raster_path <- tempfile(fileext = ".tif")
  on.exit(unlink(raster_path), add = TRUE)

  r <- terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = 1000,
    xmax = 1030,
    ymin = 1000,
    ymax = 1030,
    crs = "EPSG:2154"
  )

  terra::values(r) <- 1:9

  terra::writeRaster(
    r,
    raster_path,
    overwrite = TRUE
  )

  x <- sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(0, 0),
      c(20, 0),
      c(20, 20),
      c(0, 20),
      c(0, 0)
    ))),
    crs = 2154
  )

  testthat::local_mocked_bindings(
    download_climate = function(...) raster_path
  )

  expect_error(
    get_climate(
      x = x,
      buffer = 0,
      verbose = FALSE
    ),
    "does not overlap"
  )
})

test_that("get_climate() propagates download errors", {

  x <- sf::st_sfc(
    sf::st_polygon(list(rbind(
      c(0, 0),
      c(20, 0),
      c(20, 20),
      c(0, 20),
      c(0, 0)
    ))),
    crs = 2154
  )

  testthat::local_mocked_bindings(
    download_climate = function(...) {
      cli::cli_abort("Download failed.")
    }
  )

  expect_error(
    get_climate(
      x = x,
      verbose = FALSE
    ),
    "Download failed"
  )
})
