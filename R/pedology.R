#' Retrieve pedology polygon features around an area
#'
#' Retrieves pedological polygon features from the INRAE soil map
#' intersecting an area of interest and computes surface attributes.
#'
#' @param x An `sf` object defining the input area of interest.
#'
#' @return An `sf` object containing pedology polygon features
#' intersecting the input geometry, with additional surface fields.
#'
#' @details
#' The function retrieves pedology polygon features from the
#' `INRAE_CARTE-SOLS:sols_dominants_france_metropolitaine` layer intersecting
#' the input geometry `x`.
#' The resulting geometries are intersected with `x`, cast to polygons,
#' and surface attributes are computed using `ua_generate_area()`.
#'
#' @seealso [ua_generate_area()]
#'
#' @export
get_pedology <- function(x) {

  if (!inherits(x, c("sf", "sfc"))) {
    cli::cli_abort(
      "{.arg x} must be of class {.cls sf} or {.cls sfc}."
    )
  }

  crs <- 2154
  x <- sf::st_transform(x, crs)

  # retrieve toponymic point
  pedology <- happign::get_wfs(
    x,
    "INRAE_CARTE-SOLS:sols_dominants_france_metropolitaine",
    predicate = happign::intersects(),
    verbose = FALSE)

  if (!nrow(pedology)) {
    return(NULL)
  }

  pedology <- sf::st_transform(pedology, crs)

  return(invisible(pedology))
}


#' Download pedology PDF reports from GISSOL
#'
#' Downloads pedological PDF documents associated with UCS identifiers
#' from the GISSOL repository using their download tokens.
#'
#' @param token_ucs `character`; Unique download tokens associated with
#'   UCS identifiers. Tokens can be obtained from `get_pedology()`.
#' @param dirname `character`; Output directory for downloaded PDF files.
#' @param verbose `logical`; If `TRUE`, display progress and informational
#'   messages.
#'
#' @return
#' Invisibly returns a named character vector containing the paths to
#' retrieved PDF files, named after their filenames (including extensions).
#' Returns an empty character vector if no files are retrieved.
#'
#' @details
#' The function constructs download URLs by appending each token to the
#' GISSOL download endpoint (`https://downloads.gissol.fr/d/`).
#'
#' The filename is extracted from the HTTP `Content-Disposition` header
#' returned by the server. Downloaded files are saved in `dirname` using
#' their original filenames.
#'
#' Existing files with matching names are kept and are not overwritten.
#' Failed downloads and missing filename information generate warnings
#' without interrupting the remaining downloads.
#'
#' All user feedback is handled via the `cli` package and can be silenced
#' by setting `verbose = FALSE`.
#'
#' @seealso [get_pedology()]
#'
#' @export
get_pedology_pdf <- function(
    token_ucs,
    dirname,
    verbose = TRUE
){

  # --- Validate arguments ---
  token_ucs <- unique(token_ucs)
  token_ucs <- token_ucs[!is.na(token_ucs)]

  if (!length(token_ucs)) {
    cli::cli_abort("{.arg token_ucs} must contain at least one token")
  }

  # --- Setup ---
  dir.create(dirname, recursive = TRUE, showWarnings = FALSE)

  base_url <- "https://downloads.gissol.fr/d/"

  paths <- character()

  # --- Download and save PDF ---
  for (token in token_ucs) {

    url <- paste0(base_url, token)

    tmpfile <- tempfile(tmpdir = dirname, fileext = ".pdf")

    # Download
    response <- tryCatch(
      curl::curl_fetch_disk(
        url,
        tmpfile,
        handle = curl::new_handle(
          followlocation = TRUE,
          failonerror = TRUE
        )
      ),
      error = function(e) NULL
    )

    if (is.null(response)) {
      if (verbose) {
        cli::cli_alert_warning(
          "Download failed for UCS token {.val {token}}"
        )
      }
      next
    }

    # Extract filename from response headers
    headers <- curl::parse_headers_list(response$headers)
    content_disposition <- headers[["content-disposition"]]

    if (is.null(content_disposition)) {
      unlink(tmpfile)
      if (verbose) {
        cli::cli_alert_warning(
          "Missing Content-Disposition header for UCS token {.val {token}}"
        )
      }
      next
    }

    filename <- sub('.*filename="([^"]+)".*', "\\1", content_disposition)
    filepath <- file.path(dirname, filename)

    # Keep existing files
    if (file.exists(filepath)) {
      unlink(tmpfile)
      paths <- c(paths, filepath)
      next
    }

    if (!file.rename(tmpfile, filepath)) {
      unlink(tmpfile)

      if (verbose) {
        cli::cli_alert_warning(
          "Could not save PDF {.file {filename}}."
        )
      }

      next
    }

    paths <- c(paths, filepath)

    if (verbose) {
      cli::cli_alert("{.file {filename}} saved")
    }

  }

  names(paths) <- basename(paths)

  return(invisible(paths))
}

#' Clip pedology data to an area
#'
#' @param pedology `sf`; Raw pedology data.
#' @param x `sf` or `sfc`; Area used to clip pedology data.
#'
#' @return An `sf` polygon layer, or `NULL` if there is no intersection.
#'
#' @keywords internal
#' @noRd
.pedology_transformer <- function(pedology, x) {

  if (is.null(pedology) || !nrow(pedology)) {
    return(NULL)
  }

  pedology <- suppressWarnings(
    pedology |>
      sf::st_transform(sf::st_crs(x)) |>
      sf::st_intersection(x |> sf::st_geometry() |> sf::st_union()) |>
      sf::st_collection_extract("POLYGON") |>
      sf::st_cast("MULTIPOLYGON") |>
      sf::st_cast("POLYGON")
  )

  if (!nrow(pedology)) {
    return(NULL)
  }

  pedology
}

#' Fetch pedology data
#'
#'
#' @param x `sf` or `sfc`; Area of interest.
#' @param dirname `character`; Output directory.
#' @param id Optional Sequoia project identifier.
#' @param verbose `logical`; If `TRUE`, display messages.
#' @param overwrite `logical`; If `TRUE`, overwrite existing files.
#'
#' @return Invisibly returns the written pedology layer path, or `NULL`.
#'
#' @keywords internal
#' @noRd
.pedology_fetcher <- function(
    x,
    dirname,
    id = NULL,
    verbose = TRUE,
    overwrite = FALSE
) {

  if (verbose) {
    cli::cli_h1("PEDOLOGY")
    cli::cli_progress_message("Downloading pedology layer...", clear = TRUE)
  }

  pedology <- get_pedology(x)
  pedology <- .pedology_transformer(pedology, x)

  if (is.null(pedology)) {
    if (verbose) {
      cli::cli_alert_info("No pedology layer found.")
    }
    return(invisible(NULL))
  }

  if (!is.null(id)) {
    identifier <- seq_field("identifier")$name
    pedology[[identifier]] <- id
  }

  path <- seq_write(
    pedology,
    key = "v.sol.pedo.poly",
    dirname = dirname,
    id = id,
    verbose = verbose,
    overwrite = overwrite
  )

  if (!"token_ucs" %in% names(pedology)){
    cli::cli_alert_warning(
      "{.field token_ucs} field missed in {.arg pedology}!"
    )
  } else {
    get_pedology_pdf(
      token_ucs = pedology$token_ucs,
      dirname = dirname(path),
      verbose = verbose
    )
  }

  invisible(path)
}


#' Fetch pedology layer for an area
#'
#' Downloads pedology data for `x` and writes the resulting layer and
#' associated PDF reports to `dirname`.
#'
#' @inheritParams get_pedology
#' @param dirname `character`; Output directory.
#' @param verbose `logical`; If `TRUE`, display messages.
#' @param overwrite `logical`; If `TRUE`, overwrite the vector layer.
#'
#' @return Invisibly returns the written pedology layer path, or `NULL`.
#'
#' @keywords internal
#' @noRd
fetch_pedology <- function(
    x,
    dirname,
    verbose = TRUE,
    overwrite = FALSE) {

  .pedology_fetcher(
    x = x,
    dirname = dirname,
    verbose = verbose,
    overwrite = overwrite
  )
}


#' Generate pedology data for a Sequoia project
#'
#' Retrieves pedology features and associated PDF reports for the project area.
#'
#' @inheritParams seq_write
#'
#' @return Invisibly returns the written pedology layer path, or `NULL`.
#'
#' @seealso [get_pedology()], [get_pedology_pdf()]
#'
#' @export
seq_pedology <- function(
    dirname = ".",
    verbose = TRUE,
    overwrite = FALSE) {

  ctx <- .seq_context(dirname)

  .pedology_fetcher(
    x = ctx$parca,
    dirname = dirname,
    id = ctx$id,
    verbose = verbose,
    overwrite = overwrite
  )
}
