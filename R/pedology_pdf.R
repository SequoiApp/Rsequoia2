#' Download pedology PDF reports from INRA soil maps
#'
#' Downloads pedological PDF documents associated with UCS identifiers
#' from the INRA soil map repository.
#'
#' @param id_ucs `character` used to identify pedology reports.
#'   It can be got by using `get_pedology()$id_ucs`.
#' @param dirname `character`; Output directory for downloaded PDF files.
#' @param verbose `logical`; If `TRUE`, display progress and informational
#'   messages.
#'
#' @return
#' Invisibly returns the normalized path to `out_dir`. Returns
#' `NULL` invisibly if no valid `id_ucs` is found.
#'
#' @details
#' The function needs unique UCS identifiers typically got from the `id_ucs`
#' field of `pedology`, builds download URLs pointing to the INRA
#' soil map repository, and downloads the corresponding PDF documents.
#'
#' Existing files are skipped unless `overwrite = TRUE`. All user
#' feedback is handled via the `cli` package and can be silenced by
#' setting `verbose = FALSE`.
#'
#' @seealso [get_pedology()]
#'
#' @export
get_pedology_pdf <- function(
    id_ucs,
    dirname,
    verbose = TRUE
) {

  id_ucs <- unique(id_ucs)

  if (!length(id_ucs)) {
    cli::cli_abort("{.arg id_ucs} must be a non-empty vector.")
  }

  if (anyNA(id_ucs)) {
    cli::cli_abort("{.arg id_ucs} must not contain NA values.")
  }

  dir.create(dirname, recursive = TRUE, showWarnings = FALSE)

  base_url <- "https://data.geopf.fr/annexes/ressources/INRA_carte_des_sols/INRA"

  paths <- c()
  for (id in id_ucs) {

    filename <- sprintf("id_ucs_%s.pdf", id)

    url <- file.path(base_url, filename)
    filepath <- file.path(dirname, filename)

    tryCatch(
      {
        curl::curl_download(url, filepath, quiet = TRUE)
        paths <- c(paths, setNames(filepath, tools::file_path_sans_ext(filename)))
        if (verbose){
          cli::cli_alert("{.file {filename}} saved")
        }
      },
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning("Failed to download {.file {filename}}")
        }
      }
    )
  }

  return(invisible(paths))
}


#' Parse a pedological PDF report
#'
#' Extracts and parses soil unit descriptions (UTS) from an INRAE pedological
#' PDF report.
#'
#' @param pdf A `character` string specifying the path to a pedological PDF file.
#'
#' @return A `data.frame` with one row per UTS. Columns include:
#' \describe{
#'   \item{no_uts}{UTS identifier.}
#'   \item{pourcnt}{Percentage of the UCS occupied by the UTS.}
#'   \item{nom_uts}{UTS name.}
#'   \item{description_sol}{Soil description.}
#'   \item{materiau_parental}{Parent material.}
#'   \item{type_sol}{Soil type extracted from the soil description.}
#' }
#'
#' @details
#' Extracts UTS information and surface percentages from the PDF text.
#' Missing percentages are replaced with `1`. Text fields are cleaned
#' and normalized.
#'
#' @keywords internal
.parse_pedolopgy_pdf <- function(
    pdf
) {

  # --- Extract text ---
  txt <- pdftools::pdf_text(pdf)
  txt <- paste(txt, collapse = "\n")

  # --- Extract graph labels ---
  pattern <- "n\u00B0\\s*(\\d+)\\s*\\(\\s*(\\d+(?:[,.]\\d+)?)\\s*%\\s*\\)"

  labels <- regmatches(
    txt,
    gregexpr(pattern, txt, perl = TRUE)
  )[[1]]

  matches <- regmatches(
    labels,
    gregexpr(
      "\\d+|\\d+(?:[,.]\\d+)?",
      labels,
      perl = TRUE
    )
  )

  percentages <- data.frame(
    no_uts = as.integer(vapply(matches, `[`, character(1), 1)),
    pourcnt = as.numeric(
      sub(",", ".", vapply(matches, `[`, character(1), 2), fixed = TRUE)
    )
  )

  # Keep the first occurrence of each UTS number
  percentages <- percentages[
    !duplicated(percentages$no_uts),
    ,
    drop = FALSE
  ]

  # Sort by decreasing percentage
  percentages <- percentages[
    order(percentages$pourcnt, decreasing = TRUE),
    ,
    drop = FALSE
  ]

  # --- Remove unwanted sentences ---
  # graph labels
  txt <- gsub(
    pattern,
    " ",
    txt,
    perl = TRUE
  )

  # headers and footers
  txt <- gsub(
    "Pourcentages de surface des UTS dans l'UCS",
    " ",
    txt,
    fixed = TRUE
  )

  txt <- gsub(
    "Cliquez-ici pour acc\u00E9der \u00E0 la carte sur le G\u00E9oportail",
    " ",
    txt,
    fixed = TRUE
  )

  # --- Extract UTS blocks ---
  pattern <- "(?s)\u2022\\s*UTS\\s+n\u00B0\\s*\\d+\\s*:.*?(?=\u2022\\s*UTS\\s+n\u00B0|$)"

  blocks <- regmatches(
    txt,
    gregexpr(pattern, txt, perl = TRUE)
  )[[1]]

  # Remove study information
  idx <- regexpr("Informations sur l", blocks, fixed = TRUE)

  blocks <- vapply(
    seq_along(blocks),
    function(i) {
      if (idx[i] > 0) {
        substr(blocks[i], 1, idx[i] - 1)
      } else {
        blocks[i]
      }
    },
    character(1)
  )

  # --- Helpers for extraction ---
  clean_block <- function(x) {

    # Remove hyphenation across lines
    x <- gsub(
      "-[ \t]*\r?\n[ \t]*",
      "",
      x,
      perl = TRUE
    )

    # Remove headers and footers
    x <- gsub(
      "Pourcentages de surface des UTS dans l'UCS|Cliquez-ici pour acc\u00E9der \u00E0 la carte sur le G\u00E9oportail",
      " ",
      x,
      perl = TRUE
    )

    # Replace line breaks with spaces
    x <- gsub("[\r\n]+", " ", x)

    # Normalize spaces
    x <- gsub("[ \t]+", " ", x)

    trimws(x)
  }

  extract_field <- function(x, pattern) {

    match <- regexec(pattern, x, perl = TRUE)
    value <- regmatches(x, match)[[1]]

    if (length(value) < 2) {
      return(NA_character_)
    }

    trimws(value[2])
  }

  # --- Extract UTS information ---
  uts <- lapply(blocks, function(block) {

    block <- clean_block(block)

    numero <- extract_field(
      block,
      "\u2022 UTS n\u00B0\\s*(\\d+)"
    )

    nom <- extract_field(
      block,
      "\u2022 UTS n\u00B0\\s*\\d+\\s*:\\s*(.*?)\\s*- Type de sol :"
    )

    desc_sol <- extract_field(
      block,
      "- Type de sol :\\s*(.*?)\\s*- Mat\u00E9riau parental :"
    )

    materiau <- extract_field(
      block,
      "- Mat\u00E9riau parental :\\s*(.*)"
    )

    data.frame(
      no_uts = as.integer(numero),
      nom_uts = nom,
      description_sol = desc_sol,
      materiau_parental = materiau
    )
  })

  # --- Combine and associate percentages ---
  res <- if (length(uts) > 0) {
    do.call(rbind, uts)
  } else {
    data.frame(
      no_uts = integer(),
      nom_uts = character(),
      description_sol = character(),
      materiau_parental = character()
    )
  }

  # --- Match percentages by UTS number ---

  idx <- rep(NA_integer_, nrow(res))
  used <- logical(nrow(percentages))

  # First pass: match unique UTS numbers
  for (i in seq_len(nrow(res))) {

    j <- match(res$no_uts[i], percentages$no_uts[!used])

    if (!is.na(j)) {
      j <- which(!used)[j]
      idx[i] <- j
      used[j] <- TRUE
    }
  }

  # Second pass: assign remaining percentages to unmatched rows
  unmatched <- which(is.na(idx))
  remaining <- which(!used)

  n <- min(length(unmatched), length(remaining))

  if (n > 0) {

    unmatched <- unmatched[seq_len(n)]
    remaining <- remaining[seq_len(n)]

    idx[unmatched] <- remaining

    # Update UTS numbers
    res$no_uts[unmatched] <- percentages$no_uts[remaining]
  }

  # Assign percentages
  res$pourcnt <- percentages$pourcnt[idx]

  # Replace missing percentages with 1
  res$pourcnt[is.na(res$pourcnt)] <- 1

  # Reorder columns
  res <- res[
    c(
      "no_uts",
      "pourcnt",
      "nom_uts",
      "description_sol",
      "materiau_parental"
    )
  ]

  # --- Extract soil types ---
  word <- paste0(
    "[A-Z\\x{00C0}\\x{00C2}\\x{00C4}\\x{00C7}",
    "\\x{00C8}\\x{00C9}\\x{00CA}\\x{00CB}",
    "\\x{00CE}\\x{00CF}\\x{00D4}\\x{00D6}",
    "\\x{00D9}\\x{00DB}\\x{00DC}]{4,}"
  )

  pattern <- paste0(
    "^", word,
    "(?:\\s+", word, ")*(?:\\s+-\\s+", word,
    "(?:\\s+", word, ")*)?"
  )

  res$type_sol <- vapply(
    res$description_sol,
    function(x) {

      if (is.na(x)) {
        return(NA_character_)
      }

      match <- regmatches(
        x,
        regexpr(pattern, x, perl = TRUE)
      )

      if (length(match) == 0) NA_character_ else match
    },
    character(1)
  )

  # Normalize soil type capitalization
  idx <- !is.na(res$type_sol)

  res$type_sol[idx] <- paste0(
    toupper(substr(tolower(res$type_sol[idx]), 1, 1)),
    substr(
      tolower(res$type_sol[idx]),
      2,
      nchar(res$type_sol[idx])
    )
  )

  # Normalize soil description capitalization
  idx <- !is.na(res$description_sol)

  res$description_sol[idx] <- paste0(
    toupper(substr(res$description_sol[idx], 1, 1)),
    substr(
      res$description_sol[idx],
      2,
      nchar(res$description_sol[idx])
    )
  )

  return(res)
}

#' Parse pedological PDF reports
#'
#' `parse_pedolopgy_pdf()` extracts and parses soil unit descriptions (UTS)
#' from pedological PDF reports downloaded from the INRAE soil map repository.
#'
#' The function processes one or more PDF files, extracts their UCS identifiers
#' from their filenames, and combines the extracted UTS information into a
#' single data frame.
#'
#' @param pdf A `character` vector of paths to pedological PDF files.
#'   Filenames must follow the `id_ucs_<id>.pdf` naming convention.
#'
#' @return A `data.frame` with one row per UTS. Columns include:
#' \describe{
#'   \item{id_ucs}{Integer UCS identifier.}
#'   \item{no_uts}{Integer UTS identifier.}
#'   \item{pourcnt}{Numeric percentage of the UCS occupied by the UTS.}
#'   \item{nom_uts}{UTS name.}
#'   \item{description_sol}{Soil description.}
#'   \item{type_sol}{Soil type.}
#'   \item{materiau_parental}{Parent material.}
#' }
#'
#' @details
#' Each PDF is parsed independently. The UCS identifier is extracted
#' from the PDF filename and added to the corresponding UTS records.
#'
#' Results from all PDF files are combined into a single data frame.
#' An empty data frame with the expected columns is returned if no PDF
#' files are provided.
#'
#' @seealso [get_pedology()], [download_pedology_pdf()]
#'
#' @export
parse_pedolopgy_pdf <- function(
    pdf
) {

  # --- Extract UTS from each PDF file ---
  res <- lapply(seq_along(pdf), function(i) {

    # Extract UCS identifier
    ucs <- sub(
      "^id_ucs_(\\d+)\\.pdf$",
      "\\1",
      basename(pdf[i]),
      ignore.case = TRUE
    )

    # Extract UTS
    uts <- .parse_pedolopgy_pdf(pdf[i])

    # Add UCS identifier
    uts$id_ucs <- as.integer(ucs)

    uts
  })

  # --- Combine results ---
  if (length(res) == 0) {
    return(data.frame(
      id_ucs = integer(),
      no_uts = integer(),
      pourcnt = numeric(),
      nom_uts = character(),
      description_sol = character(),
      type_sol = character(),
      materiau_parental = character()
    ))
  }

  res <- do.call(rbind, res)

  # Reorder columns
  res <- res[
    c(
      "id_ucs",
      "no_uts",
      "pourcnt",
      "nom_uts",
      "description_sol",
      "type_sol",
      "materiau_parental"
    )
  ]

  rownames(res) <- NULL

  return(res)
}

#' Summarize pedological data from PDF reports
#'
#' Combines pedological information extracted from INRA PDF reports with
#' intersected cadastral parcel areas to estimate the surface occupied
#' by each soil unit (UTS).
#'
#' @param pedology An `sf` object containing UCS geometries and identifiers.
#' @param pdf A `character` vector of paths to pedological PDF files.
#' @param parca An `sf` object containing cadastral parcels.
#'
#' @return A data frame containing one row per UTS, including UCS identifiers,
#'   soil descriptions, surface percentages, and calculated surfaces
#'   in hectares.
#'
#' @details
#' Intersects UCS geometries with cadastral parcels to calculate corrected
#' areas, then combines these areas with UTS information extracted from
#' the PDF reports. The surface occupied by each UTS is calculated by
#' applying its percentage to the corrected UCS area.
#'
#' @seealso [get_pedology()], [parse_pedolopgy_pdf()]
#'
#' @export
summarize_pedolopgy_pdf <- function(
    pedology,
    pdf,
    parca
){

  # --- Fields names ---
  idu <- seq_field("idu")$name
  cad_area <- seq_field("cad_area")$name
  gis_area <- seq_field("gis_area")$name
  cor_area <- seq_field("cor_area")$name

  # --- Intersection ---
  intersected_pedology <- pedology |>
    sf::st_intersection(parca[, c(idu, cad_area)]) |>
    quiet() |>
    ua_generate_area(
      verbose = FALSE
    ) |>
    sf::st_drop_geometry()

  keeped_cols <- names(pedology)[-c(1, ncol(pedology))]

  ucs <- aggregate(
    SURF_COR ~ .,
    data = intersected_pedology[, c(keeped_cols, cor_area)],
    FUN = sum
  )

  # --- UTS ---
  uts <- parse_pedolopgy_pdf(
    pdf = pdf
  ) |> unique()

  # --- Merge ---
  result <- uts |>
    merge(
      ucs[, c("id_ucs", "no_ucs", cor_area)],
      by = "id_ucs"
    )

  result[[cor_area]]<- result[[cor_area]] * (result$pourcnt / 100)

  return(result)
}

