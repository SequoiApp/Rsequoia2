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

  # --- Extract UTS section ---
  txt <- sub(
    "(?s).*?INFORMATIONS RELATIVES AUX UNITES TYPOLOGIQUES DE SOL \\(UTS\\)\\s*",
    "",
    txt,
    perl = TRUE
  )

  # --- Remove headers ---
  txt <- gsub(
    "(?m)^\\s*Programme IGCS\\s*\\n\\s*Inventaire, Gestion et conservation des sols\\s*",
    "",
    txt,
    perl = TRUE
  )

  # --- Remove footers ---
  txt <- gsub(
    "(?m)^\\s*Info&Sols et partenaires IGCS.*$",
    "",
    txt,
    perl = TRUE
  )

  # --- Extract UTS blocks ---
  pattern <- paste0(
    "(?s)UTS n\u00B0\\s*\\d+\\s*\\(\\s*\\d+\\s*%\\s*\\)",
    "\\s*:.*?",
    "(?=UTS n\u00B0\\s*\\d+\\s*\\(|$)"
  )

  blocks <- regmatches(
    txt,
    gregexpr(pattern, txt, perl = TRUE)
  )[[1]]

  # --- Helpers for extraction ---
  clean_block <- function(x) {

    # Remove hyphenation across lines
    x <- gsub(
      "-[ \t]*\r?\n[ \t]*",
      "",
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
      "^UTS n\u00B0\\s*(\\d+)"
    )

    pourcnt <- extract_field(
      block,
      "^UTS n\u00B0\\s*\\d+\\s*\\(\\s*(\\d+)\\s*%"
    )

    nom <- extract_field(
      block,
      "^UTS n\u00B0\\s*\\d+\\s*\\(\\s*\\d+\\s*%\\s*\\)\\s*:\\s*(.*?)\\s*- Type de sol :"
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
      pourcnt = as.numeric(pourcnt),
      nom_uts = nom,
      description_sol = desc_sol,
      materiau_parental = materiau
    )
  })

  # --- Combine results ---
  res <- if (length(uts) > 0) {
    do.call(rbind, uts)
  } else {
    data.frame(
      no_uts = integer(),
      pourcnt = numeric(),
      nom_uts = character(),
      description_sol = character(),
      materiau_parental = character()
    )
  }

  # --- Extract soil types ---
  word <- paste0(
    "[A-Z\u00C0\u00C2\u00C4\u00C7",
    "\u00C8\u00C9\u00CA\u00CB",
    "\u00CE\u00CF\u00D4\u00D6",
    "\u00D9\u00DB\u00DC]{4,}"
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

  # Normalize parent material capitalization
  idx <- !is.na(res$materiau_parental)

  res$materiau_parental[idx] <- paste0(
    toupper(substr(tolower(res$materiau_parental[idx]), 1, 1)),
    substr(
      tolower(res$materiau_parental[idx]),
      2,
      nchar(res$materiau_parental[idx])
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
#'   Filenames must follow the `no_ucs_<id>.pdf` naming convention.
#'
#' @return A `data.frame` with one row per UTS and the following columns:
#' \describe{
#'   \item{no_ucs}{Integer UCS identifier extracted from the PDF filename.}
#'   \item{no_uts}{Integer UTS identifier.}
#'   \item{pourcnt}{Numeric percentage of the UCS occupied by the UTS.}
#'   \item{nom_uts}{UTS name.}
#'   \item{description_sol}{Soil description.}
#'   \item{type_sol}{Normalized soil type.}
#'   \item{materiau_parental}{Normalized parent material.}
#' }
#'
#' @details
#' Each PDF is parsed independently. The UCS identifier is extracted from the
#' PDF filename and added to the corresponding UTS records.
#'
#' Results from all PDF files are combined into a single data frame,
#' with columns returned in a consistent order.
#' An empty data frame with the expected columns and types is returned
#' if no PDF files are provided.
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
      "^no_ucs_(\\d+)\\.pdf$",
      "\\1",
      basename(pdf[i]),
      ignore.case = TRUE
    )

    # Extract UTS
    uts <- .parse_pedolopgy_pdf(pdf[i])

    # Add UCS identifier
    uts$no_ucs <- as.integer(ucs)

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
      "no_ucs",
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
      ucs[, c("no_ucs", cor_area)],
      by = "no_ucs"
    )

  result[[cor_area]]<- result[[cor_area]] * (result$pourcnt / 100)

  return(result)
}
