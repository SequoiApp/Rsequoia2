#' Parse a French cadastral property record (RP) PDF
#'
#' `parse_rp()` extracts and parses non-built parcels from a French cadastral
#' property record PDF (Releve de Propriete - RP).
#'
#' The function reads the PDF, identifies main parcels and detail rows,
#' computes parcel surfaces, and returns a tidy data frame ready for analysis.
#'
#' @param pdf Path to a cadastral RP PDF file.
#'
#' @return A data frame with one row per parcel (main and detail).
#' Columns include parcel identifiers, land use, surface (in hectares),
#' and administrative codes.
#'
#' @details
#' Only the *non-built* section of the RP is parsed.
#' Image-only (scanned) PDFs are not supported.
#'
#' @examples
#' \dontrun{
#' df <- parse_rp("releve_propriete.pdf")
#' head(df)
#' }
#'
#' @export
parse_rp <- function(pdf){

  txt <- pdftools::pdf_text(pdf) |> paste0(collapse = "\n")

  txt <- enc2utf8(txt)
  txt <- stringi::stri_trans_general(txt, "Latin-ASCII")
  txt <- gsub("[ \t]+", " ", txt)
  txt <- gsub("\r\n|\r", "\n", txt)

  if (nchar(txt) < 500){
    cli::cli_abort("pdf is probably an image (scan): {basename(pdf)}")
  }

  # Extract COG info ----
  dep <- sub(".*departement\\s*:\\s*([0-9]{2}).*", "\\1", txt, ignore.case = T)
  com <- sub(".*commune\\s*:\\s*([0-9]{3}).*", "\\1", txt, ignore.case = T)

  # Simplified RP (portrait layout, no rivoli / suf / revenue columns)
  is_simple <- grepl("Releve de propriete simplifie", txt, ignore.case = TRUE)

  # In the simplified layout the commune code/name is printed on the line
  # above "Commune :", so the standard regex does not catch it
  if (is_simple && !grepl("^[0-9]{3}$", com)) {
    com <- sub("(?s)^.*?\\n\\s*([0-9]{3})\\s+[A-Z].*$", "\\1", txt, perl = TRUE)
  }

  # Split into lines ----
  lines <- trimws(unlist(strsplit(txt, "\n", fixed = TRUE)))
  idx_non_bati <- which(grepl("non batie", lines))[1]
  lines <- lines[idx_non_bati:length(lines)]
  lines <- lines[lines != ""]

  # differentiate between main and detail row ----
  if (is_simple) {
    is_main <- \(x) grepl(.re_main_simple, x, perl = TRUE)
    is_detail <- \(x) grepl(.re_detail_simple, x, perl = TRUE)
    f_main <- parse_main_simple
    f_detail <- parse_detail_simple
  } else {
    is_main <- \(x) grepl("^\\d{2}(?:\\s+([0-9]{3}))?\\s+[A-Za-z]{1,2}\\s+\\d+", x)
    is_detail <- \(x) grepl("^[0-9A-Z]{3,4}\\s+[A-Z]{1,2}\\s+[A-Z]{1,2}", x)
    f_main <- parse_main
    f_detail <- parse_detail
  }

  prf_df <- lapply(
    lines,
    \(x) {
      if (is_main(x)) {f_main(x)}
      else if (is_detail(x)) {f_detail(x)}
      else {NULL}
    }
  )

  # Warn about lines that look like a parcel row but could not be parsed,
  # so that no parcel is silently dropped
  if (is_simple) {
    looks_like_parcel <- grepl(
      "^[0-9]{2}(?:\\s+[0-9]{3})?\\s+[A-Z]{1,2}\\s+[0-9]+\\b|^[0-9]+\\s+[0-9]{2}\\b",
      lines, perl = TRUE
    )
    unparsed <- lines[looks_like_parcel & vapply(prf_df, is.null, logical(1))]
    if (length(unparsed) > 0) {
      cli::cli_warn(c(
        "!" = "{length(unparsed)} ligne{?s} non reconnue{?s} dans {.file {basename(pdf)}} (parcelles possiblement manquantes) :",
        stats::setNames(unparsed, rep("*", length(unparsed)))
      ))
    }
  }

  prf_df <- Filter(Negate(is.null), prf_df)
  df <- do.call(rbind, prf_df)
  df[, c("an", "rivoli", "fp", "s_par", "gr")] <- NULL

  fill_down <- function(x) {
    ok <- !is.na(x) & x != ""
    idx <- which(ok)
    x[idx[cumsum(ok)]]
  }

  cols_to_fill <- c("prefix", "section", "numero", "lieu_dit")
  if (is_simple) {
    # Detail rows take the values of their own main row. A main row without
    # lieu-dit keeps NA instead of inheriting the previous parcel's lieu-dit.
    grp <- cumsum(df$type == "main")
    main_rows <- which(df$type == "main")
    has_main <- grp > 0
    for (col in cols_to_fill) {
      df[[col]][has_main] <- df[[col]][main_rows[grp[has_main]]]
    }
  } else {
    df[cols_to_fill] <- lapply(df[cols_to_fill], fill_down)
  }

  df$com <- pad_left(com, 3)
  df$insee <- paste0(pad_left(dep, 2), pad_left(com, 3))
  df$prefix <- ifelse(is.na(df$prefix), "000", pad_left(df$prefix, 3))
  df$section <- pad_left(df$section, 2)
  df$numero <- pad_left(df$numero, 4)

  df$idu <- paste0(df$insee, df$prefix, df$section, df$numero)
  df$source <- basename(pdf)

  cog <- get_cog(verbose = FALSE)
  m_all <- df |>
    merge(cog$com[, c("COM", "NCC_COM", "DEP")], by.x = "insee", by.y = "COM") |>
    merge(cog$dep[, c("DEP", "NCC_DEP", "REG")], all.x = TRUE) |>
    merge(cog$reg[, c("REG", "NCC_REG")], all.x = TRUE) |>
    field_rename() |>
    field_order("parca")

  m <- m_all[m_all$TYPE == "main", !(names(m_all) %in% c("NATURE", "TYPE"))]

  return(invisible(list(m_all = m_all, m = m)))
}

#' Main parcel parsing regex (internal)
#'
#' Internal specification used to parse main cadastral parcel rows.
#'
#' @noRd
.re_main <- list(
  an        = "([0-9]{2})",
  prefix    = "(?:\\s+([0-9]{3}))?",
  section   = "\\s+([A-Za-z]{1,2})",
  numero    = "\\s+([0-9]+)",
  lieu_dit  = "\\s+(.+?)(?=\\s+(?:[A-Z][0-9]{3}|[0-9]{4}))",
  rivoli    = "\\s+((?:[A-Z][0-9]{3})|(?:[0-9]{4}))",
  parc_prim = "(?:\\s+([0-9]{4}))?",
  fp        = "\\s+([0-9])",
  s_par     = "(?:\\s+([0-9]{3}[A-Z]))?",
  gr        = "(?:\\s+([A-Z]{1,2}))?",
  cls_nat   = "(?:(?:\\s+([0-9]{2}))?\\s+([A-Za-z][A-Za-z ']*))?",
  rest      = "\\s+(.*)$"
)

#' Detail parcel parsing regex (internal)
#'
#' Internal specification used to parse detail parcel rows.
#'
#' @noRd
.re_detail <- list(
  s_par   = "^([0-9]{3}[A-Z])",
  suf     = "\\s+([A-Z]{1,2})",
  gr      = "\\s+([A-Z]{1,2})",
  classe  = "(?:\\s+([0-9]{2}))?",
  nature  = "\\s+([A-Za-z][A-Za-z ']*)",
  ha      = "(?:\\s+([0-9]{1,3})(?=\\s+[0-9]{2}\\s+[0-9]{2}\\s+))?",
  a       = "(?:\\s+([0-9]{2}))?",
  ca      = "\\s+([0-9]{2})\\s+"
)

#' Parse cadastral surface components from a text fragment (internal)
#'
#' Extracts surface components (ha / a / ca) from a cadastral line fragment
#' and returns them as integers.
#'
#' @param x Character string containing surface information.
#'
#' @return An integer vector of length 3 with names `ha`, `a`, and `ca`.
#'
#' @noRd
parse_surface <- function(x) {

  # locate first French decimal token (revenue)
  m <- regexpr("[0-9]+,[0-9]+", x)

  # part to inspect for surface integers
  pre <- if (m[1] == -1) x else substr(x, 1, m[1] - 1)

  # extract integer tokens (keep as character for leading zeros)
  tok <- regmatches(pre, gregexpr("\\b[0-9]{1,3}\\b", pre))[[1]]

  # remove 1-digit thousands prefix like "... 1 510,46"
  if (m[1] != -1 &&
      grepl("^[0-9]{3},", regmatches(x, m)) &&
      length(tok) > 0 &&
      nchar(utils::tail(tok, 1)) == 1) {
    tok <- tok[-length(tok)]
  }

  # take last up to 3 tokens and right-align as ha / a / ca
  tok <- utils::tail(tok, 3)
  tok <- c(rep("0", 3 - length(tok)), tok)

  setNames(as.integer(tok), c("ha", "a", "ca"))
}

#' Parse a main cadastral parcel row (internal)
#'
#' Parses a main (non-built) parcel row extracted from a cadastral RP PDF.
#'
#' @param x A single line of text corresponding to a main parcel.
#'
#' @return A one-row data frame describing the parcel.
#'
#' @noRd
parse_main <- function(x) {

  regex_prf <- paste0("^", paste(.re_main, collapse = ""))

  rm <- regmatches(x, regexec(regex_prf, x, perl = TRUE))[[1]]

  df <- as.data.frame(as.list(rm[-1]), stringsAsFactors = FALSE)
  names(df) <- c(
    "an", "prefix", "section", "numero", "lieu_dit", "rivoli",
    "parc_prim","fp", "s_par","gr","classe","nature",
    "rest"
  )

  surf <- parse_surface(df$rest)

  df$rest <- NULL
  df$parc_prim <- NULL
  df$prefix  <- ifelse(is.na(df$prefix), "000", df$prefix)
  df$ha <- surf["ha"]
  df$a  <- surf["a"]
  df$ca <- surf["ca"]
  df$contenance <- df$ha + df$a * 0.01 + df$ca * 0.0001
  df$type <- "main"

  df[, c("rest", "parc_prim", "ha", "a", "ca")] <- NULL

  return(df)
}

#' Parse a detail cadastral parcel row (internal)
#'
#' Parses a detail row associated with a main cadastral parcel.
#'
#' @param x A single line of text corresponding to a detail parcel.
#'
#' @return A one-row data frame describing the detail parcel.
#'
#' @noRd
parse_detail <- function(x) {

  regex_prf <- paste0("^", paste(.re_detail, collapse = ""))
  rm <- regmatches(x, regexec(regex_prf, x, perl = TRUE))[[1]] |> as.list()
  df <- data.frame(rm[-1], stringsAsFactors = FALSE)
  df <- setNames(df, names(.re_detail))

  df$ha <- ifelse(df$ha == "", 0, as.numeric(df$ha))
  df$a <- ifelse(df$a == "", 0, as.numeric(df$a))
  df$ca <- as.numeric(df$ca)
  df$contenance <- df$ha + df$a * 0.01 + df$ca * 0.0001
  df$type <- "detail"

  df[,c("suf", "ha", "a", "ca")] <- NULL
  df[,c("an", "prefix", "section", "numero", "lieu_dit", "rivoli", "fp")] <- NA

  return(df)
}


#' Main parcel regex for simplified RP (internal)
#'
#' Matches rows like `23 C 107 LE NANT 33 80 Taillis simples` or
#' `22 C 133 LE NANT 1 30 45` (subdivided parcel, no nature).
#' Groups: an, prefix, section, numero, lieu_dit, ha, a, ca, nature.
#'
#' @noRd
.re_main_simple <- paste0(
  "^([0-9]{2})",
  "(?:\\s+([0-9]{3}))?",
  "\\s+([A-Z]{1,2})",
  "\\s+([0-9]{1,4})",
  # lieu-dit is optional; it may start with number(s) (street number) but
  # must contain a non-digit, so "1 33 80" is never read as a lieu-dit
  "(?:\\s+((?:[0-9]+[A-Z]?\\s+)*[^0-9\\s].*?))?",
  "(?:\\s+([0-9]{1,4}))?",
  "\\s+([0-9]{2})\\s+([0-9]{2})",
  "(?:\\s+([^0-9].*?))?\\s*$"
)

#' Detail parcel regex for simplified RP (internal)
#'
#' Matches rows like `21 32 Sapins ou sapiniere` or `1 15 71 Taillis simples`.
#' Groups: ha, a, ca, nature.
#'
#' @noRd
.re_detail_simple <- paste0(
  "^(?:([0-9]{1,4})\\s+)?",
  "([0-9]{2})\\s+([0-9]{2})",
  "\\s+([^0-9].*?)\\s*$"
)

#' Build a parsed row with the same columns as parse_main()/parse_detail()
#' @noRd
simple_row <- function(an, prefix, section, numero, lieu_dit,
                       ha, a, ca, nature, type) {
  num <- \(v) if (is.na(v) || v == "") 0 else as.numeric(v)
  data.frame(
    an = an, prefix = prefix, section = section, numero = numero,
    lieu_dit = lieu_dit, rivoli = NA_character_, fp = NA_character_,
    s_par = NA_character_, gr = NA_character_, classe = NA_character_,
    nature = if (is.na(nature) || nature == "") NA_character_ else nature,
    contenance = num(ha) + num(a) * 0.01 + num(ca) * 0.0001,
    type = type,
    stringsAsFactors = FALSE
  )
}

#' Parse a main parcel row of a simplified RP (internal)
#' @noRd
parse_main_simple <- function(x) {
  rm <- regmatches(x, regexec(.re_main_simple, x, perl = TRUE))[[1]]
  simple_row(
    an = rm[2],
    prefix = if (rm[3] == "") "000" else rm[3],
    section = rm[4], numero = rm[5], lieu_dit = if (rm[6] == "") NA_character_ else trimws(rm[6]),
    ha = rm[7], a = rm[8], ca = rm[9], nature = trimws(rm[10]),
    type = "main"
  )
}

#' Parse a detail (subdivision) row of a simplified RP (internal)
#' @noRd
parse_detail_simple <- function(x) {
  rm <- regmatches(x, regexec(.re_detail_simple, x, perl = TRUE))[[1]]
  simple_row(
    an = NA_character_, prefix = NA_character_, section = NA_character_,
    numero = NA_character_, lieu_dit = NA_character_,
    ha = rm[2], a = rm[3], ca = rm[4], nature = trimws(rm[5]),
    type = "detail"
  )
}
