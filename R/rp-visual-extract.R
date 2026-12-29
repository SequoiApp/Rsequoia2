# Layouts ----
# Classic RP (landscape)
.rp_classic_layout <- data.frame(
  field = c(
    "an", "section", "numero", "num_voirie", "lieu_dit", "rivoli",
    "parc_prim", "fp", "s_tar", "suf", "gr", "classe",
    "nature", "ha", "a", "ca", "revenu", "coll",
    "nat_exo", "an_ret", "fract_exo", "pct_exo", "tc", "feuillet"
  ),
  label = c(
    "An", "Sec", "Plan", "Voirie", "Adresse", "Rivoli",
    "Prim", "DP", "Tar", "SUF", "SSGR", "CL",
    "cult", "HA", "A", "CA", "cadastral", "Coll",
    "Nat Exo", "AN Ret", "Fraction RC Exo", "%EXO", "TC", "Feuillet"
  ),
  start = c(
    0, 31, 52.5, 79.25, 108, 256,
    282.5, 305.25, 324.25, 346, 371, 395,
    416, 519, 538.75, 558, 571, 629,
    647, 668.25, 692, 721.5, 746.25, 775.25
  )
)

# Simplified RP (portrait)
.rp_simplified_layout <- data.frame(
  field = c(
    "an", "prefix", "section", "numero", "lieu_dit",
    "ha", "a", "ca", "nature"
  ),
  label = c(
    "Ann\u00e9e", "Pr\u00e9f", "Section", "Plan", "Adresse",
    "HA", "A", "CA", "Nature"
  ),
  start = c(
    0, 52.25, 83.25, 114, 141,
    349, 369.75, 387.5, 405
  )
)


#' Detect a simplified RP from its first page
#'
#' @param pdf Path to the RP PDF.
#' @return `TRUE` if the first page contains "simplifié", ignoring case.
#' @noRd
is_simplified <- function(pdf) {
  first_page <- pdftools::pdf_text(pdf)[1L]
  grepl("simplifi\u00e9", first_page, ignore.case = TRUE)
}

# Rotate the text boxes 90 degrees clockwise for portrait classic RPs.
rp_read_pages <- function(pdf, simplified) {
  pages <- pdftools::pdf_data(pdf)
  if (simplified) return(pages)

  size <- pdftools::pdf_render_page(pdf, page = 1L, dpi = 72) |>
    dim() |>
    suppressMessages()

  if (size[2] >= size[3]) return(pages)

  # swap coordinate, that avoid temp file with pdf_rotate_pages()
  lapply(pages, function(page) {
    page[c("x", "y", "width", "height")] <- page[c("y", "x", "height", "width")]
    page$x <- size[3] - page$x - page$width
    page
  })
}

#' Find the first data line below the "non bati" table
#'
#' @param lines Text lines from one page in reading order.
#' @return The first data line index or `NA_integer_` if the section is absent.
#' @noRd
search_table_start <- function(lines) {
  title <- grep("non +b[a\u00e2]tie", lines, ignore.case = TRUE)[1L]
  if (is.na(title)) return(NA_integer_)
  units <- grep("\\bHA +A +CA\\b", lines)
  header <- units[units > title][1L]
  if (is.na(header) || any(grepl("Contenance totale", lines[title:header]))) {
    cli::cli_abort("Missing RP area header.")
  }
  header + 1L
}

#' Find the last line of the non-built table
#'
#' @param lines Text lines from one page in reading order.
#' @param start First data line index.
#' @return The line index before the first footer, or the last line on the page.
#' @noRd
search_table_end <- function(lines, start = 1L) {
  footers <- grep("Majoration des|Contenance totale|D[e\u00e9]livr[e\u00e9] le", lines)
  min(c(footers[footers >= start] - 1L, length(lines)))
}

#' Reconstruct the "non bati" table on one RP page
#'
#' @param page One page data frame from [pdftools::pdf_data()].
#' @param simplified Whether to use the portrait layout.
#' @return A data frame of raw table rows or `NULL` if the page has no data rows.
#' @noRd
rp_page_extract <- function(page, simplified) {
  if (!nrow(page)) return(NULL)

  # Add lines
  page <- page[order(page$y, page$x), ]
  page$line <- cumsum(c(TRUE, diff(page$y) > 2))
  page <- page[order(page$line, page$x), ]

  # Construct lines
  lines <- tapply(page$text, page$line, paste, collapse = " ")

  # Extract table body
  start <- search_table_start(lines)
  if (is.na(start)) return(NULL)
  end <- search_table_end(lines, start)
  body <- page[page$line >= start & page$line <= end, ]
  if (!nrow(body)) return(NULL)

  layout <- if (simplified) .rp_simplified_layout else .rp_classic_layout
  layout$end <- c(layout$start[-1L], Inf)

  # Assign each text element to a column based on its horizontal center
  body$center <- body$x + body$width / 2
  body$column <- findInterval(body$center, layout$start)
  body$field <- layout$field[body$column]

  # Ensure consistent columns across both layouts
  all_fields <- unique(c(.rp_simplified_layout$field, .rp_classic_layout$field))

  # Define column order and retain fields absent from the current layout
  columns <- factor(body$field, levels = all_fields)

  # Define row order based on the first appearance of each visual line
  lines <- factor(body$line, levels = unique(body$line))

  # Build a matrix by grouping text elements by line and column.
  # Join words within each cell with spaces and leave empty cells as NA.
  cells <- tapply(body$text, list(lines, columns), paste, collapse = " ")

  # Build the resulting data frame
  rows <- data.frame(
    cells,
    row.names = NULL,
    check.names = FALSE
  )

  return(rows)
}

#' Extract administrative and owners info from a cadastral record
#'
#' Read the department and commune codes and the names of all listed owners.
#'
#' @param pdf Path to a PDF containing one RP with selectable text.
#'
#' @return A one-row data frame with three character columns : `dep_num`,
#' `com_num`, `owner`. Multiple owners are joined with `"&"`.
#'
#' @seealso [rp_extract()] for non-built parcels and subdivisions.
#'
#' @examples
#' \dontrun{
#' holders <- rp_extract_metadata("releve_propriete.pdf")
#' holders$owner
#' }
#' @export
rp_extract_metadata <- function(pdf) {
  lines <- unlist(strsplit(pdftools::pdf_text(pdf), "\n", fixed = TRUE))
  lines <- trimws(gsub("[[:blank:]]+", " ", lines))
  lines <- lines[nzchar(lines)]

  extract_code <- function(line, pattern) {
    match <- regexec(pattern, line, ignore.case = TRUE)
    regmatches(line, match)[[1L]][2L]
  }

  # The two labels can appear on separate lines.
  dep_label <- "D[e\u00e9]partement *: *"
  com_label <- "\\bCommune *: *"
  dep_line <- grep(dep_label, lines, ignore.case = TRUE)[1L]
  com_line <- grep(com_label, lines, ignore.case = TRUE)[1L]

  dep_num <- extract_code(lines[dep_line], paste0(dep_label, "([0-9]{2,3}|2[AB])\\b"))
  com_num <- extract_code(lines[com_line], paste0(com_label, "([0-9]{3})\\b"))

  # A long commune name can put its code above the Commune label.
  if (is.na(com_num) && !is.na(com_line) && com_line > 1L) {
    com_num <- extract_code(lines[com_line - 1L], "^([0-9]{3}) [[:alpha:]]")
  }

  # Keep each person's surname and given names together, or the full denomination.
  label <- "^(Nom|D[e\u00e9]nomination) *: *"
  owners <- grep(label, lines, value = TRUE, ignore.case = TRUE)
  owners <- sub(label, "", owners, ignore.case = TRUE)
  owners <- sub(" +Pr[e\u00e9]nom *: *", " ", owners, ignore.case = TRUE)
  owners <- trimws(owners)
  owners <- owners[nzchar(owners)]

  data.frame(
    dep_num = dep_num,
    com_num = com_num,
    owner = paste(owners, collapse = " & ")
  )
}

#' Extract "non bati" parcels information from a French cadastral record
#'
#' @inheritParams rp_extract_metadata
#'
#' @details
#' Each page must repeat the non-built section heading and the `HA A CA`
#' header for its rows to be read. The parser skips lines containing only
#' tax information and keeps tax values printed on parcel or subdivision rows.
#'
#' A subdivision inherits the reference and address of the preceding parcel,
#' even across a page break.
#'
#' @return A data frame with one row per parcel or subdivision in reading order.
#'   Both layouts return the same columns. Empty cells and fields absent from
#'   the layout are `NA` unless filled from the parent parcel.
#'
#'   * `type` is `"main"` for a parcel and `"detail"` for a subdivision.
#'   * `prefix`, `section` and `numero` identify the parcel within its commune.
#'   * `num_voirie`, `lieu_dit` and `rivoli` give the address and street code.
#'   * `an`, `parc_prim`, `fp`, `s_tar`, `suf`, `gr`, `classe` and `nature`
#'     retain the cadastral and land-use fields as printed.
#'   * `contenance` gives the area in hectares. Blank components count as zero.
#'   * `dep_num`, `com_num` and `owner` come from the RP header.
#'     `source` is the PDF filename.
#'   * `revenu`, `coll`, `nat_exo`, `an_ret`, `fract_exo`, `pct_exo`, `tc` and
#'     `feuillet` retain the revenue, tax and sheet information.
#'
#' @seealso [rp_extract_metadata()] for administrative codes and rights holders.
#'
#' @examples
#' \dontrun{
#' rows <- rp_extract("releve_propriete.pdf")
#' parcels <- rows[rows$type == "main", ]
#' sum(parcels$contenance)  # Total area in hectares
#' }
#' @export
rp_extract <- function(pdf) {
  simplified <- is_simplified(pdf)
  pages <- rp_read_pages(pdf, simplified)

  tables <- lapply(pages, rp_page_extract, simplified)
  rows <- do.call(rbind, tables)
  if (is.null(rows)) {
    cli::cli_abort("No non-built RP table found in the PDF.")
  }

  # Drop a line only when it has tax values and no parcel data.
  tax_fields <- c("coll", "nat_exo", "an_ret", "fract_exo", "pct_exo", "tc", "feuillet")
  parcel_fields <- setdiff(names(rows), tax_fields)
  has_tax <- rowSums(!is.na(rows[tax_fields])) > 0L
  has_tarcel <- rowSums(!is.na(rows[parcel_fields])) > 0L
  tax_only <- has_tax & !has_tarcel
  rows <- rows[!tax_only, ]
  rownames(rows) <- NULL

  # Classic records can include the prefix in the section cell.
  combined <- grepl("^[0-9]{3} *[A-Z0-9]{1,2}$", rows$section)
  rows$prefix[combined] <- substr(rows$section[combined], 1, 3)
  rows$section[combined] <- trimws(substring(rows$section[combined], 4))

  # Each subdivision inherits its own parcel's reference and address.
  main <- !is.na(rows$numero)
  rows$type <- ifelse(main, "main", "detail")

  parent <- which(main)[cumsum(main)]
  fields <- c("prefix", "section", "numero", "num_voirie", "lieu_dit", "rivoli")
  rows[fields] <- rows[parent, fields]

  # Keep the original cells and treat blank units as zero for the calculation.
  area <- rows[c("ha", "a", "ca")]
  if (any(rowSums(!is.na(area)) == 0)) {
    cli::cli_abort("Missing RP area.")
  }
  area[is.na(area)] <- "0"
  rows$contenance <- (
    as.integer(area$ha) * 10000L +
    as.integer(area$a) * 100L +
    as.integer(area$ca)
    ) / 10000

  metadata <- rp_extract_metadata(pdf)
  rows$owner <- metadata$owner
  rows$com_num <- metadata$com_num
  rows$dep_num <- metadata$dep_num
  rows$source <- basename(pdf)

  return(rp_format(rows))
}

#' Format RP parcels and add administrative information
#'
#' @param rp Rows returned by [rp_extract()], optionally combined with `rbind()`.
#' @return All parcels and subdivisions with cadastral references,
#'   commune, department and region information from [get_cog()], and the
#'   original PDF filename in `SOURCE`. The `raw_parca` columns come first,
#'   followed by the remaining RP fields.
#' @export
rp_format <- function(rp) {

  rp$dep_num <- pad_left(rp$dep_num, 2)
  rp$com_num <- pad_left(rp$com_num, 3)
  com <- ifelse(nchar(rp$dep_num) == 3, substr(rp$com_num, 2, 3), rp$com_num)
  rp$insee <- paste0(rp$dep_num, com)
  rp$prefix <- pad_left(rp$prefix, 3)
  rp$section <- pad_left(rp$section, 2)
  rp$numero <- pad_left(rp$numero, 4)
  rp$idu <- paste0(rp$insee, rp$prefix, rp$section, rp$numero)

  # Keep the department from the RP when the commune is missing from the COG.
  cog <- get_cog(verbose = FALSE)
  rp <- rp |>
    merge(cog$com[, c("COM", "NCC_COM", "DEP")], by.x = "insee", by.y = "COM") |>
    merge(cog$dep[, c("DEP", "NCC_DEP", "REG")], all.x = TRUE) |>
    merge(cog$reg[, c("REG", "NCC_REG")], all.x = TRUE) |>
    field_rename() |>
    field_order("parca")

  rp[, c("ha", "a", "ca", "an", "dep_num")] <- NULL
  names(rp) <- toupper(names(rp))

  return(rp)

}
