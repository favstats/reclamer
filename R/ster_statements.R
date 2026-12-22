#' List the transparency statements on ster.nl
#'
#' @param url Page that lists the statements.
#' @return A tibble with one row per PDF: section heading, group, advertiser,
#'   version and url.
#' @export
list_ster_statements <- function(url = "https://ster.nl/politiek") {
  page <- httr2::request(url) |>
    httr2::req_user_agent(create_user_agent()) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_html()

  rows <- rvest::html_elements(page, xpath = "//table//tr")
  out <- list()
  group <- NA_character_
  advertiser <- NA_character_
  entry <- 0L
  for (row in rows) {
    cells <- rvest::html_elements(row, "td")
    link <- rvest::html_element(row, "a[href*='.pdf']")
    first <- if (length(cells)) rvest::html_text2(cells[[1]]) else NA_character_
    if (inherits(link, "xml_missing")) {
      if (length(cells) == 2) group <- trimws(first)
      next
    }
    # Later versions share the advertiser cell of the first one (rowspan)
    if (length(cells) >= 2) {
      advertiser <- trimws(first)
      entry <- entry + 1L
    }
    href <- rvest::html_attr(link, "href")
    label <- rvest::html_text2(link)
    out[[length(out) + 1L]] <- tibble::tibble(
      section = trimws(rvest::html_text2(rvest::html_element(row, xpath = "preceding::h3[1]"))),
      group = group,
      advertiser = advertiser,
      entry = entry,
      version = as.integer(stringr::str_match(label, "versie (\\d+)")[, 2]),
      url = if (startsWith(href, "http")) href else paste0("https://ster.nl", href)
    )
  }
  dplyr::bind_rows(out)
}

#' Read one Ster transparency statement
#'
#' Ster fills in a fixed form with four channels. Each has a total amount and
#' the part paid to Ster (or FunX).
#'
#' @param path Path to the PDF.
#' @return A one-row tibble with the campaign, period and amounts in euros.
#' @export
parse_ster_statement <- function(path) {
  parse_ster_text(paste(pdftools::pdf_text(path), collapse = "\n"))
}

parse_ster_text <- function(text) {
  channels <- c(tv = "Televisie", radio = "Radio", display = "Online Display", video = "Online Video")
  periods <- stringr::str_match(text, "(?s)UITZEND- EN/OF VERTONINGSPERIODE(.*?)\\n\\s*\\d\\.\\s+WAARDE")[, 2]
  amounts <- stringr::str_match(text, "(?s)\\d\\.\\s+WAARDE(.*?)De hierboven")[, 2]
  if (is.na(periods) || is.na(amounts)) {
    stop("This PDF does not follow the known Ster form.", call. = FALSE)
  }
  dates <- as.Date(stringr::str_extract_all(periods, "\\d{1,2}-\\d{1,2}-\\d{4}")[[1]], format = "%d-%m-%Y")
  total <- stringr::str_match_all(amounts, "Totaalbedrag in €([^\\n]*)")[[1]][, 2]
  paid <- stringr::str_match_all(amounts, "Waarvan bij (?:Ster|FunX) in €([^\\n]*)")[[1]][, 2]
  if (length(total) != 4 || length(paid) != 4) {
    stop("Expected four channels in the Ster form.", call. = FALSE)
  }
  total <- stats::setNames(as.list(parse_euro_nl(total)), paste0(names(channels), "_total"))
  paid <- stats::setNames(as.list(parse_euro_nl(paid)), paste0(names(channels), "_paid"))
  subject <- stringr::str_match(
    text, "(?s)\\n\\s*2\\.\\s+(?:POLITIEK|BOODSCHAP)[^\\n]*\\n(?:Welke verkiezing[^\\n]*\\n)?(.*?)\\n\\s*3\\."
  )[, 2]
  subject <- stringr::str_squish(stringr::str_remove_all(subject, "(?:www\\.|https?://)\\S+"))

  tibble::tibble(
    sponsor = stringr::str_squish(stringr::str_match(text, "Volledige \\(juridische\\) naam +([^\\n]*)")[, 2]),
    subject = subject,
    start = format(min(dates, na.rm = TRUE)),
    end = format(max(dates, na.rm = TRUE)),
    !!!total,
    !!!paid
  )
}

# "52.577,77" -> 52577.77; "19.000*" -> 19000; "n.v.t." -> 0
parse_euro_nl <- function(x) {
  x <- stringr::str_remove_all(x, "[^0-9,]")
  x[x == ""] <- "0"
  as.numeric(sub(",", ".", x, fixed = TRUE))
}
