#' Fetch political advertising transparency data
#'
#' @description
#' Retrieve political advertising transparency data from Dutch transparency APIs.
#' Supports both PolitiekeReclame.nl and DPG Media APIs with unified interface.
#'
#' @param source Character string: "politiekereclame" or "dpgmedia". Default: "politiekereclame".
#' @param query Character string for free-text search. Use \code{NULL} to omit.
#' @param theme Character string to filter by theme: a label or a theme id. Use \code{NULL} to omit.
#' @param country_code Character string for country code (DPG Media only). Default: "NL".
#' @param period Character string for time period (DPG Media only). Options: "PAST_7_DAYS",
#'   "PAST_30_DAYS", "PAST_YEAR", or \code{NULL} to get all available data. Default: \code{NULL}.
#' @param channel Character string for channel type (DPG Media only). Options: "PRINT", "DIGITAL",
#'   or \code{NULL} for all channels. Default: \code{NULL}.
#' @param page Integer page number (>= 1). Ignored when \code{all = TRUE}.
#' @param limit Deprecated. PolitiekeReclame.nl now always returns 25 results per page.
#' @param all Logical. If \code{TRUE}, automatically fetches all pages.
#' @param max_pages Integer maximum pages to fetch when \code{all = TRUE}.
#' @param sleep Numeric seconds to pause between requests during auto-pagination.
#' @param extra_params Named list of additional query parameters.
#' @param headers Named list of HTTP headers to include.
#' @param return Character string: "data" (tibble), "list" (parsed JSON), or "response" (raw).
#' @param verbose Logical. Print progress during auto-pagination.
#'
#' @details
#' This function provides a unified interface to Dutch political advertising
#' transparency APIs. It automatically handles the differences between APIs
#' and provides consistent output formatting.
#'
#' @return
#' Depends on \code{return} parameter:
#' \itemize{
#'   \item \code{"data"} (default): A tibble with one row per statement
#'   \item \code{"list"}: Parsed JSON as R list
#'   \item \code{"response"}: Raw httr2 response object(s)
#' }
#'
#' @examples
#' \dontrun{
#' # PolitiekeReclame.nl API
#' fetch_ads(query = "election")
#' fetch_ads(theme = "Tweede Kamerverkiezingen 2025")
#' fetch_ads(query = "campaign", all = TRUE, verbose = TRUE)
#' 
#' # DPG Media API
#' fetch_ads(source = "dpgmedia")  # Gets all available data
#' fetch_ads(source = "dpgmedia", period = "PAST_30_DAYS")
#' fetch_ads(source = "dpgmedia", channel = "PRINT")
#' }
#'
#' @importFrom httr2 request req_url_query req_headers req_user_agent req_perform
#'   req_error req_retry resp_body_json resp_status
#' @importFrom tibble tibble
#' @importFrom dplyr bind_rows
#' @export
fetch_ads <- function(
    source = c("politiekereclame", "dpgmedia"),
    query = NULL,
    theme = NULL,
    country_code = "NL",
    period = NULL,
    channel = NULL,
    page = 1L,
    limit = 25L,
    all = FALSE,
    max_pages = 1000L,
    sleep = 0.2,
    extra_params = NULL,
    headers = NULL,
    return = c("data", "list", "response"),
    verbose = FALSE
) {
  # Input validation and parameter matching
  source <- match.arg(source)
  
  # Match period if provided (NULL means get all data for DPG Media)
  if (!is.null(period)) {
    period <- match.arg(period, c("PAST_7_DAYS", "PAST_30_DAYS", "PAST_YEAR"))
  }
  
  return <- match.arg(return)
  
  # Validate inputs based on source
  if (source == "politiekereclame") {
    validate_politiekereclame_inputs(query, theme, page, limit, all, max_pages, sleep, extra_params, headers)
  } else {
    validate_dpgmedia_inputs(country_code, period, channel, headers)
  }
  
  # Route to appropriate API handler
  if (source == "politiekereclame") {
    return(handle_politiekereclame(query, theme, page, limit, all, max_pages, sleep, extra_params, headers, return, verbose))
  } else {
    return(handle_dpgmedia(country_code, period, channel, headers, return, verbose))
  }
}

# Input validation for PolitiekeReclame API
validate_politiekereclame_inputs <- function(query, theme, page, limit, all, max_pages, sleep, extra_params, headers) {
  stopifnot(
    "query must be NULL or single character string" = 
      is.null(query) || (is.character(query) && length(query) == 1),
    "theme must be NULL or single character string" = 
      is.null(theme) || (is.character(theme) && length(theme) == 1),
    "page must be single integer >= 1" = 
      is.numeric(page) && length(page) == 1 && page >= 1,
    "limit must be single integer between 1 and 1000" = 
      is.numeric(limit) && length(limit) == 1 && limit >= 1 && limit <= 1000,
    "all must be single logical value" = 
      is.logical(all) && length(all) == 1,
    "max_pages must be single integer >= 1" = 
      is.numeric(max_pages) && length(max_pages) == 1 && max_pages >= 1,
    "sleep must be single non-negative number" = 
      is.numeric(sleep) && length(sleep) == 1 && sleep >= 0,
    "extra_params must be NULL or named list" = 
      is.null(extra_params) || (is.list(extra_params) && !is.null(names(extra_params))),
    "headers must be NULL or named list" = 
      is.null(headers) || (is.list(headers) && !is.null(names(headers)))
  )
}

# Input validation for DPG Media API
validate_dpgmedia_inputs <- function(country_code, period, channel, headers) {
  stopifnot(
    "country_code must be single character string" = 
      is.character(country_code) && length(country_code) == 1,
    "channel must be NULL or single character string" = 
      is.null(channel) || (is.character(channel) && length(channel) == 1),
    "headers must be NULL or named list" = 
      is.null(headers) || (is.list(headers) && !is.null(names(headers)))
  )
}

# Handle PolitiekeReclame API
handle_politiekereclame <- function(query, theme, page, limit, all, max_pages, sleep, extra_params, headers, return, verbose) {
  # Build request
  request_obj <- build_politiekereclame_request(extra_params, headers)
  
  # Execute based on mode
  if (!all) {
    return(execute_single_request(request_obj, query, theme, page, limit, extra_params, return))
  } else {
    return(execute_pagination(request_obj, query, theme, limit, extra_params, max_pages, sleep, verbose, return))
  }
}

# Handle DPG Media API
handle_dpgmedia <- function(country_code, period, channel, headers, return, verbose) {
  # Build request
  request_obj <- build_dpgmedia_request(headers)
  
  # Execute request
  response <- perform_dpgmedia_request(request_obj, country_code, period, channel, verbose)
  
  # Return based on type
  switch(return,
    "response" = response$response,
    "list" = response$parsed,
    "data" = convert_dpgmedia_to_tibble(response$parsed)
  )
}

# Build PolitiekeReclame HTTP request
build_politiekereclame_request <- function(extra_params, headers) {
  base_url <- "https://politiekereclame.nl/api/public/statements"
  
  # Create base request with error handling and retries
  request_obj <- httr2::request(base_url) |>
    httr2::req_user_agent(create_user_agent()) |>
    httr2::req_error(is_error = function(resp) httr2::resp_status(resp) >= 400) |>
    httr2::req_retry(max_tries = 3, backoff = ~ .x + runif(1, 0, 0.25)) |>
    httr2::req_headers(!!!create_headers(headers))
  
  return(request_obj)
}

# Build DPG Media HTTP request
build_dpgmedia_request <- function(headers) {
  base_url <- "https://privacy.dpgmedia.nl/api/campaign-items"
  
  # Create base request with error handling and retries
  request_obj <- httr2::request(base_url) |>
    httr2::req_user_agent(create_user_agent()) |>
    httr2::req_error(is_error = function(resp) httr2::resp_status(resp) >= 400) |>
    httr2::req_retry(max_tries = 3, backoff = ~ .x + runif(1, 0, 0.25)) |>
    httr2::req_headers(!!!create_dpgmedia_headers(headers))
  
  return(request_obj)
}

# Create user agent string
create_user_agent <- function() {
  sprintf("fetch_ads/1.0.0 (R/%s; %s)", 
          getRversion(), R.version$platform)
}

# Create HTTP headers
create_headers <- function(custom_headers) {
  default_headers <- list(
    "Accept" = "application/json, text/plain, */*",
    "Referer" = "https://politiekereclame.nl/transparantie-verklaringen",
    "Accept-Language" = "en-US,en;q=0.9,nl;q=0.7"
  )
  
  if (is.null(custom_headers)) {
    return(default_headers)
  }
  
  modifyList(default_headers, custom_headers)
}

# Execute single page request
execute_single_request <- function(request_obj, query, theme, page, limit, extra_params, return) {
  query_params <- create_query_params(query, theme, page, limit, extra_params)
  response <- perform_request(request_obj, query_params)
  
  switch(return,
    "response" = response$response,
    "list" = response$parsed,
    "data" = convert_to_tibble(response$parsed)
  )
}

# Execute pagination across multiple pages
execute_pagination <- function(request_obj, query, theme, limit, extra_params, max_pages, sleep, verbose, return) {
  page <- 1L
  all_responses <- list()
  all_parsed <- list()
  
  while (page <= max_pages) {
    if (verbose) {
      message(sprintf("Fetching page %d...", page))
    }
    
    query_params <- create_query_params(query, theme, page, limit, extra_params)
    response <- perform_request(request_obj, query_params)
    
    all_responses[[page]] <- response$response
    all_parsed[[page]] <- response$parsed
    
    # Stop on the last page. The API reports the total and its own page size.
    n_items <- count_items(response$parsed)
    if (n_items == 0) {
      break
    }
    if (page > 1L && identical(first_id(all_parsed[[page]]), first_id(all_parsed[[page - 1L]]))) {
      stop("The API returned the same page twice; its paging parameters may have changed.", call. = FALSE)
    }
    if (!is.null(response$parsed$total) &&
        page * response$parsed$per_page >= response$parsed$total) {
      break
    }
    
    page <- page + 1L
    if (sleep > 0) {
      Sys.sleep(sleep)
    }
  }
  
  if (return == "data") {
    data <- combine_tibbles(all_parsed)
    total <- all_parsed[[1]]$total
    if (page < max_pages && !is.null(total) && nrow(data) != total) {
      stop("Fetched ", nrow(data), " declarations, but the API reports ", total, ".", call. = FALSE)
    }
    return(data)
  }

  switch(return,
    "response" = all_responses,
    "list" = all_parsed
  )
}

# Create query parameters
create_query_params <- function(query, theme, page, limit, extra_params) {
  # The API switched to Dutch parameter names in 2026 and silently ignores the
  # old English ones (page, limit, theme). Its page size is fixed at 25.
  params <- list(
    q = query,
    pagina = as.integer(page),
    thema = resolve_theme(theme)
  )
  
  # Add extra parameters if provided
  if (!is.null(extra_params)) {
    params <- modifyList(params, extra_params, keep.null = TRUE)
  }
  
  # Remove NULL values to avoid empty parameters
  params[!sapply(params, is.null)]
}

# The API filters on theme id. Accept an id or a theme label.
resolve_theme <- function(theme) {
  if (is.null(theme) || grepl("^[0-9]+$", theme)) {
    return(theme)
  }
  first_page <- httr2::resp_body_json(
    httr2::req_perform(build_politiekereclame_request(NULL, NULL))
  )
  themes <- first_page$options$themes
  labels <- vapply(themes, function(x) x$label, character(1))
  hit <- match(tolower(theme), tolower(labels))
  if (is.na(hit)) {
    stop("Unknown theme '", theme, "'. Available: ", paste(labels, collapse = "; "), call. = FALSE)
  }
  as.character(themes[[hit]]$id)
}

# Perform HTTP request
perform_request <- function(request_obj, query_params) {
  request_with_params <- httr2::req_url_query(request_obj, !!!query_params)
  response <- httr2::req_perform(request_with_params)
  
  parsed <- tryCatch(
    httr2::resp_body_json(response, simplifyVector = FALSE),
    error = function(e) {
      stop("Failed to parse JSON response: ", e$message, call. = FALSE)
    }
  )
  
  list(response = response, parsed = parsed)
}

# Public id of the first item on a page, used to detect repeated pages
first_id <- function(parsed) {
  items <- extract_items(parsed)
  if (length(items) == 0) NULL else items[[1]]$public_id
}

# Count items in parsed response
count_items <- function(parsed) {
  if (is.list(parsed) && !is.null(parsed$items)) {
    return(length(parsed$items))
  }
  if (is.list(parsed)) {
    return(length(parsed))
  }
  return(length(parsed))
}

# Convert parsed response to tibble
convert_to_tibble <- function(parsed) {
  items <- extract_items(parsed)
  
  if (length(items) == 0) {
    return(tibble::tibble())
  }
  
  # Process items to handle nested structures
  processed_items <- process_nested_fields(items)
  
  # Convert to tibble
  dplyr::bind_rows(processed_items)
}

# Extract items from parsed response
extract_items <- function(parsed) {
  if (is.list(parsed) && !is.null(parsed$items)) {
    return(parsed$items)
  }
  return(parsed)
}

# Process nested fields to prevent duplication
process_nested_fields <- function(items) {
  lapply(items, function(item) {
    for (field_name in names(item)) {
      field_value <- item[[field_name]]
      if (is.list(field_value) && length(field_value) != 1) {
        # Wrap in list to preserve as list column. An empty list needs this too:
        # without it bind_rows() drops the whole row.
        item[[field_name]] <- list(field_value)
      }
    }
    item
  })
}

# Combine multiple tibbles from pagination
combine_tibbles <- function(parsed_list) {
  tibbles <- lapply(parsed_list, convert_to_tibble)
  dplyr::bind_rows(tibbles)
}

# DPG Media specific functions
# Note: DPG Media API response structure uses 'campaignItems' field (as of Nov 2025)
# Previous versions may have used 'items' field
create_dpgmedia_headers <- function(custom_headers) {
  default_headers <- list(
    "accept" = "*/*",
    "accept-language" = "en-US,en;q=0.9,de-DE;q=0.8,de;q=0.7,nl;q=0.6,it;q=0.5,sv;q=0.4,is;q=0.3",
    "priority" = "u=1, i",
    "sec-ch-ua" = '"Google Chrome";v="141", "Not?A_Brand";v="8", "Chromium";v="141"',
    "sec-ch-ua-mobile" = "?0",
    "sec-ch-ua-platform" = '"macOS"',
    "sec-fetch-dest" = "empty",
    "sec-fetch-mode" = "cors",
    "sec-fetch-site" = "same-origin",
    "Referer" = "https://privacy.dpgmedia.nl/nl/political-ads"
  )
  
  if (is.null(custom_headers)) {
    return(default_headers)
  }
  
  modifyList(default_headers, custom_headers)
}

perform_dpgmedia_request <- function(request_obj, country_code, period, channel, verbose) {
  # Create query parameters
  query_params <- create_dpgmedia_query_params(country_code, period, channel)
  
  # Add query parameters to request
  request_with_params <- httr2::req_url_query(request_obj, !!!query_params)
  
  if (verbose) {
    message("Fetching campaign data from DPG Media...")
  }
  
  # Execute request
  response <- httr2::req_perform(request_with_params)
  
  # Parse JSON response
  parsed <- tryCatch(
    httr2::resp_body_json(response, simplifyVector = FALSE),
    error = function(e) {
      stop("Failed to parse JSON response: ", e$message, call. = FALSE)
    }
  )
  
  list(response = response, parsed = parsed)
}

create_dpgmedia_query_params <- function(country_code, period, channel) {
  params <- list(
    countryCode = country_code,
    period = period
  )
  
  # Add channel if specified
  if (!is.null(channel)) {
    params$channel <- channel
  }
  
  # Remove NULL values
  params[!sapply(params, is.null)]
}

convert_dpgmedia_to_tibble <- function(parsed) {
  if (is.null(parsed) || length(parsed) == 0) {
    return(tibble::tibble())
  }
  
  # Handle different response structures
  # DPG Media API uses 'campaignItems' field (updated structure)
  if (is.list(parsed) && !is.null(parsed$campaignItems)) {
    items <- parsed$campaignItems
  } else if (is.list(parsed) && !is.null(parsed$items)) {
    items <- parsed$items
  } else if (is.list(parsed)) {
    items <- parsed
  } else {
    return(tibble::tibble())
  }
  
  if (length(items) == 0) {
    return(tibble::tibble())
  }
  
  # Process items to handle nested structures
  processed_items <- process_dpgmedia_nested_fields(items)
  
  # Convert to tibble
  dplyr::bind_rows(processed_items)
}

process_dpgmedia_nested_fields <- function(items) {
  lapply(items, function(item) {
    for (field_name in names(item)) {
      field_value <- item[[field_name]]
      if (is.list(field_value) && length(field_value) != 1) {
        # Wrap in list to preserve as list column. An empty list needs this too:
        # without it bind_rows() drops the whole row.
        item[[field_name]] <- list(field_value)
      }
    }
    item
  })
}

# Utility function for NULL coalescing
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Fetch full PolitiekeReclame.nl declarations
#'
#' @description
#' The list returned by \code{\link{fetch_ads}} no longer contains amounts. This
#' function fetches the full declaration for each id, including the media spend
#' and the total campaign value.
#'
#' @param public_ids Character vector of declaration ids (\code{public_id}).
#' @param max_active Integer number of simultaneous requests. Keep this low.
#'
#' @return A tibble with one row per declaration. Amounts are in euros. Contact
#'   details (street, e-mail) are left out.
#' @examples
#' \dontrun{
#' ads <- fetch_ads(theme = "Tweede Kamerverkiezingen 2025", all = TRUE)
#' fetch_statements(ads$public_id)
#' }
#' @export
fetch_statements <- function(public_ids, max_active = 4L) {
  if (length(public_ids) == 0) {
    return(tibble::tibble())
  }
  base <- build_politiekereclame_request(NULL, NULL)
  requests <- lapply(public_ids, function(id) httr2::req_url_path_append(base, id))
  responses <- httr2::req_perform_parallel(requests, on_error = "continue", max_active = max_active,
                                           progress = FALSE)
  failed <- vapply(responses, inherits, logical(1), what = "error")
  if (any(failed)) {
    warning(sum(failed), " declaration(s) could not be fetched: ",
            paste(utils::head(public_ids[failed], 5), collapse = ", "), call. = FALSE)
  }
  dplyr::bind_rows(lapply(responses[!failed], function(resp) {
    parse_statement(httr2::resp_body_json(resp, simplifyVector = FALSE))
  }))
}

# Flatten one declaration. Older forms (form_version 1) store each field under
# its own dotted key; newer ones nest sponsor and period.
parse_statement <- function(x) {
  keys <- vapply(x$items, function(i) i$export_key %||% i$key, character(1))
  values <- stats::setNames(lapply(x$items, function(i) i$value), keys)
  text <- function(v) if (is.null(v) || length(v) == 0) NA_character_ else trimws(as.character(v[[1]]))
  euros <- function(v) if (is.null(v)) NA_real_ else as.numeric(v) / 100

  tibble::tibble(
    public_id = x$public_id,
    published_at = x$published_at,
    version = as.integer(x$version),
    name = text(x$name),
    theme = text(x$theme$label),
    sponsor = text(values[["sponsor"]]$name %||% values[["sponsor.name"]]),
    payer = text(values[["payer"]]$name %||% values[["payer.name"]]),
    start = text(values[["period"]]$start %||% values[["period.start"]]),
    end = text(values[["period"]]$end %||% values[["period.end"]]),
    media = paste(trimws(unlist(values[["media"]])), collapse = "|"),
    media_euros = euros(values[["amounts.media_cents"]]),
    total_euros = euros(values[["amounts.total_cents"]])
  )
}
