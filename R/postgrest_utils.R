postgrest_resp_to_data <- function(response, output_flatten = TRUE) {
  # Inserts and void functions answer without a body: return the response
  if (!httr2::resp_has_body(response)) return(response)

  text <- httr2::resp_body_string(response, encoding = "UTF-8")
  # Media type without its parameters, e.g. "application/json" (NA if absent)
  type <- httr2::resp_content_type(response)

  if (identical(type, "application/geo+json")) {
    if (grepl('"features"\\s*:\\s*\\[\\s*\\]', text)) return(tibble::tibble())
    return(sf::st_read(text, quiet = TRUE))
  }
  if (identical(type, "application/json")) {
    return(tibble::as_tibble(jsonlite::fromJSON(text, flatten = output_flatten)))
  }
  text
}

# Single place where requests to the API are built. HTTP errors (4xx/5xx) are
# raised by httr2 itself as typed conditions (e.g. `httr2_http_409`), with the
# PostgREST error payload added to the message by `postgrest_error_body()`.
postgrest_request <- function(url, header, query = list(), body = NULL, ...) {
  req <- httr2::request(url) |>
    httr2::req_headers(!!!header) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_error(body = postgrest_error_body)
  if (!is.null(body)) req <- httr2::req_body_json(req, body, ...) # makes it a POST
  req
}

# Formats PostgREST's {code, message, details, hint} error payload.
# Must never fail: if it does, httr2 replaces the HTTP error with
# "Failed to parse error body" and the status code is lost. Non-JSON bodies
# (e.g. a proxy error page) return NULL, and httr2 still shows the status.
postgrest_error_body <- function(resp) {
  tryCatch({
    content <- httr2::resp_body_json(resp)
    if (!is.list(content)) return(NULL)

    code <- if (!is.null(content[["code"]])) paste0("[", content[["code"]], "] ")
    parts <- c(
      trimws(paste0(code, content[["message"]])),
      if (!is.null(content[["details"]])) paste0("Details: ", content[["details"]]),
      if (!is.null(content[["hint"]])) paste0("Hint: ", content[["hint"]])
    )
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0) NULL else paste(parts, collapse = " | ")
  }, error = function(e) NULL)
}

postgrest_read_paged <- function(url, query, header, body = NULL,
                                 limit = NULL, output_flatten = TRUE,
                                 page_limit = 10000, max_active = 4) {

  # User-supplied offset is the starting row; page offsets are added to it
  base_offset <- if (is.null(query$offset)) 0 else as.numeric(query$offset)
  query$offset <- NULL

  # Total rows to fetch: user limit if given, otherwise ask the server
  total <- if (!is.null(limit)) limit else
    postgrest_get_table_count(url, query, header, body) - base_offset

  if (total <= 0) return(tibble::tibble())

  # Pages are cut with offset, which is only reliable if rows come in a fixed
  # order: without one, Postgres can return rows in a different order for each
  # page, so rows could be duplicated or missing. Callers set the table key.
  if (total > page_limit && is.null(query$order)) {
    stop("Paginated request without `order`: pages could overlap or miss rows")
  }

  n_pages <- ceiling(total / page_limit)
  page_size <- min(page_limit, total)

  # Retries are disabled on purpose: in req_perform_parallel(), httr2 retries
  # 429/503 responses without enforcing max_tries, so a down API would make the
  # download hang forever. Network failures are never retried in parallel.
  reqs <- lapply(seq_len(n_pages), function(page) {
    offset <- (page - 1) * page_size
    query$offset <- format(base_offset + offset, scientific = FALSE)
    query$limit <- format(min(page_size, total - offset), scientific = FALSE)
    postgrest_request(url, header, query, body) |>
      httr2::req_retry(max_tries = 1, is_transient = \(resp) FALSE)
  })

  debug <- isTRUE(as.logical(Sys.getenv("RATLAS_DEBUG")))
  max_active <- if (debug) 1L else max(1L, min(max_active, n_pages))

  # on_error = "stop": the first failed page raises its httr2 error
  # (e.g. `httr2_http_500`) and no new pages are started
  responses <- httr2::req_perform_parallel(
    reqs,
    on_error = "stop",
    max_active = max_active,
    progress = FALSE
  )

  pages <- lapply(responses, postgrest_resp_to_data, output_flatten = output_flatten)

  pages <- Filter(function(p) nrow(p) > 0, pages)
  if (length(pages) == 0) return(tibble::tibble())

  # Pages are parsed one by one, so a column null on a whole page carries no
  # type: GDAL makes it character, which would clash with the other pages. As
  # logical NA, bind_rows() gives it the type of the pages that have values.
  # bind_rows() also fills columns missing from a page (e.g. a nested field
  # null on a whole page, so not flattened).
  pages <- lapply(pages, function(p) {
    for (col in names(p)) {
      if (is.atomic(p[[col]]) && all(is.na(p[[col]]))) p[[col]] <- NA
    }
    p
  })
  dplyr::bind_rows(pages)
}

# Formats values for a PostgREST filter. Whole numbers are never sent in
# scientific notation. `quote = TRUE` is for values inside in.(...): those
# containing a reserved character are quoted. After eq. PostgREST takes the
# value literally, quotes included, so single values must not be quoted.
postgrest_escape <- function(x, quote = TRUE) {
  if (is.numeric(x)) {
    whole <- !is.na(x) & x %% 1 == 0
    out <- as.character(x)
    out[whole] <- sprintf("%.0f", x[whole])
    x <- out
  } else {
    x <- as.character(x)
  }
  if (quote) {
    needs <- grepl('[",()\\\\]', x)
    x[needs] <- paste0('"', gsub('(["\\\\])', '\\\\\\1', x[needs]), '"')
  }
  x
}

postgrest_query_filter <- function(parameters) {
  # Dot-prefixed names are function options (.page_limit, .token, ...), never
  # column filters. Fail rather than sending them in the URL.
  unsupported <- grep("^\\.", names(parameters), value = TRUE)
  if (length(unsupported) > 0) stop("Bad input: unsupported argument(s): ", paste(unsupported, collapse = ", "))

  for (name in names(parameters)) {
    if (name == "select" && length(parameters[[name]]) > 1) {
      parameters[[name]] <- paste0(parameters[[name]], collapse = ",")
    }
    if (name %in% POSTGREST_QUERY_PARAMETERS ||
          is.null(parameters[[name]])) {
      next
    }
    if (length(parameters[[name]]) > 1) {
      v_array <- paste0(postgrest_escape(parameters[[name]]), collapse = ",")
      parameters[[name]] <- paste0("in.(", v_array, ")")
    } else {
      parameters[[name]] <- paste0("eq.", postgrest_escape(parameters[[name]], quote = FALSE))
    }
  }
  return(parameters)
}

postgrest_get_table_count <- function(url, query = list(), header = list(), body = NULL) {
  header$`Prefer` <- "count=exact"
  query$limit <- 1

  response <- postgrest_request(url, header, query, body) |>
    httr2::req_perform()
  content_range <- httr2::resp_headers(response)$`Content-Range`
  as.numeric(strsplit(content_range, "/")[[1]][2])
}