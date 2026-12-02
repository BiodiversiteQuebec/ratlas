postgrest_resp_to_data <- function(response, output_flatten = TRUE) {

  # Check if response is from a POST
  if (response$method == "POST" && length(response$body) == 0) {
    return(response)
  }
  # Get the response body as text
  textresp <- httr2::resp_body_string(response, encoding = "UTF-8")

  # Check the content type of the response
  content_type <- httr2::resp_headers(response)$`content-type`
  if (!is.null(content_type) && grepl("application/geo\\+json", content_type)) {
    if (grepl('"features"\\s*:\\s*\\[\\s*\\]', textresp)) return(tibble::tibble())
    data <- sf::st_read(textresp, quiet = TRUE)
    return(data)
  } else if (!is.null(content_type) && grepl("application/json", content_type)) {
    data <- jsonlite::fromJSON(textresp, flatten = output_flatten)
    data <- tibble::as_tibble(data)
    return(data)
  } else {
    return(textresp)
  }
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

  # Total rows to fetch: user limit if given, otherwise ask the server
  total <- if (!is.null(limit)) limit else
    postgrest_get_table_count(url, query, header, body)

  if (total == 0) return(tibble::tibble())

  n_pages <- ceiling(total / page_limit)
  page_size <- min(page_limit, total)

  reqs <- lapply(seq_len(n_pages), function(page) {
    offset <- (page - 1) * page_size
    postgrest_page_req(url, query, header, body,
                       offset = offset,
                       limit = min(page_size, total - offset))
  })

  debug <- isTRUE(as.logical(Sys.getenv("DEBUG")))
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
  do.call(rbind,pages)
}

postgrest_escape <- function(x) {
  if (is.numeric(x)) {
    whole <- !is.na(x) & x %% 1 == 0
    out <- as.character(x)
    out[whole] <- sprintf("%.0f", x[whole])
    x <- out
  } else {
    x <- as.character(x)
  }
  needs <- grepl('[",()]', x)
  x[needs] <- paste0('"', gsub('"', '\\\\"', x[needs]), '"')
  x
}

postgrest_query_filter <- function(parameters) {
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
      parameters[[name]] <- paste0("in.(", v_array, ")", sep = "")
    } else {
      parameters[[name]] <- paste0("eq.", postgrest_escape(parameters[[name]]))
    }
  }
  return(parameters)
}

postgrest_page_req <- function(url, query, header, body = NULL, offset, limit) {
  query$limit <- format(limit, scientific = FALSE)
  query$offset <- format(offset, scientific = FALSE)

  # Retries are disabled on purpose: in req_perform_parallel(), httr2 retries
  # 429/503 responses without enforcing max_tries, so a down API would make the
  # download hang forever. Network failures are never retried in parallel.
  postgrest_request(url, header, query, body) |>
    httr2::req_retry(max_tries = 1, is_transient = \(resp) FALSE)
}

postgrest_get_table_count <- function(url, query = list(), header = list(), body = NULL) {
  header$`Prefer` <- "count=exact"
  query$limit <- 1

  response <- postgrest_request(url, header, query, body) |>
    httr2::req_perform()
  content_range <- httr2::resp_headers(response)$`Content-Range`
  as.numeric(strsplit(content_range, "/")[[1]][2])
}