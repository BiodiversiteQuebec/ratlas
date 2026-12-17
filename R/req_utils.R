format_url <- function(endpoint, host = ATLAS_API_V4_HOST()) {

  # Prepare HTTP request with url, header and query parameters
  # Remove trailing slash from base_uarl if present
  base_url <- gsub("/$", "", host)

  # Construct the URL by appending the table_name to the base URL
  url <- paste0(base_url, "/", endpoint)

  return(url)
}

VALID_METHODS <- c("GET", "POST")
format_header <- function(schema, token = ATLAS_API_TOKEN(), method = "GET") {

  # If method is not valid, stop
  if (!method %in% VALID_METHODS) {
    stop("Bad input: Unexpected value for argument `method`")
  }

  # Prepare header parameters
  if (method == "GET") {
    profile_key <- "Accept-Profile"
  } else if (method == "POST") {
    profile_key <- "Content-Profile"
  }

  header <- list(
    `User-Agent` = USER_AGENT(), # defined in zzz.R
    `Content-type` = "application/json;charset=UTF-8"
  )

  if (isTRUE(nzchar(token))) header$Authorization <- paste("Bearer", token)

  header[[profile_key]] <- schema

  return(header)
}

# `supplied`: names of the arguments the user gave, so defaults are not checked
check_inputs <- function(args, supplied) {
  args <- args[names(args) %in% supplied]
  empty <- names(args)[lengths(args) == 0]
  has_na <- names(Filter(\(x) is.atomic(x) && anyNA(x), args))

  if (length(empty) > 0) stop("Bad input: empty value for ", paste(empty, collapse = ", "), call. = FALSE)
  if (length(has_na) > 0) stop("Bad input: NA value in ", paste(has_na, collapse = ", "), call. = FALSE)
}
