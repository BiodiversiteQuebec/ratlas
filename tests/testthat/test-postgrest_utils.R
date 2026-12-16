test_that("whole numbers are not sent in scientific notation", {
  testthat::expect_equal(postgrest_escape(1e5), "100000")
  testthat::expect_equal(postgrest_escape(c(1e6, 2.5)), c("1000000", "2.5"))
  testthat::expect_equal(postgrest_query_filter(list(id_taxa_obs = 100000))$id_taxa_obs, "eq.100000")
})

test_that("values are quoted inside in.() only", {
  filters <- postgrest_query_filter(list(
    name = "Smith, John",
    names = c("Smith, John", 'say "hi"', "a\\b", "plain")
  ))
  # after eq. PostgREST takes the value literally, so quotes would be searched for
  testthat::expect_equal(filters$name, "eq.Smith, John")
  testthat::expect_equal(filters$names, 'in.("Smith, John","say \\"hi\\"","a\\\\b",plain)')
})

# HTTP errors (mocked, nothing is sent over the network)
DUMMY_URL <- "https://dummy.test/api/observations"
perform_mocked <- function(mock) {
  httr2::with_mocked_responses(mock, httr2::req_perform(postgrest_request(DUMMY_URL, header = list())))
}

test_that("PostgREST error payload is shown in the HTTP error", {
  mock <- function(req) {
    httr2::response_json(409, body = list(code = "23505", message = "duplicate key",
                                          details = "id 1 exists", hint = "use upsert"))
  }
  err <- testthat::expect_error(perform_mocked(mock), class = "httr2_http_409")
  testthat::expect_match(conditionMessage(err), "HTTP 409 Conflict", fixed = TRUE)
  testthat::expect_match(conditionMessage(err), "[23505] duplicate key | Details: id 1 exists | Hint: use upsert", fixed = TRUE)
})

test_that("braces in the PostgREST payload are shown as is", {
  # Postgres array literals contain braces, which cli could try to interpolate
  mock <- function(req) httr2::response_json(400, body = list(message = "bad array {1,2}"))
  err <- testthat::expect_error(perform_mocked(mock), class = "httr2_http_400")
  testthat::expect_match(conditionMessage(err), "bad array {1,2}", fixed = TRUE)
})

test_that("non-JSON or empty error bodies keep the HTTP status", {
  html <- function(req) {
    httr2::response(502, headers = list("content-type" = "text/html"),
                    body = charToRaw("<html>Bad Gateway</html>"))
  }
  # If the error body callback failed, the class would be lost
  testthat::expect_error(perform_mocked(html), class = "httr2_http_502")
  testthat::expect_error(perform_mocked(function(req) httr2::response(401)), class = "httr2_http_401")
})

# Mock serving a different body for each page (page_limit = 1, so offset 0 and 1)
paged_mock <- function(bodies, content_type) {
  function(req) {
    offset <- httr2::url_parse(req$url)$query$offset
    httr2::response(200, headers = list("content-type" = content_type),
                    body = charToRaw(bodies[[offset]]))
  }
}
read_two_pages <- function(mock) {
  httr2::with_mocked_responses(
    mock,
    postgrest_read_paged(DUMMY_URL, query = list(order = "id"), header = list(), limit = 2, page_limit = 1)
  )
}

test_that("paging without order fails before any request", {
  testthat::expect_error(
    postgrest_read_paged(DUMMY_URL, query = list(), header = list(), limit = 20, page_limit = 10),
    regexp = "without `order`"
  )
  # A single page needs no order
  mock <- function(req) {
    httr2::response(200, headers = list("content-type" = "application/json"),
                    body = charToRaw('[{"id":1}]'))
  }
  out <- httr2::with_mocked_responses(
    mock,
    postgrest_read_paged(DUMMY_URL, query = list(), header = list(), limit = 5, page_limit = 10)
  )
  testthat::expect_equal(nrow(out), 1)
})

test_that("pages with different columns are bound together", {
  # A nested field null on a whole page is parsed as one NA column, while the
  # other page flattens it into x.a: rbind() would fail on the different names
  mock <- paged_mock(list("0" = '[{"id":1,"x":null}]', "1" = '[{"id":2,"x":{"a":1}}]'),
                     "application/json")
  out <- read_two_pages(mock)
  testthat::expect_equal(out$id, c(1, 2))
  testthat::expect_equal(out$x.a, c(NA, 1))
})

test_that("sf pages keep their column types when a field is null on a whole page", {
  # GDAL types a field null on a whole page as character: binding it with the
  # integer page would turn the whole column into character
  feature <- function(day) {
    sprintf('{"type":"FeatureCollection","features":[{"type":"Feature","geometry":{"type":"Point","coordinates":[-72,46]},"properties":{"day_obs":%s}}]}', day)
  }
  mock <- paged_mock(list("0" = feature("12"), "1" = feature("null")), "application/geo+json")
  out <- read_two_pages(mock)
  testthat::expect_s3_class(out, "sf")
  testthat::expect_type(out$day_obs, "integer")
  testthat::expect_equal(out$day_obs, c(12L, NA))
  testthat::expect_equal(sf::st_crs(out)$epsg, 4326L)
})

test_that("a failed page stops the paginated download instead of retrying", {
  # httr2 retries 503 without limit in parallel unless retries are disabled:
  # if this test hangs, postgrest_read_paged() lost its req_retry() settings
  mock <- function(req) httr2::response(503)
  testthat::expect_error(
    httr2::with_mocked_responses(
      mock,
      postgrest_read_paged(DUMMY_URL, query = list(order = "id"), header = list(), limit = 20, page_limit = 10)
    ),
    class = "httr2_http_503"
  )
})

test_that("dot-prefixed names are never sent as query filters", {
  testthat::expect_error(
    postgrest_query_filter(list(year_obs = 2020, .token = "secret")),
    "unsupported argument\\(s\\): .token"
  )
})
