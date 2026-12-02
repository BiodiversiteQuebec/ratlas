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

test_that("a failed page stops the paginated download instead of retrying", {
  # httr2 retries 503 without limit in parallel unless retries are disabled:
  # if this test hangs, postgrest_read_paged() lost its req_retry() settings
  mock <- function(req) httr2::response(503)
  testthat::expect_error(
    httr2::with_mocked_responses(
      mock,
      postgrest_read_paged(DUMMY_URL, query = list(), header = list(), limit = 20, page_limit = 10)
    ),
    class = "httr2_http_503"
  )
})
