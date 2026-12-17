test_that("Single regions works", {
  results <- get_regions(id_regions = 858284)
  expect_true(nrow(results) == 1)

  # Expect sf object
  expect_true(any(class(results) == "sf"))
})

test_that("Multiple regions works", {
  results <- get_regions(id_regions = c(858284, 858285))
  expect_true(nrow(results) == 2)
})

test_that("Exclude geometry works", {
  results <- get_regions(id_regions = 858284, geometry = FALSE)
  expect_true(nrow(results) == 1)
  # No geom column
  expect_false(any(grepl("^geom", names(results))))

  # Expect not sf object
  expect_true(all(class(results) != "sf"))
})

test_that("no geometry with a user select returns only the selected columns", {
  results <- get_regions(id_regions = 858284, geometry = FALSE, select = c("id_regions", "name"))
  expect_false("sf" %in% class(results))
  expect_setequal(names(results), c("id_regions", "name"))
})

test_that("empty values are rejected", {
  # These fail before any request is sent
  expect_error(get_regions(id_regions = NULL), "empty value for id_regions")
  expect_error(get_regions(id_regions = integer(0)), "empty value for id_regions")
  expect_error(get_regions(type = NULL), "empty value for type")
  expect_error(get_regions(type = "admin", scale = NULL), "empty value for scale")
})

test_that("NA values are rejected", {
  expect_error(get_regions(id_regions = c(858284, NA)), "NA value in id_regions")
})

test_that("regions are requested in a stable order", {
  # Mocked, nothing is sent: records the URL of every request (count and pages)
  urls <- character()
  mock <- function(req) {
    urls <<- c(urls, req$url)
    httr2::response(200, headers = list("content-type" = "application/json", "Content-Range" = "0-0/1"),
                    body = charToRaw("[]"))
  }
  orders <- function() {
    unique(vapply(urls, \(u) httr2::url_parse(u)$query$order, character(1), USE.NAMES = FALSE))
  }
  httr2::with_mocked_responses(mock, get_regions(geometry = FALSE))
  expect_equal(orders(), "id_regions")

  # An order given by the user is kept, with the key to break ties
  urls <- character()
  httr2::with_mocked_responses(mock, get_regions(geometry = FALSE, order = "name"))
  expect_equal(orders(), "name,id_regions")
})
