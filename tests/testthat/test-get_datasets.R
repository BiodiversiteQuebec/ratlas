test_that("Return all datasets works", {
  results <- get_datasets(limit = 5)
  testthat::expect_true(nrow(results) > 1)

})

test_that("filter by id works", {
  testthat::expect_true(nrow(get_datasets(id_datasets = "adb12ba6-4e55-4e4a-8a63-235c48be7865")) == 1)
  testthat::expect_true(nrow(get_datasets(id_datasets = c("adb12ba6-4e55-4e4a-8a63-235c48be7865", "94890ff9-7da0-4547-88e2-98054e7e3c4f"))) == 2)
})

test_that("empty values are rejected", {
  # These fail before any request is sent
  testthat::expect_error(get_datasets(id_datasets = NULL), "empty value for id_datasets")
  testthat::expect_error(get_datasets(id_datasets = character(0)), "empty value for id_datasets")
})

test_that("NA values are rejected", {
  testthat::expect_error(get_datasets(id_datasets = NA), "NA value in id_datasets")
})

test_that("datasets are requested in a stable order", {
  # Mocked, nothing is sent: records the URL of every request (count and pages)
  urls <- character()
  mock <- function(req) {
    urls <<- c(urls, req$url)
    httr2::response(200, headers = list("content-type" = "application/json", "Content-Range" = "0-0/1"),
                    body = charToRaw("[]"))
  }
  httr2::with_mocked_responses(mock, get_datasets())
  testthat::expect_true(all(grepl("order=id_datasets", urls, fixed = TRUE)))
})
