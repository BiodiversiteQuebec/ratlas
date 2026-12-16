test_that("taxa endpoint works", {
  results <- db_read_table(table_name = "taxa", schema = "api", order = "id_taxa_obs", limit = 20000)
  testthat::expect_type(results, "list")
  testthat::expect_true(nrow(results) > 100)
})

test_that("pagination works", {
  results <- db_read_table(table_name = "taxa", schema = "api", order = "id_taxa_obs", limit = 20000, .page_limit = 100)
  testthat::expect_true(nrow(results) > 1000)
})

test_that("no pagination on limited query", {
  results <- db_read_table(table_name = "taxa_obs", limit = 100)
  testthat::expect_true(nrow(results) == 100)
})

test_that("offset is applied with limit", {
  reference <- db_read_table(table_name = "taxa_obs", select = "id",
                             order = "id", limit = 15)
  results <- db_read_table(table_name = "taxa_obs", select = "id",
                           order = "id", limit = 10, offset = 5)
  testthat::expect_equal(results$id, reference$id[6:15])
})

test_that("offset is applied across pages", {
  reference <- db_read_table(table_name = "taxa_obs", select = "id",
                             order = "id", limit = 15)
  results <- db_read_table(table_name = "taxa_obs", select = "id",
                           order = "id", limit = 10, offset = 5,
                           .page_limit = 3)
  testthat::expect_equal(results$id, reference$id[6:15])
})

test_that("offset without limit returns remaining rows", {
  n_total <- nrow(db_read_table(table_name = "taxa_obs", select = "id", order = "id"))
  results <- db_read_table(table_name = "taxa_obs", select = "id",
                           order = "id", offset = n_total - 3)
  testthat::expect_equal(nrow(results), 3)
})

test_that("offset past the end returns an empty tibble", {
  results <- db_read_table(table_name = "taxa_obs", offset = 1e9)
  testthat::expect_equal(nrow(results), 0)
})

test_that("error on bad schema argument", {
  testthat::expect_error(
                         db_read_table(table_name = "taxa", schema = "bad_schema"),
                         regexp = "Bad input")
})

test_that("endpoint in api schema works", {
  results <- db_read_table(
                           table_name = "taxa",
                           schema = "api",
                           limit = 100)
  testthat::expect_true(nrow(results) == 100)
})

test_that("filter by column works", {
  results <- db_read_table(
                           table_name = "taxa_obs",
                           scientific_name = "Canis lupus")
  testthat::expect_true(nrow(results) > 0)

  results <- db_read_table(
                           table_name = "taxa_obs",
                           scientific_name = c("Acer saccharum", "Dryobates villosus"))
  testthat::expect_true(nrow(results) > 0)
})

test_that("NULL parameters are not passed", {
  results <- db_read_table(
                           table_name = "observations",
                           month_obs = NULL,
                           limit = 1)
  testthat::expect_equal(nrow(results), 1)
})

test_that("select works", {
  results <- db_read_table(
                           table_name = "taxa_obs",
                           select = c("id", "scientific_name"),
                           limit = 1)
  testthat::expect_equal(nrow(results), 1)
  testthat::expect_equal(ncol(results), 2)
})

test_that("escape special char", {
  results <- db_read_table(
    table_name = "taxa_obs",
    scientific_name = c("Leptasterias (Hexasterias) polaris", "Dryobates villosus")
  )
  testthat::expect_true(nrow(results) > 0)
  testthat::expect_true(!is.null(results))
})