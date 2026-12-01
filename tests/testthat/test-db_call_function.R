test_that("read function data works", {
  function_name <- "obs_summary"
  schema <- "atlas_api"
  output_flatten <- FALSE

  data <- db_call_function(function_name, schema, output_flatten)
  expect_true(nrow(data) > 0)
})

test_that("read function data works with filter", {
  function_name <- "obs_summary"
  schema <- "atlas_api"
  output_flatten <- FALSE
  id_regions <- 749
  region_type <- "admin"

  data <- db_call_function(function_name, schema, output_flatten,
                           region_fid = id_regions,
                           region_type = region_type)
  expect_true(nrow(data) > 0)
})

test_that("limit is applied on non-paginated calls", {
  data <- db_call_function("get_taxa_from_group", schema = "api",
                           taxa_group_short = "AMPHIBIANS",
                           .filters = list(limit = 5))
  expect_equal(nrow(data), 5)
})
