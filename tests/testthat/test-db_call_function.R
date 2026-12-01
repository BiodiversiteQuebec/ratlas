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

test_that("paginated function call fetches every page without duplicates", {
  sherbrooke <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = -72.0, ymin = 45.35, xmax = -71.8, ymax = 45.45), crs = 4326
  ))
  results <- db_call_function("filter_observations_wkt", schema = "api",
                              wkt = as_wkt_polygon(sherbrooke),
                              .filters = list(year_obs = 2020, month_obs = 6,
                                              select = "id_observations",
                                              order = "id_observations"),
                              .paginate = TRUE, .page_limit = 100)
  expect_true(nrow(results) > 100)
  expect_equal(anyDuplicated(results$id_observations), 0)
})
