test_that("get observations works", {
  results <- get_observations(limit = 10)
  testthat::expect_type(results, "list")
  testthat::expect_true("sf" %in% class(results))
  testthat::expect_true(nrow(results) == 10)
})

test_that("combining filters works", {
  # year_obs is passed through `...` on purpose: it must not be dropped
  # by the named `year` argument being NULL
  results <- get_observations(year_obs = 2021, id_taxa_obs = 983253, id_datasets = "4fa7b334-ce0d-4e88-aaae-2e0c138d049e", limit = 10)
  testthat::expect_true(nrow(results) > 1)
  testthat::expect_true(all(results$year_obs == 2021))
  testthat::expect_true(all(results$id_taxa_obs == 983253))
  testthat::expect_true(all(results$id_datasets == "4fa7b334-ce0d-4e88-aaae-2e0c138d049e"))
})

test_that("filter by id_observations works", {
  sample <- get_observations(year = 2021, limit = 2)
  results <- get_observations(id_observations = sample$id_observations)
  testthat::expect_setequal(results$id_observations, sample$id_observations)
})

test_that("get_taxa() ids can be passed to get_observations()", {
  taxa <- get_taxa(scientific_name = "Cyanocitta cristata")
  results <- get_observations(id_taxa_obs = taxa$id_taxa_obs, limit = 10)
  testthat::expect_true(nrow(results) > 0)
  testthat::expect_true(all(results$id_taxa_obs %in% taxa$id_taxa_obs))
})

test_that("no geometry", {
  results <- get_observations(limit = 10, geometry = FALSE)
  testthat::expect_type(results, "list")
  testthat::expect_false("sf" %in% class(results))
  testthat::expect_true(nrow(results) == 10)
  testthat::expect_false(any(grepl("^geom", names(results))))
})

test_that("no geometry with a user select returns only the selected columns", {
  results <- get_observations(limit = 10, geometry = FALSE, select = c("id_observations", "year_obs"))
  testthat::expect_false("sf" %in% class(results))
  testthat::expect_setequal(names(results), c("id_observations", "year_obs"))
})

# Test with id_regions as parameter
test_that("get observations with id_regions works", {
  results <- get_observations(id_regions = 858284, year = 2013, limit = 10)
  testthat::expect_true(nrow(results) > 1)
  testthat::expect_true(all(results$year_obs == 2013))
})

test_that("id_regions without geometry returns a tibble", {
  results <- get_observations(id_regions = 858284, year = 2013, limit = 10, geometry = FALSE)
  testthat::expect_false("sf" %in% class(results))
  testthat::expect_false(any(grepl("^geom", names(results))))
  testthat::expect_equal(nrow(results), 10)
})

test_that("get_regions() ids can be passed to get_observations()", {
  regions <- get_regions(id_regions = 858284, geometry = FALSE)
  from_df <- get_observations(id_regions = regions$id_regions, year = 2013, limit = 10)
  from_id <- get_observations(id_regions = 858284, year = 2013, limit = 10)
  testthat::expect_true(nrow(from_df) > 0)
  testthat::expect_setequal(from_df$id_observations, from_id$id_observations)
})

# Polygon filter
sherbrooke <- sf::st_as_sfc(sf::st_bbox(
  c(xmin = -72.0, ymin = 45.35, xmax = -71.8, ymax = 45.45), crs = 4326
))

test_that("polygon returns only observations inside it", {
  results <- get_observations(polygon = sherbrooke, year = 2020, limit = 100)
  testthat::expect_true("sf" %in% class(results))
  testthat::expect_equal(nrow(results), 100)

  # Planar check, like PostGIS. With s2, edges are great circles and points
  # close to the boundary can fall outside.
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)))
  testthat::expect_true(all(lengths(sf::st_intersects(results, sherbrooke)) > 0))
})

test_that("polygon in another CRS gives the same observations", {
  results_wgs <- get_observations(polygon = sherbrooke, year = 2020, limit = 100)
  results_lcc <- get_observations(polygon = sf::st_transform(sherbrooke, 32198), year = 2020, limit = 100)
  testthat::expect_setequal(results_lcc$id_observations, results_wgs$id_observations)
})

test_that("polygon without limit fetches every page without duplicates", {
  results <- get_observations(polygon = sherbrooke, year = 2020, month_obs = 6)
  testthat::expect_true(nrow(results) > 0)
  testthat::expect_equal(anyDuplicated(results$id_observations), 0)
})

test_that("polygon combines with other filters", {
  sample <- get_observations(polygon = sherbrooke, year = 2020, limit = 1)
  taxon <- sample$id_taxa_obs[1]

  results <- get_observations(polygon = sherbrooke, year = 2020, id_taxa_obs = taxon, limit = 50)
  testthat::expect_true(nrow(results) > 0)
  testthat::expect_true(all(results$id_taxa_obs == taxon))
  testthat::expect_true(all(results$year_obs == 2020))
})

test_that("polygon without geometry returns a tibble", {
  results <- get_observations(polygon = sherbrooke, year = 2020, limit = 10, geometry = FALSE)
  testthat::expect_false("sf" %in% class(results))
  testthat::expect_false(any(grepl("^geom", names(results))))
  testthat::expect_equal(nrow(results), 10)
})

test_that("polygon with no match returns an empty tibble", {
  atlantic <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = -40, ymin = 35, xmax = -39, ymax = 36), crs = 4326
  ))
  with_limit <- get_observations(polygon = atlantic, limit = 10)
  without_limit <- get_observations(polygon = atlantic)
  testthat::expect_s3_class(with_limit, "tbl_df")
  testthat::expect_equal(nrow(with_limit), 0)
  testthat::expect_equal(nrow(without_limit), 0)
})

# Input validation (these fail before any request is sent)
test_that("polygon and id_regions cannot be combined", {
  testthat::expect_error(
    get_observations(polygon = sherbrooke, id_regions = 858284),
    "not both"
  )
})

test_that("empty values are rejected", {
  testthat::expect_error(get_observations(id_taxa_obs = integer(0)), "empty value for id_taxa_obs")
  testthat::expect_error(get_observations(month_obs = NULL), "empty value for month_obs")

  # A NULL named argument must not be ignored when another filter is given
  testthat::expect_error(get_observations(id_observations = NULL, year = 2020), "empty value for id_observations")
  testthat::expect_error(get_observations(id_taxa_obs = NULL, year = 2020), "empty value for id_taxa_obs")
  testthat::expect_error(get_observations(id_datasets = NULL, year = 2020), "empty value for id_datasets")
  testthat::expect_error(get_observations(year = NULL, id_taxa_obs = 983253), "empty value for year$")
  testthat::expect_error(get_observations(id_regions = NULL, year = 2020), "empty value for id_regions")
  testthat::expect_error(get_observations(polygon = NULL, year = 2020), "empty value for polygon")
})

test_that("NA values are rejected", {
  testthat::expect_error(get_observations(year = NA), "NA value in year$")
  testthat::expect_error(get_observations(id_regions = c(858284, NA)), "NA value in id_regions")
  testthat::expect_error(get_observations(year = 2020, month_obs = NA), "NA value in month_obs")

  # NA in the attributes of an sf polygon is fine
  polygon <- sf::st_sf(name = NA, geometry = sherbrooke)
  testthat::expect_no_error(check_inputs(list(polygon = polygon), "polygon"))
})

test_that("wrong argument types are rejected", {
  testthat::expect_error(get_observations(id_taxa_obs = "983253"), "must be numeric")
})

test_that("calling without any filter or limit is rejected", {
  testthat::expect_error(get_observations(), "at least one filter")
  testthat::expect_error(get_observations(geometry = FALSE), "at least one filter")
})

test_that("a user order is kept, with id_observations to break ties", {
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

  httr2::with_mocked_responses(mock, get_observations(id_taxa_obs = 1))
  testthat::expect_equal(orders(), "id_observations")

  urls <- character()
  httr2::with_mocked_responses(mock, get_observations(id_taxa_obs = 1, order = c("year_obs", "month_obs.desc")))
  testthat::expect_equal(orders(), "year_obs,month_obs.desc,id_observations")
})

test_that("a user select is kept without geometry, for every type of request", {
  # Mocked, nothing is sent: records the URL of every request (count and pages)
  urls <- character()
  mock <- function(req) {
    urls <<- c(urls, req$url)
    httr2::response(200, headers = list("content-type" = "application/json", "Content-Range" = "0-0/1"),
                    body = charToRaw("[]"))
  }
  columns <- c("id_observations", "year_obs")
  httr2::with_mocked_responses(mock, {
    get_observations(year = 2020, geometry = FALSE, select = columns)
    get_observations(year = 2020, geometry = FALSE, select = columns, id_regions = 858284)
    get_observations(year = 2020, geometry = FALSE, select = columns, polygon = sherbrooke)
  })
  # Any other request, e.g. the one listing the columns, would have no select
  selects <- unique(lapply(unname(urls), \(u) httr2::url_parse(u)$query$select))
  testthat::expect_equal(selects, list("id_observations,year_obs"))
})

test_that("dot-prefixed arguments are rejected", {
  testthat::expect_error(get_observations(id_taxa_obs = 929577, .page_limit = 100), "unsupported argument")
  testthat::expect_error(get_observations(polygon = sherbrooke, .token = "secret"), "unsupported argument")
})
