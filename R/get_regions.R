#' Get regions
#'
#' The function downloads and returns a list or dataframe containing geometries
#' and attributes for each requested region where a row corresponds to a region.
#' Regions are organized by type (ie. Ecological Region, Administrative Region,
#' and Hexagonal Grid) and each region type is organized by scale. It is
#' recommended to explore regions using the Biodiversité Québec Atlas web
#' application to determine the region type and scale of interest.
#'
#' IMPORTANT : Running the function without any parameters will return all
#' regions in the atlas. This can be a very large dataset and may take a long
#' time to download. It is recommended to use the `id_regions` parameter to return a
#' specific region or the `type` parameter to return a specific type of region.
#' It is also possible to exclude the geometry from the results by setting the
#' `geometry` parameter to `FALSE`.
#'
#' @param id_regions Optional. `integer` scalar or vector. Returns a dataframe
#' for the region with the specified id_regions
#' @param type Optional. `character` scalar or vector. Returns a dataframe
#' filtered by the atlas `regions` table column `type` specified as parameter.
#' Accepted values are `admin`, `hex`, `cadre_eco`, 'dom_bio', 'watershed' and 'protected'
#' @param scale Optional. `integer` scalar or vector. Returns a dataframe
#' for the region with the specified scale
#' @param geometry Optional. `boolean` which returns a sf object if TRUE
#' or a tibble if FALSE
#' @param ... Optional. scalar or vector. Returns a dataframe filtered by the
#' atlas `regions` table columns specified as parameter.
#'
#' @return An `sf` object when `geometry = TRUE`, a `tibble` otherwise.
#'
#' @export

get_regions <- function(
  id_regions = NULL,
  type = NULL,
  scale = NULL,
  geometry = TRUE,
  ...
) {
  # Safeguard if any parameters are provided empty
  if (!missing(id_regions) && length(id_regions) == 0) stop("Bad input: empty value for id_regions")
  if (!missing(type) && length(type) == 0) stop("Bad input: empty value for type")
  if (!missing(scale) && length(scale) == 0) stop("Bad input: empty value for scale")

  # Build the query
  query <- list(...)
  query$table_name <- "regions"
  query$schema <- "api"
  if (!is.null(id_regions)) query$id_regions <- id_regions
  if (!is.null(type)) query$type <- type
  if (!is.null(scale)) query$scale <- scale
  query$order <- paste(c(query$order, "id_regions"), collapse = ",")

  # Same safeguard for the filters given in `...`
  empty <- names(Filter(function(v) length(v) == 0, query))
  if (length(empty) > 0) stop("Bad input: empty value for ", paste(empty, collapse = ", "))

  if (geometry) {
    query$output_geometry <- TRUE
  } else {
    query$output_geometry <- FALSE
    query$select <- c("id_regions", "type", "name", "scale",
                      "scale_description_fr", "scale_description_en",
                      "updated_at", "id_datasets")
  }

  do.call(db_read_table, query)
}
