#' Get observations
#'
#' The function downloads and returns either an sf or tibble containing
#' observations with a single record per row. At least one filter or a
#' `limit` is required, as the atlas contains too many observations to
#' download them all at once.
#' The function filters returned records by attributes corresponding to atlas
#' table columns specified as parameters (ie. `id_observations`, `year`,
#' `id_taxa_obs`, `id_datasets`, `id_variables`, `etc`) with accepted values
#' either being scalar or vector for single or multiple records.
#'
#' @param id_observations Optional. `integer` scalar or vector. Returns a dataframe for the
#' observation with the specified id
#' @param year Optional. `integer` scalar or vector. Returns a dataframe for
#' the observations related to the specified `year`
#' @param id_datasets Optional. `uuid` scalar or vector. Returns a dataframe for
#' the observations related to the specified `id_datasets`
#' @param id_taxa_obs Optional. `integer` scalar or vector. Returns a dataframe
#' for the taxa_obs record related to the value
#' @param id_regions Optional. `integer` scalar or vector. Returns observations
#' for the region with the specified id_regions
#' @param polygon Optional. `sf, sfc, bbox` objects accepted and a valid associated
#' CRS is required. Multiple features will be merged, and points on the boundaries
#' will be included with an intersect.
#' @param geometry Optional. `logical` default `TRUE`. If `TRUE`,
#' returns an `sf` object using the `geometry` column from the table. IF `FALSE`
#' returns a tibble.
#' @param ... Optional. scalar or vector. Returns a dataframe filtered by the
#' atlas `observations_public` table columns specified as parameter
#' (ie. `id_variables`, `month_obs`, `day_obs`)
#'
#' @return An `sf` object when `geometry = TRUE`, a `tibble` otherwise.
#' A 0-row `tibble` is returned when no observations match.
#' @examples
#' \dontrun{
#' taxa <- get_taxa(scientific_name = "Cyanocitta cristata")
#' obs <- get_observations(id_taxa_obs = taxa$id_taxa_obs, limit = 10)
#' }
#' @export

get_observations <- function(id_observations = NULL, year = NULL,
                             id_datasets = NULL, id_taxa_obs = NULL,
                             id_regions = NULL, polygon = NULL,
                             geometry = TRUE, ...) {

  # Only column filters are accepted in `...`, internal options (.page_limit, .token, ...) are not
  unsupported <- grep("^\\.", names(list(...)), value = TRUE)
  if (length(unsupported) > 0) stop("Bad input: unsupported argument(s): ", paste(unsupported, collapse = ", "))

  # Verify that conflicting parameters are not provided together
  if (!is.null(id_regions) && !is.null(polygon)) stop("Bad input: use either `id_regions` or `polygon`, not both")

  # Verify arguments type
  stopifnot(
    "Bad input: `id_observations` must be numeric"   = is.null(id_observations) || is.numeric(id_observations),
    "Bad input: `year` must be numeric"              = is.null(year) || is.numeric(year),
    "Bad input: `id_taxa_obs` must be numeric"       = is.null(id_taxa_obs) || is.numeric(id_taxa_obs),
    "Bad input: `id_regions` must be numeric"        = is.null(id_regions) || is.numeric(id_regions),
    "Bad input: `id_datasets` must be character"     = is.null(id_datasets) || is.character(id_datasets)
  )

  # Safeguard if any parameters are provided empty
  if (!missing(id_observations) && length(id_observations) == 0) stop("Bad input: empty value for id_observations")
  if (!missing(year) && length(year) == 0) stop("Bad input: empty value for year")
  if (!missing(id_datasets) && length(id_datasets) == 0) stop("Bad input: empty value for id_datasets")
  if (!missing(id_taxa_obs) && length(id_taxa_obs) == 0) stop("Bad input: empty value for id_taxa_obs")
  if (!missing(id_regions) && length(id_regions) == 0) stop("Bad input: empty value for id_regions")
  if (!missing(polygon) && length(polygon) == 0) stop("Bad input: empty value for polygon")

  # Build the filters
  filters <- list(...)
  if (!is.null(id_observations)) filters$id_observations <- id_observations
  if (!is.null(year)) filters$year_obs <- year
  if (!is.null(id_datasets)) filters$id_datasets <- id_datasets
  if (!is.null(id_taxa_obs)) filters$id_taxa_obs <- id_taxa_obs
  filters$order <- paste(c(filters$order, "id_observations"), collapse = ",")

  # Same safeguard for the filters given in `...`
  empty <- names(Filter(function(v) length(v) == 0, filters))
  if (length(empty) > 0) stop("Bad input: empty value for ", paste(empty, collapse = ", "))

  # Safeguard against downloading the whole table (~50M rows) by accident
  column_filters <- setdiff(names(filters), POSTGREST_QUERY_PARAMETERS)
  if (length(column_filters) == 0 && is.null(id_regions) && is.null(polygon) && is.null(filters$limit)) {
    stop("Bad input: provide at least one filter or a `limit` (e.g. `limit = 100` for a sample)")
  }

  if (!geometry && is.null(filters$select)) {
    sample <- db_read_table("observations_public", schema = "api", limit = 1)
    filters$select <- grep("^geom", colnames(sample), value = TRUE, invert = TRUE)
  }

  if (!is.null(polygon)) {
    db_call_function("filter_observations_wkt", schema = "api",
                     output_geometry = geometry,
                     wkt = as_wkt_polygon(polygon),
                     .filters = filters, .paginate = TRUE)
  } else if (!is.null(id_regions)) {
    db_call_function("filter_observations_region", schema = "api",
                     output_geometry = geometry,
                     region_fid = as.list(id_regions),
                     .filters = filters, .paginate = TRUE)
  } else {
    do.call(db_read_table, c(list(table_name = "observations_public", schema = "api",
                                  output_geometry = geometry), filters))
  }
}
