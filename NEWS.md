# ratlas 3.0.0

## Breaking changes

* Renaming of ids: id_observations, id_regions, id_datasets
* within_quebec deprecated, as only quebec observations are included
* get_timeseries() function removed
* db_read_table() and db_call_function() are now internal functions

## New features

* Spatial filtering of observations by custom polygon (#62)

## Minor improvements and fixes

* Stricter validation of input parameters.
* HTTP errors are now raised as typed httr2 conditions (e.g. `httr2_http_401`), and keep their status code even when the server returns a non-JSON body (e.g. a proxy error page).
* Single-value filters containing a comma, quote or parenthesis (e.g. `"Smith, John"`) no longer match nothing: values are now only quoted inside `in.(...)` lists.
* Paginated downloads keep consistent column types when a field is null on a whole page: with `geometry = TRUE`, such a column was silently converted to character, and nested fields could make the download fail.
* `get_regions()`, `get_datasets()` and `get_taxa(id_taxa_obs = )` now request rows in a stable order, so downloads split into several pages can no longer return duplicated or missing rows.
* `get_observations()` now keeps an `order` given by the user instead of ignoring it. In all four functions, the table key is added at the end of the order to break ties, and `order` can be a vector (e.g. `order = c("year_obs", "month_obs.desc")`).
* Updated tests to match the new endpoints.

# ratlas 2.1.2

* Last release before the NEWS file was introduced.
