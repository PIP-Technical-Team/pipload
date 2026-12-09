# Enrich a PIP inventory with fields from per-survey metadata

For each `pip_id` in `inv`, loads the corresponding metadata artifact
directly from its versioned path on disk (bypassing stamp version
resolution) and expands the requested fields as new columns. Only fields
in the whitelist are accepted; see `fields` below.

## Usage

``` r
pip_inv_enrich(inv, fields = character(0))
```

## Arguments

- inv:

  A `data.table` containing the PIP inventory. Must have `pip_id` and
  `path_metadata` columns. The `path_metadata` column is present in
  inventories loaded via
  [`load_pip_release_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
  or
  [`load_pip_master_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md).
  If it is absent, the function aborts with an informative error.

  If a `version_id_metadata` column is present, the exact versioned
  artifact is read (`path_metadata/versions/<version_id>/artifact`).
  Rows where `version_id_metadata` is `NA` have no saved metadata and
  receive `NA` for all requested fields.

- fields:

  Character vector of metadata field names to add as columns. Fields
  already present as columns in `inv` are skipped with an informational
  message (no overwrite). Must be a subset of the following valid
  fields:

  **Scalar fields** (add one column each): `"gd_type"`,
  `"reporting_level"`, `"ppp_data_level"`, `"cpi_data_level"`,
  `"gdp_data_level"`, `"pce_data_level"`, `"pop_data_level"`,
  `"aux_data_levels"`, `"distribution_type"`

  **Vector fields** (expand into multiple wide columns):

  - `"cpi"` — columns named `cpi_<YYYY>_<area>` (e.g. `cpi_2005_rural`)

  - `"ppp"` — columns use existing names as-is (e.g.
    `ppp_2011_02_02_national`)

  - `"pop"`, `"gdp"`, `"pce"` — columns named `<field>_<area>` when the
    embedded year matches `surveyid_year` (e.g. `pop_rural`); when the
    year differs, the full element name is kept (`pop_2019_national`)
    and a `<field>_year` column is added.

## Value

A `data.table` identical to the input `inv` with the requested columns
appended. The number of rows is unchanged. Vector fields may add many
columns (up to one per unique area × year combination across all
surveys); surveys lacking a particular element receive `NA`.

## Details

This function is called automatically by
[`load_pip_release_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
and
[`load_pip_master_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
when their `fields` argument is non-empty. By default no enrichment is
performed.

**Fast path**: metadata is read directly via
[`qs2::qs_read()`](https://rdrr.io/pkg/qs2/man/qs_read.html) using the
versioned file path from the inventory, avoiding stamp's per-artifact
version resolution overhead (~5ms/file vs ~90ms/file).

**No overwrite**: fields found as existing columns in `inv` are skipped
with an informational message. To force refresh, remove the columns
first.

## Note

When `version_id_metadata` is `NA` for a survey, it means no metadata
artifact was saved for it during the pipeline run. This is unexpected
and should be investigated — check the pipeline output for that `pip_id`
to understand why it was not produced.

## See also

[`load_pip_release_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md),
[`load_pip_master_inventory()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)

## Examples

``` r
if (FALSE) { # \dontrun{
inv <- load_pip_master_inventory(fields = "reporting_level")

# Enrich after loading with a vector field:
raw_inv <- load_pip_master_inventory()
enriched <- pip_inv_enrich(raw_inv, fields = c("reporting_level", "cpi"))
# Results in columns: reporting_level, cpi_2005_rural, cpi_2011_urban, ...
} # }
```
