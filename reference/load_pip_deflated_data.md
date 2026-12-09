# Load and deflate a PIP survey in a single call

Convenience wrapper that chains
[`load_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
and `pipdata::pd_deflation()`. All filtering arguments are forwarded to
[`load_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md);
the resulting survey data.table is then passed to
`pipdata::pd_deflation()`.

## Usage

``` r
load_pip_deflated_data(
  country_code = NULL,
  surveyid_year = NULL,
  survey_acronym = NULL,
  welfare_type = NULL,
  module = NULL,
  id_name = NULL,
  vermast = NULL,
  veralt = NULL,
  collection = NULL,
  latest_version = TRUE,
  latest_year = FALSE,
  where = c("release", "master"),
  version = NULL,
  verbose = getOption("pipload.verbose"),
  format = "qs2",
  cpi = NULL,
  ppp = NULL,
  pop = NULL
)
```

## Arguments

- country_code:

  Character: country ISO 3 code.

- surveyid_year:

  numeric: four digit year

- survey_acronym:

  character: survey acronym

- welfare_type:

  character: either "INC" for income or "CON" for consumption. This is
  only useul when there are two welfare types in the same year for the
  same country

- module:

  character: module of GMD collection (e.g., ALL, GPWG, L). Default is
  GPWG

- id_name:

  id name of pip data

- vermast:

  character: Version of the master data in the form "vXX" where X is a
  number of two digits like "01" or "02".

- veralt:

  character: Version of the alternative data in the form "vXX" where X
  is a number of two digits like "01" or "02".

- collection:

  character: It should always be "GMD"

- latest_version:

  logical: If TRUE and `vermast` and `veralt` are NULL, it will use the
  most recent version of the data given by stamp.

- latest_year:

  logical: If `TRUE` and `year` is NULL, it retrieves the most recent
  year. Otherwise, it will return the calls for all the years available.
  This is the default.

- where:

  character: Either "release" or "master". Se details.

- version:

  character: Specific data version to load; forwarded to `pip_read`.
  Default is `NULL` (latest if available).

- verbose:

  logical. If TRUE display information. Default is option
  "pipload.verbose"

- format:

  character: Data format to read (for example, `"qs2"`). Default is
  `"qs2"`.

- cpi:

  data.table or NULL. CPI table to override the default resolved by
  `pd_deflation()`. Passed directly to `pipdata::pd_deflation(cpi = )`.

- ppp:

  data.table or NULL. PPP table to override the default. Passed directly
  to `pipdata::pd_deflation(ppp = )`.

- pop:

  data.table or NULL. Population table to override the default. Passed
  directly to `pipdata::pd_deflation(pop = )`.

## Value

A data.table with the same structure as
[`load_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
output, with welfare variables deflated to real values. The S3 class
(`pipmd` or `pipgd`) is preserved.

## See also

[`load_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)

## Examples

``` r
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(
  release  = lr$release,
  identity = lr$identity,
  verbose  = FALSE
)

# Using id_name
load_pip_deflated_data(id_name = "BOL_2022_EH_INC_ALL")

# Using country + year filters
load_pip_deflated_data(country_code = "PRY", surveyid_year = 2018)
} # }
```
