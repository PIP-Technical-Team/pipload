# Set of functions to interact with PIP data.

load_pip_data Load data from pip repository. find_pip_data Finds data
available. load_pip_release_inventory Loads pip inventory for
corresponding release. load_pip_master_inventory Loads pip master
inventory for corresponding release. check_pip_id_name checks that pip
id_name is correct (INTERNAL)

## Usage

``` r
load_pip_data(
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
  metadata = FALSE
)

find_pip_data(
  latest_year = FALSE,
  where = c("release", "master"),
  verbose = getOption("pipload.verbose"),
  latest_version = FALSE,
  vermast = NULL,
  veralt = NULL,
  collection = NULL,
  ...
)

load_pip_release_inventory(
  version = NULL,
  verbose = getOption("pipload.verbose"),
  format = "qs2",
  fields = character(0)
)

load_pip_master_inventory(
  format = "qs2",
  version = NULL,
  verbose = getOption("pipload.verbose"),
  fields = character(0)
)

check_pip_id_name(id_name)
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

- metadata:

  logical: If TRUE, it will load metadata instead of data. Default is
  FALSE

- ...:

  Just the following: country_code, year, survey, welfare_type,and
  module. They work exactly the same as the ones in load_pip_data

- fields:

  Character vector of metadata field names to extract from each survey's
  stored metadata artifact and add as columns. Passed to
  [`pip_inv_enrich()`](https://pip-technical-team.github.io/pipload/reference/pip_inv_enrich.md).
  Default is `character(0)` (no enrichment). Example:
  `fields = "reporting_level"` adds the reporting level from each
  survey's metadata.

## Value

data.table with pip data. Note: one of `country_code` or `id_name` must
be provided.

filtered data table from inventory

data.table with PIP inventory for the current release

data.table with PIP master inventory

character with id_name

## Details

**where** specifies *where* to find data. It could be at the release
level or at the master level. Release refers to the surveys specified in
the Price Framework data of each release. Master refers to all the pip
cleaned data

## Examples

``` r
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(release = lr$release,
                              identity = lr$identity,
                              verbose = FALSE)

# Using id_name
load_pip_data(id_name = "BOL_2022_EH_INC_ALL")
} # }
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(release = lr$release,
                              identity = lr$identity,
                              verbose = FALSE)

# Find data
find_pip_data(country_code = "BOL")

# Latest year in EACH module
find_pip_data(country_code = "BOL", latest_year = TRUE)
} # }
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(release = lr$release,
                              identity = lr$identity,
                              verbose = FALSE)
load_pip_release_inventory()
} # }
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(release = lr$release,
                              identity = lr$identity,
                              verbose = FALSE)
load_pip_master_inventory()
} # }
if (FALSE) { # \dontrun{
check_pip_id_name("AGO_2000_HBS_CON_GPWG.qs2")
check_pip_id_name("AGO_2000_HBS_CON_GPWG")
} # }
```
