# Load and find data from dlw repository

load_dlw_data loads data from dlw. find_dlw_data Find data available in
DLW data board. load_dlw_gmd_inventory loads inventory of GMD data from
DLW. load_dlw_gmd_log loads GMD log of GMD from DLW. load_gmd_valid_inv
loads GMD validated inventory. load_gmd_valid_log loads GMD validation
workflow log. load_gmd_valid_report loads GMD validation report.

## Usage

``` r
load_dlw_data(
  country_code = NULL,
  surveyid_year = NULL,
  survey_acronym = NULL,
  vermast = NULL,
  veralt = NULL,
  collection = "GMD",
  module = "GPWG",
  latest_version = TRUE,
  latest_year = FALSE,
  id_name = NULL,
  version = NULL,
  format = "qs2",
  verbose = getOption("pipload.verbose")
)

find_dlw_data(
  dir = NULL,
  latest_version = TRUE,
  latest_year = FALSE,
  verbose = getOption("pipload.verbose"),
  ...
)

check_dlw_id_name(id_name)

load_dlw_gmd_inventory(verbose = getOption("pipload.verbose"))

load_dlw_gmd_log(verbose = getOption("pipload.verbose"))

load_gmd_valid_inv(verbose = getOption("pipload.verbose"))

load_gmd_valid_log(verbose = getOption("pipload.verbose"))

load_gmd_valid_report(verbose = getOption("pipload.verbose"))
```

## Arguments

- country_code:

  Character: country ISO 3 code.

- surveyid_year:

  numeric: four digit year

- survey_acronym:

  character: survey acronym

- vermast:

  character: Version of the master data in the form "vXX" where X is a
  number of two digits like "01" or "02".

- veralt:

  character: Version of the alternative data in the form "vXX" where X
  is a number of two digits like "01" or "02".

- collection:

  character: It should always be "GMD"

- module:

  character: module of GMD collection (e.g., ALL, GPWG, L). Default is
  GPWG

- latest_version:

  logical: If TRUE and `vermast` and `veralt` are NULL, it will use the
  most recent version of the data for a particular year.

- latest_year:

  logical: If `TRUE` and `year` is NULL, it retrieves the most recent
  year. Otherwise, it will return the calls for all the years available.
  This is the default.

- id_name:

  id name of dlw data

- version:

  An integer or a quoted directive. Retrieve a specific version of an
  artifact. See details in the function body for supported directives.

- format:

  Character. File format to read, e.g. `"qs2"` (default) or `"fst"`.
  Must match the extension of the stored artifact.

- verbose:

  logical. If TRUE display information. Default is option
  "pipload.verbose"

- dir:

  dir from `pipfun::get_pip_folders(folder = "dlw_data")`

- ...:

  Just the following: country_code, year, module, survey, vermast,
  veralt, collection, module. They work exactly the same as the ones in
  load_dlw_data

## Value

data table with dlw data

data from with filter data

character with id_name

load_dlw_gmd_inventory data.table with inventory of GMD data from DLW

load_dlw_gmd_log data.table with log of retrieval process from DLW

load_gmd_valid_inv data.table with inventory of validated GMD data

load_gmd_valid_log data.table with log of GMD validated workflow

load_gmd_valid_report data.table with validation report data

## Examples

``` r
if (FALSE) { # \dontrun{
lr <- pipfun::get_latest_pip_release()
pipfun::setup_working_release(release = lr$release,
                              identity = lr$identity,
                              verbose = FALSE)

# Using id_name
load_dlw_data(id_name = "HRV_2011_EU-SILC_V01_M_V04_A_GMD_GPWG.qs2")

# without ext also works
load_dlw_data(id_name = "HRV_2011_EU-SILC_V01_M_V04_A_GMD_GPWG")

# country and year
load_dlw_data(country_code = "HRV", year = 2011)

# Find data
find_dlw_data(country_code = "HRV")

# Latest year in EACH module
find_dlw_data(country_code = "HRV", latest_year = TRUE)
} # }
check_dlw_id_name("HRV_2011_EU-SILC_V01_M_V04_A_GMD_GPWG.qs2")
check_dlw_id_name("HRV_2011_EU-SILC_V01_m_V04_a_GMD_GPWG.fst")
if (FALSE) { # \dontrun{
load_dlw_gmd_inventory()
} # }
if (FALSE) { # \dontrun{
load_dlw_gmd_log()
} # }
if (FALSE) { # \dontrun{
load_gmd_valid_inv()
} # }
if (FALSE) { # \dontrun{
load_gmd_valid_log()
} # }
if (FALSE) { # \dontrun{
load_gmd_valid_report()
} # }
```
