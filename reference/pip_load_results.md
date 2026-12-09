# Load PIP pre-calculated data sets

Load PIP pre-calculated data sets

## Usage

``` r
pip_load_results(
  output = NULL,
  country = NULL,
  year = NULL,
  tool = c("PC", "TB"),
  type = c("dataframe", "list"),
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  verbose = getOption("pipload.verbose"),
  vintage = c("latest", "prod")
)
```

## Arguments

- output:

  character: name of the output file

- country:

  character: vector of ISO3 country codes.

- year:

  numeric: survey year

- tool:

  character: PIP tool in which data will be used. It could be `PC` for
  Poverty Calculator or `TB` for Table Maker. Others will be added

- type:

  character: Either `dataframe` or `list`. Defaults is `dataframe`.

- root_dir:

  character: root directory of the PIP data

- verbose:

  logical: If TRUE, display informative messages. Default TRUE

- vintage:

  character: name of output folder. It could be "latest", "new", or any
  other name. if it is "latest" (default), the most recent version
  available in the vintage directory of the form "%Y%m%d" will be used.
  If it is "new", a new folder with a name of the form "%Y%m%d" will be
  created. All the names will be coerced to lower cases

## Value

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
pip_load_results("interpolated_means")
} # }
```
