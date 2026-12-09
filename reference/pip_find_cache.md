# Find cache data based on patterns

Find cache data based on patterns

## Usage

``` r
pip_find_cache(
  country = NULL,
  year = NULL,
  survey_acronym = NULL,
  data_level = NULL,
  welfare_type = NULL,
  source = NULL,
  version = NULL,
  tool = c("PC", "pc", "tb", "TB"),
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  pipedir = pipfun::pip_create_globals(root_dir)$PIP_PIPE_DIR,
  verbose = getOption("pipload.verbose")
)
```

## Arguments

- country:

  character: vector of ISO3 country codes.

- year:

  numeric: survey year

- survey_acronym:

  character: Survey acronym

- data_level:

  character: either "D1" for national, "D2" for urban/rural, "D3" for
  subnational

- welfare_type:

  character: Either "CON" for consumption or "INC" for income

- source:

  character: Source of data. It could be `GPWG`, `HIST`, `GROUP`,
  `synth`, `BIN`, and `ALL`. The latter is used only in Table Maker.

- version:

  character: version of data in the form `yyyy_xx_xx_[PROD|INT|TEST]`.
  Default is the most recent PROD version

- tool:

  character: PIP tool in which data will be used. It could be `PC` for
  Poverty Calculator or `TB` for Table Maker. Others will be added

- root_dir:

  character: root directory of the PIP data

- pipedir:

  charater: directory of pipeline. Default is
  `pipfun::pip_create_globals(root_dir)$PIP_PIPE_DIR`

- verbose:

  logical: If TRUE, display informative messages. Default TRUE

## Value

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
pip_find_cache()
} # }
```
