# Load auxiliary data from PIP aux_data folder

Load auxiliary data from PIP aux_data folder

## Usage

``` r
load_aux_data(
  measure,
  version = NULL,
  format = "qs2",
  verbose = getOption("pipload.verbose", TRUE),
  ppp_defaults = TRUE
)
```

## Arguments

- measure:

  Character. Name of the measure to load, e.g., "cpi" or "ppp".

- version:

  Version selector. See
  [`pip_read()`](https://pip-technical-team.github.io/pipload/reference/pip_read.md)
  for semantics.

- format:

  Character. Format in which the artifact was saved (default "qs2").

- verbose:

  Logical. Whether to print loading messages.

- ppp_defaults:

  Logical. If TRUE and measure == "ppp", only default PPP years are
  returned.

## Value

data.table or object saved as artifact.
