# Load any auxiliary data

Load any auxiliary data

## Usage

``` r
pip_load_aux(
  measure,
  version = NULL,
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  maindir = getOption("pipload.working_dir"),
  filename = measure,
  file_to_load = lifecycle::deprecated(),
  apply_label = TRUE,
  verbose = getOption("pipload.verbose"),
  preferred_format = NULL
)
```

## Arguments

- measure:

  character: Measure to be used. e.g., "cpi" or "ppp". It can't be
  `NULL` anymore as it requires a main auxiliary directory

- version:

  An integer or a quoted directive. "available": displays list of
  available versions for `measure`. "select"\|"pick"\|"choose": allows
  user to select the vintage of `measure`. if the integer is a zero or a
  negative number (e.g., `-1`), `pip_load_aux` will load that number of
  versions before the most recent version available. So, if `0`, it
  loads the current version. If `-1`, it will load the version before
  the current, `-2` loads two versions before the current one, and so
  on. If it is a positive number, it must be quoted (as character) and
  in the form "%Y%m%d%H%M%S". If "00", it load the most recent version
  of the data (similar to `version = 0` or `version = NULL` or
  `version = "0"`). The difference is that `"00"` load the most recent
  version of the vintage folder, rather than the current version in the
  dynamic folder. Thus, attribute "version" in `attr(dd, "version")` is
  the actual version of the most recent vintage of the file rather that
  `attr(dd, "version")` equal to "current", which is the default. Option
  "00" is useful for vintage control

- root_dir:

  character: root directory of the PIP data

- maindir:

  character: main directory. By default it uses
  `getOption("pipload.working_dir")`

- filename:

  character: name of file if different from `measure`. Default is
  `measure`

- file_to_load:

  **\[deprecated\]** `file_to_load` has been superseded for a more
  convenient combination of `filename` and `msrdir`. Now, it defaults to
  `filename`

- apply_label:

  logical: if TRUE, predefined labels will apply to data loaded using
  `file_to_load` argument. Default TRUE. Tip: change to FALSE if the
  main structure of data has changed and labels have not been updated

- verbose:

  logical: whether to display message. Default is TRUE

- preferred_format:

  character: preferred format. default is "fst".

## Value

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
# Load CPI
cpi <- pip_load_aux("cpi")

# load PPP
ppp <- pip_load_aux("ppp")

# Load GDP
gdp <- pip_load_aux("gdp")

measure <- "cpi"
av      <- pip_load_aux(measure, version = "available")
head(av)
df      <- pip_load_aux(measure, version = av[1])
head(df)
df      <- pip_load_aux(measure, version = -1)
head(df)
df      <- pip_load_aux(measure, version = "pick")
} # }
```
