# Load all auxiliary files in memory

Load all auxiliary files in memory

## Usage

``` r
pip_load_all_aux(
  replace = NULL,
  aux = c("cpi", "ppp", "pfw", "pop", "gdm"),
  branch = c("DEV", "PROD", "main"),
  aux_names = aux,
  envir = globalenv(),
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  maindir = pipfun::pip_create_globals(root_dir)$PIP_DATA_DIR,
  version = NULL,
  apply_label = TRUE,
  verbose = getOption("pipload.verbose"),
  preferred_format = NULL
)
```

## Arguments

- replace:

  logical or NULL. Whether to replace objects in `envir`

- aux:

  character: auxiliary files to load. Default is c("cpi", "ppp", "pfw",
  "pop", "gdm", "gdp", "pce"). If "all", all auxiliary frame will be
  loaded in memory

- branch:

  character: data branch to load from. One of `"DEV"`, `"PROD"`, or
  `"main"`. Default is `"DEV"`.

- aux_names:

  character of the same length of `aux`. Names of objects to be loaded.
  default is `aux`

- envir:

  environment where the data frame will be allocated. Default is
  [`globalenv()`](https://rdrr.io/r/base/environment.html)

- root_dir:

  character: root directory of the PIP data

- maindir:

  character: main directory. By default it uses
  `getOption("pipload.working_dir")`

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

- apply_label:

  logical: if TRUE, predefined labels will apply to data loaded using
  `file_to_load` argument. Default TRUE. Tip: change to FALSE if the
  main structure of data has changed and labels have not been updated

- verbose:

  logical: whether to display message. Default is TRUE

- preferred_format:

  character: preferred format. default is "fst".

## Value

invisible TRUE
