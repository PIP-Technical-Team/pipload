# Create global variables for PIP data management

**\[deprecated\]**

`pip_create_globals` is now available in the `pipfun` package.

## Usage

``` r
pip_create_globals(
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  out_dir = root_dir,
  vintage = NULL,
  clean = FALSE,
  verbose = getOption("pipload.verbose"),
  create_dir = FALSE
)
```

## Arguments

- root_dir:

  character: root directory of the PIP data

- out_dir:

  character: Output Directory. Default is `root_dir`

- vintage:

  character: name of output folder. It could be "latest", "new", or any
  other name. if it is "latest" (default), the most recent version
  available in the vintage directory of the form "%Y%m%d" will be used.
  If it is "new", a new folder with a name of the form "%Y%m%d" will be
  created. All the names will be coerced to lower cases

- clean:

  logical: if TRUE it cleans all empty directories that have been
  created by mistake. Default is FALSE.

- verbose:

  logical: display messages. Default is `getOption("pipload.verbose")`

- create_dir:

  logical: If TRUE creates output directory or any other directory that
  is part of the returned global and that does not exist. Otherwise it
  just returns the directory path **even if** the directory does not
  exist

## Value

list

## Examples

``` r
if (FALSE) { # \dontrun{
pipfun::pip_create_globals()
} # }
```
