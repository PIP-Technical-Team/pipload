# Merge auxiliary PIP tables

Merge auxiliary PIP tables

## Usage

``` r
pip_merge_aux(
  tables = c("cpi", "ppp"),
  ppp_year = 2017,
  branch = c("DEV", "PROD", "main"),
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  maindir = pip_create_globals(root_dir)$PIP_DATA_DIR,
  ...
)
```

## Arguments

- tables:

  character: name of auxiliary tables available in
  [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)

- ppp_year:

  numeric: PPP round year

- branch:

  character: data branch to load from. One of `"DEV"`, `"PROD"`, or
  `"main"`. Default is `"DEV"`.

- root_dir:

  character: root directory of the PIP data

- maindir:

  character: main directory. By default it uses
  `getOption("pipload.working_dir")`

- ...:

  Other arguments passed on to
  [`base::merge()`](https://rdrr.io/r/base/merge.html). Yet, it actually
  uses the merge S3 method for data.table

## Value

data.table

## Examples

``` r
if (FALSE) { # \dontrun{
pip_merge_aux()
} # }
```
