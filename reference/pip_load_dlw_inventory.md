# Prepare DatalibWeb inventory

takes dlw inventory in csv form in the official folder structure and
format it to be included in the pipeline. The original csv file is
updated each time the dlw inventory is updated

## Usage

``` r
pip_load_dlw_inventory(
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  dlw_dir = pipfun::pip_create_globals(root_dir)$DLW_RAW_DIR,
  verbose = getOption("pipload.verbose")
)
```

## Arguments

- root_dir:

  character: root directory of the PIP data

- dlw_dir:

  character: path of datalibweb raw data

- verbose:

  logical: If TRUE, display loading messages. Default is option
  "pipload.verbose"

## Value

data.table

## Examples

``` r
pip_load_dlw_inventory()
#> ! root_dir is not defined. Directory paths will lack network-drive root
#> directory
#> Error in pip_load_dlw_inventory(): File does not exists
#> ✖ /DLW-RAW/_Inventory/dlw_inventory.fst not found.
#> ℹ check connection or pipload globals
```
