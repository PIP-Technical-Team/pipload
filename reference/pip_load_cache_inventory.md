# Load cache inventory

Load cache inventory

## Usage

``` r
pip_load_cache_inventory(
  root_dir = Sys.getenv("PIP_ROOT_DIR"),
  pipedir = pipfun::pip_create_globals(root_dir)$PIP_PIPE_DIR,
  tool = c("pc", "PC", "TB", "tb"),
  version = NULL
)
```

## Arguments

- root_dir:

  character: root directory of the PIP project

- pipedir:

  character: directory of the pipeline

- tool:

  character: Either "PC" for Poverty calculator or "TB" for table maker

- version:

  character: version of data in the form `yyyy_xx_xx_[PROD|INT|TEST]`.
  Default is the most recent PROD version
