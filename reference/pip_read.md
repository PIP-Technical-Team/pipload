# Read a versioned artifact (wrapper around stamp)

Load a versioned artifact previously saved with
[`pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.md).
This function delegates to the stamp package for version discovery and
loading, while providing a small convenient API for the package.

## Usage

``` r
pip_read(
  id,
  format = "qs2",
  version = NULL,
  alias = NULL,
  verbose = getOption("pipload.verbose")
)
```

## Arguments

- id:

  Character. Artifact name or path (e.g., "myfile" or
  "data/myfile.qs2"). Can include directory structure; format extension
  is optional.

- format:

  Character. File format to read, e.g. `"qs2"` (default) or `"fst"`.
  Must match the extension of the stored artifact.

- version:

  An integer or a quoted directive. Retrieve a specific version of an
  artifact. See details in the function body for supported directives.

- alias:

  Optional character. Passed to stamp functions (`st_versions`,
  `st_load`) to specify the stamp root; forwarded as-is. `NULL`
  (default) means use the default stamp root.

- verbose:

  Logical. Whether to print status messages (informational only).

## Value

The loaded R object (the artifact content), or a `data.table` of
available versions when `version = "available"`.

## Details

The `version` argument supports the following behaviours:

- `NULL` (default): loads the most recent version available.

- negative integers (e.g., `-1`): load older versions relative to
  latest.

- a specific version ID (character): load that version directly.

- `"select"` / `"pick"` / `"choose"`: interactive selection (interactive
  sessions only).

- `"available"`: return a `data.table` with version metadata and a
  computed `vintage` column describing relative age.

This function intentionally does not call
[`stamp::st_init()`](https://randrescastaneda.github.io/stamp/reference/st_init.html);
callers should initialize the stamp root (optionally with an `alias`)
before calling `pip_read()` so that storage is deterministic and
testable.

## Examples

``` r
if (interactive()) {
  # Initialize a local root and use pip_write/pip_read normally
  tmp <- fs::path_temp("my_project")
  fs::dir_create(tmp)
  stamp::st_init(tmp, alias = "my_project")
  pip_write(1:3, id = "example", alias = "my_project")
  pip_read("example", alias = "my_project")
}
```
