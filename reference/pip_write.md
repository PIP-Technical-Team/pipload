# Save an R object as a versioned artifact (wrapper around stamp)

Save an R object to a versioned artifact using the stamp package. This
wrapper provides a minimal, package-consistent API while forwarding the
heavy lifting (file layout, metadata, version ids) to stamp.

## Usage

``` r
pip_write(
  x,
  id,
  format = "qs2",
  metadata = list(),
  code = NULL,
  alias = NULL,
  pk = NULL,
  verbose = getOption("pipload.verbose"),
  ...
)
```

## Arguments

- x:

  The R object to save.

- id:

  Character. The artifact identifier or path (e.g., "myfile" or
  "data/myfile.qs2"). Can include directory structure; format extension
  is optional.

- format:

  Character. Format for serialization (`"qs2"`, `"rds"`, `"csv"`,
  `"fst"`, `"json"`). If `NULL`, the format is inferred from the file
  extension or stamp's defaults.

- metadata:

  Named list of additional metadata to store with the artifact.

- code:

  Optional function, expression, or character. Its hash is stored with
  the artifact. If `FALSE` (default), a new version is written only when
  the content or code has changed.

- alias:

  Optional character. Passed to
  [`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html)
  to specify the stamp root when saving; forwarded as-is. `NULL`
  (default) means use the default stamp root.

- pk:

  Optional primary key (passed to
  [`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html)
  when storing data frames).

- verbose:

  Logical. Whether to print status messages.

- ...:

  Additional arguments forwarded to
  [`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html).

## Value

Invisibly, the list returned by
[`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html)
including `path`, `metadata`, and `version_id`.

## Details

`pip_write()` intentionally does not initialize stamp roots. Callers
should call `stamp::st_init(dir, alias = ...)` prior to saving if they
wish to use a specific alias root. This keeps initialization explicit
and avoids surprising side effects during package function calls or
tests.

## Examples

``` r
if (interactive()) {
  tmp <- fs::path_temp("my_project_write")
  fs::dir_create(tmp)
  stamp::st_init(tmp, alias = "my_project_write")
  pip_write(mtcars[1:3, ], id = "data/cars.qs2", alias = "my_project_write")
}
```
