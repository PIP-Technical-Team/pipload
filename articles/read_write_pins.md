# Read and write versioned PIP artifacts

[`pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.md)
stores a versioned object with **stamp**. Initialize a temporary root
with an alias to try the workflow on a small vector.

``` r

root <- tempfile("pipload-")
dir.create(root)
stamp::st_init(root, alias = "pipload_example")
```

    ## ✔ stamp initialized
    ##   alias: pipload_example
    ##   root: /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570
    ##   state: /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570/.stamp

``` r

pipload::pip_write(1:5, id = "example", alias = "pipload_example")
```

    ## ✔ Saved [qs2] → /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570/example.qs2 @ version
    ##   b6b22575fcf17ebb

``` r

pipload::pip_read("example", alias = "pipload_example")
```

    ## ℹ Loading example.qs2 (version = latest)

    ## Warning: No primary key recorded for /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570/example.qs2.
    ## ℹ You can add one with `st_add_pk()`.

    ## ✔ Loaded [qs2] ←
    ## /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570/example.qs2

    ## [1] 1 2 3 4 5

Save a new value under the same ID. Use `version = "available"` to
inspect its history or `version = -1` to read the preceding version.

``` r

pipload::pip_write(1:10, id = "example", alias = "pipload_example")
```

    ## ✔ Saved [qs2] → /tmp/Rtmpk7mfhl/pipload-1d9e5c16a570/example.qs2 @ version
    ##   553e8cc0156b1444

``` r

pipload::pip_read("example", version = "available", alias = "pipload_example")
```

    ##          version_id      artifact_id     content_hash code_hash size_bytes
    ##              <char>           <char>           <char>    <char>      <num>
    ## 1: 553e8cc0156b1444 067a0df5470daaa4 d05c077697f1cb58      <NA>        158
    ## 2: b6b22575fcf17ebb 067a0df5470daaa4 22d3b38cda882378      <NA>        153
    ##                     created_at sidecar_format vintage
    ##                         <char>         <char>   <num>
    ## 1: 2026-12-18T13:00:21.476387Z           json       0
    ## 2: 2026-12-18T13:00:21.291890Z           json      -1

``` r

pipload::pip_read("example", version = -1, alias = "pipload_example")
```

    ## ℹ Loading example.qs2 (version = -1)
    ## ✔ Loaded ← example.qs2 @ b6b22575fcf17ebb [qs2]

    ## [1] 1 2 3 4 5
