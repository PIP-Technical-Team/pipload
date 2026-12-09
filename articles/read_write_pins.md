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
    ##   root: /tmp/RtmpkX302g/pipload-2041502c4d8f
    ##   state: /tmp/RtmpkX302g/pipload-2041502c4d8f/.stamp

``` r

pipload::pip_write(1:5, id = "example", alias = "pipload_example")
```

    ## ✔ Saved [qs2] → /tmp/RtmpkX302g/pipload-2041502c4d8f/example.qs2 @ version
    ##   9865c298affa9802

``` r

pipload::pip_read("example", alias = "pipload_example")
```

    ## ℹ Loading example.qs2 (version = latest)

    ## Warning: No primary key recorded for /tmp/RtmpkX302g/pipload-2041502c4d8f/example.qs2.
    ## ℹ You can add one with `st_add_pk()`.

    ## ✔ Loaded [qs2] ←
    ## /tmp/RtmpkX302g/pipload-2041502c4d8f/example.qs2

    ## [1] 1 2 3 4 5

Save a new value under the same ID. Use `version = "available"` to
inspect its history or `version = -1` to read the preceding version.

``` r

pipload::pip_write(1:10, id = "example", alias = "pipload_example")
```

    ## ✔ Saved [qs2] → /tmp/RtmpkX302g/pipload-2041502c4d8f/example.qs2 @ version
    ##   7ddbcff82f1c285a

``` r

pipload::pip_read("example", version = "available", alias = "pipload_example")
```

    ##          version_id      artifact_id     content_hash code_hash size_bytes
    ##              <char>           <char>           <char>    <char>      <num>
    ## 1: 7ddbcff82f1c285a 067a0df5470daaa4 d05c077697f1cb58      <NA>        158
    ## 2: 9865c298affa9802 067a0df5470daaa4 22d3b38cda882378      <NA>        153
    ##                     created_at sidecar_format vintage
    ##                         <char>         <char>   <num>
    ## 1: 2026-12-09T15:28:13.140460Z           json       0
    ## 2: 2026-12-09T15:28:12.956952Z           json      -1

``` r

pipload::pip_read("example", version = -1, alias = "pipload_example")
```

    ## ℹ Loading example.qs2 (version = -1)
    ## ✔ Loaded ← example.qs2 @ 9865c298affa9802 [qs2]

    ## [1] 1 2 3 4 5
