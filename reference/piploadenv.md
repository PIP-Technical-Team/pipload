# .piploadenv environment

.piploadenv environment

Get function: Returns the entire .piploadenv environment

Get for a specific key from .piploadenv

Setter function: Assign a value in .piploadenv

## Usage

``` r
get_piploadenv()

get_from_piploadenv(key, verbose = FALSE)

set_in_piploadenv(key, value, verbose = FALSE)
```

## Arguments

- key:

  A character string representing the key

- verbose:

  logical: if TRUE display information.

- value:

  The value to store in .piploadenv

## Value

The .piploadenv environment

The value associated with the key in .piploadenv

The assigned value (invisibly)

## Examples

``` r
env <- get_piploadenv()
set_in_piploadenv("example_key", 42)
get_from_piploadenv("example_key") # returns 42
#> [1] 42
set_in_piploadenv("example_key", 42)
```
