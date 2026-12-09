# Find and load PIP data in R

pipload · Data pipeline

Locate surveys and inventories, then load available microdata, cache
files and supporting inputs into an R session.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipload/reference/index.md)

Start here when you know the survey or release you want and need to
locate the correct version. Use the release inventory to see what is
available, then load a survey or auxiliary table. See the [versioned
artifacts
guide](https://pip-technical-team.github.io/pipload/articles/read_write_pins.md)
to read an older version or save a new one.

## Installation

Install pipfun and stamp alongside pipload. The inventory and survey
readers also need access to the configured PIP data store.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak(c(
  "PIP-Technical-Team/pipload@PROD",
  "PIP-Technical-Team/pipfun@PROD",
  "randrescastaneda/stamp"
), dependencies = NA)
library(pipload)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

With a configured release and access to its data store, look up
available survey versions before loading one. Replace the country,
survey year and acronym with an entry in your inventory.

``` r

surveys <- pipload::load_pip_release_inventory()
head(surveys)
survey <- pipload::load_pip_data(
  country_code = country, surveyid_year = year, survey_acronym = acronym
)
names(survey)
```

## Guides and reference

### [Prepared survey data](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)

Find a survey and load a version from the release or master inventory.

### [DataLibWeb inputs](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)

Locate raw inputs and their inventories.

### [Auxiliary tables](https://pip-technical-team.github.io/pipload/reference/load_aux_data.md)

Load reference data used alongside survey records.

## Where it fits

pipload connects prepared data to the R code that consumes it. Its
inventories and artifact readers help downstream code use the intended
version.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
