# Find and load PIP data in R

pipload · Data pipeline

Locate surveys and inventories, then load available microdata, cache
files and supporting inputs into an R session.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipload/reference/index.md)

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

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
