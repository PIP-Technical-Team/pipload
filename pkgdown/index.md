<div class="pip-hero"><p class="pip-kicker">pipload · Data pipeline</p><h1>Find and load PIP data in R</h1><p class="pip-intro">Locate surveys and inventories, then load available microdata, cache files and supporting inputs into an R session.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

## Start here

With a configured release and access to its data store, look up available survey versions before loading one. Replace the country, survey year and acronym with an entry in your inventory.

```r
surveys <- pipload::load_pip_release_inventory()
head(surveys)
survey <- pipload::load_pip_data(
  country_code = country, surveyid_year = year, survey_acronym = acronym
)
names(survey)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="reference/load_pip_data.html">Prepared survey data</a></h3><p>Find a survey and load a version from the release or master inventory.</p></div>
<div class="pip-card"><h3><a href="reference/load_dlw_data.html">DataLibWeb inputs</a></h3><p>Locate raw inputs and their inventories.</p></div>
<div class="pip-card"><h3><a href="reference/load_aux_data.html">Auxiliary tables</a></h3><p>Load reference data used alongside survey records.</p></div>
</div>

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
