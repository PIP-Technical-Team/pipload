<div class="pip-hero"><p class="pip-kicker">pipload · Data pipeline</p><h1>Find and load PIP data in R</h1><p class="pip-intro">Locate surveys and inventories, then load available microdata, cache files and supporting inputs into an R session.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Start here when you know the survey or release you want and need to locate the correct version. Use the release inventory to see what is available, then load a survey or auxiliary table. See the [versioned artifacts guide](articles/read_write_pins.html) to read an older version or save a new one.

## Installation

Install pipfun and stamp alongside pipload. The inventory and survey readers also need access to the configured PIP data store.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak(c(
  "PIP-Technical-Team/pipload@PROD",
  "PIP-Technical-Team/pipfun@PROD",
  "randrescastaneda/stamp"
), dependencies = NA)
library(pipload)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipload connects prepared data to the R code that consumes it. Its inventories and artifact readers help downstream code use the intended version.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/" aria-current="page">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
