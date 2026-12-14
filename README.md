---
title: Population by area
emoji: 🗺️
colorFrom: green
colorTo: gray
sdk: docker
app_port: 7860
pinned: false
license: other
short_description: Sub-national population by area for FASTR.
---

# Population by area

Builds sub-national population estimates for any country and prepares the
FASTR platform's population import file.

For each area, the population is the UN national total for the year times the
area's share of people in the WorldPop map:

- **UN World Population Prospects** (Data Portal API): national totals by year,
  age and sex.
- **WorldPop** R2024B, 2020, 1 km: where people live. The shares are fixed at
  2020 for every year, so growth since 2020 that is faster in some areas than
  others is not captured.
- **geoBoundaries**: area outlines.

Population types: total, under 5, under 1, women 15 to 49, live births
(crude birth rate × total) and pregnancies (live births × a multiplier, 1.05 by
default).

The platform file uses the instance's own area names: upload a CSV with the
instance's `admin_area_2`, `admin_area_3`... columns and match each area.

## Running locally

```r
shiny::runApp()
```

Needs a UN WPP Data Portal key in `WPP_API_TOKEN` (in `.Renviron` or the
environment). From the command line:

```sh
Rscript run_population_pipeline.R ZMB
```

## Hosting

The Dockerfile runs on Render (web service, Docker runtime) or a Hugging Face
Space. Set `WPP_API_TOKEN` as a secret environment variable. A large country
with every population type needs about 1.5 GB of memory per build, so use an
instance with 4 GB.
