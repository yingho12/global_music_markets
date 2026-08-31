# Global Hits, Local Differences

An interactive R Shiny visualisation exploring how Spotify music markets differ across countries.

The project looks at three main areas: music style, local artist presence, and the behaviour of older songs in the charts.

## Overview

I compared 10 music markets:

- Australia
- Brazil
- France
- Germany
- India
- Japan
- Mexico
- Nigeria
- Taiwan
- United States

The main question was whether global music streaming makes different markets more similar, or whether local differences are still visible.

The visualisation lets users select countries from a world map and compare them across different views.

## Main Features

- Interactive country selection using a Leaflet world map
- Linked charts that update when the selected countries change
- Style profiles across different music markets
- Local vs international artist comparisons
- Older-song and re-entry patterns
- Top 10 vs ranks 11–50 comparisons
- Full-period and single-month views
- Hover tooltips for additional details

## Main Findings

The analysis showed that music markets still have clear differences even though streaming is global.

Some examples include:

- Japan has a stronger Asian pop presence
- Taiwan shows a stronger K-pop presence
- Mexico has a strong Latin/regional music profile
- The share of local artists varies a lot between countries
- Older songs return and remain visible in charts differently across markets

## Tech Stack

- R
- R Shiny
- tidyverse
- Leaflet
- Plotly
- lubridate

## Data

The project uses Spotify chart data together with MusicBrainz artist metadata.

Main sources:

- Kaggle: Top Spotify Songs in 73 Countries
- MusicBrainz
- Spotify Charts for selected record checks

The processed dataset used by the Shiny app is not included in this repository because of its file size.

## Running the App

The app requires the following R packages:

```r
install.packages(c(
  "shiny",
  "tidyverse",
  "lubridate",
  "leaflet",
  "plotly",
  "scales"
))
```

The prepared dataset should be placed at:

```text
data/analysis_dataset_ready.csv
```

Then open `app.R` in RStudio and click **Run App**, or run:

```r
shiny::runApp()
```
