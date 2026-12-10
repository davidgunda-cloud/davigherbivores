# DaviGherbivores Analysis

An R Shiny app for analysing ungulate browsing on woody and herbaceous plants. It is the analysis companion of the **DaviGherbivores** field data-collection app, and is developed by Daud Mathew Gunda (ORCID [0000-0001-8459-3592](https://orcid.org/0000-0001-8459-3592)) as part of a PhD study on ungulate vegetation use in Tanzania (Makuyuni Wildlife Park, Arusha National Park) and Hungary (Valkó Forest).

You add the data files exported from the field app, or your own Excel sheets in the same layout, and every analysis that fits the data fills in automatically. Tables and publication-quality figures (PNG, 300 dpi) can be downloaded from each analysis.

## Analyses

| Tab | What it does |
|---|---|
| Overview | Records per site, season and data type |
| Species preference | Browse rate per species, Jacobs' selectivity index D, chi-square test, binomial GLM |
| Height classes | % of shoots browsed per height class (0–50, 50–100, 100–150, 150–200 cm) with 95% CI; species × height class map; preference by shoots; binomial GLMM with plot (and species) as random effects, likelihood-ratio test, odds ratios; Firth's bias-reduced regression for classes without browsing |
| Phenology | Share of “Yes” per phenophase and species (USA-NPN style questions), green leaf cover classes, green cover vs browsing |
| Sites and seasons | % browsed per site and season, binomial GLM |
| Parts eaten | Which plant parts are eaten |
| Animal signs | Signs per animal and site, plot occupancy, dung freshness |
| Plant traits | Per-plant morphology of browsed vs unbrowsed plants (Wilcoxon tests) |
| Browsing and animals | Plot-by-plot link between browsing and animal signs or camera-trap events (per 100 trap-nights); Spearman correlations with Benjamini–Hochberg adjustment |
| Tanzania vs Hungary | Overall browsing, families/genera, height classes and plant parts compared between countries |
| Maps and NDVI | Maps of the plots coloured by Sentinel-2 NDVI or % browsed (with scale bar), browsing vs NDVI per plot (binomial GLMM), monthly NDVI curves with the fieldwork period shaded, site greenness vs browsing; QGIS-ready point layer |
| Lab & morphology | Nutritional (lab) and morphological traits of preferred vs other species, and their correlation with Jacobs D. Cellulose, hemicellulose, lignin (% of NDF), lignin:N and protein:NDF ratios are calculated automatically from NDF, ADF, ADL and crude protein |

## Input files

- **Export CSV** from the DaviGherbivores app: plant records and animal signs
- **Availability sheet**: shoots available and browsed per species and height class
- **Phenology sheet**: phenophase questions and green leaf cover class per plant
- **Lab results** and **Morphology** sheets: see the `templates` folder
- **Signs** and **Camera** sheets: see the `templates` folder
- **NDVI per point** CSV files made by the Earth Engine script (`SITE_monthly_NDVI_per_point.csv`)

CSV and Excel files both work, including CSV files saved by Excel on Windows (semicolons, non-UTF-8 characters).

## Installation and use

1. Install [R](https://cran.r-project.org) (4.3 or later) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. Download this repository (**Code › Download ZIP**) and unzip it.
3. Open `Start_here.R` in RStudio and click **Source**, or type `source("Start_here.R")` in the Console.
   Missing packages (shiny, ggplot2, dplyr, tidyr, readr, readxl, lme4, brglm2) are installed the first time.
4. The app opens in your browser. Add your data files with **Browse…**.

## Structure

```
Start_here.R      starts the app (installs packages if needed)
app.R             the app: layout, file upload, filters, tabs
R/read_data.R     reads and standardises the input files
R/helpers.R       shared statistics and plotting helpers
plugins/          one file per analysis tab
templates/        Excel templates for lab and morphology data
```

## Adding an analysis

Every `.R` file in `plugins/` becomes a tab. Copy `plugins/_NEW_PLUGIN_TEMPLATE.txt`, rename it (e.g. `90_my_analysis.R`), edit it and restart the app. The number in the file name sets the tab order.

## Data

This repository contains code only. Research data are not stored here.

## Citation

If you use this software, please cite it as:

> Gunda, D. M. (2026). *DaviGherbivores Analysis: an R Shiny app for analysing ungulate browsing data* (version 5.6) [Computer software]. https://github.com/davidgunda-cloud/davigherbivores-analysis

## Note on statistics

The models are a sound starting point, not a final analysis. Check model assumptions and the choice of random effects before publishing.
