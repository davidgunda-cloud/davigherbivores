DaviGherbivores Analysis
========================

An analysis app for RStudio. You add files exported from the DaviGherbivores app,
and every analysis that fits the data fills in automatically.

START
1. Unzip this folder somewhere on your laptop (for example Documents).
2. Open Start_here.R in RStudio and click "Source" (top right of the script).
   The first time, R installs the packages it needs (internet, a few minutes).
3. The app opens in your browser. Click "Browse" and add your files.

WHICH FILES
- Export CSV            (Records screen in the app) -> plant records and animal signs
- Availability sheet    (Records screen, or your own Plants_Availability Excel file)
- Phenology sheet       (Records screen, or your own Phenology Excel file)
- Lab results sheet     (templates/Lab_results_template.xlsx)
- Morphology sheet      (templates/Morphology_template.xlsx)
- NDVI per point       (SITE_monthly_NDVI_per_point.csv from the Earth Engine script)
You can add several files at once, also from different sites and seasons.

ANALYSES (one tab each)
- Overview               records per site, season and data type
- Species preference     browse rate per species, Jacobs' index D, chi-square test, binomial GLM
- Height classes         % shoots browsed per height class with 95% CI, species x class map,
                         preference by shoots, binomial GLMM (plot and species as random effects)
- Phenology              share of "Yes" per phenophase and species, green cover classes,
                         link between green cover and browsing (Spearman correlation)
- Sites and seasons      % browsed per site and season, binomial GLM
- Parts eaten            which plant parts were eaten
- Animal signs           signs per animal and site, plot occupancy, dung freshness
- Plant traits           traits of browsed vs. unbrowsed plants (Wilcoxon tests)
- Browsing and animals   browsing vs animal signs / camera-trap events, plot by plot
- Tanzania vs Hungary    browsing compared between the two countries
- Maps and NDVI          plot maps (NDVI or % browsed), browsing vs NDVI, monthly NDVI,
                         QGIS point layer download
- Lab & morphology       lab (nutrition) and morphology traits of preferred vs. other species
                         (Wilcoxon tests, Spearman correlation with Jacobs' index); templates folder
Each tab has buttons to download its table (CSV) and figure (PNG, 300 dpi, for the thesis).
Use the Site and Season filters on the left to look at one site or season.

ADD YOUR OWN ANALYSIS (plug-in)
Every .R file in the "plugins" folder becomes a tab. To add one, copy
plugins/_NEW_PLUGIN_TEMPLATE.txt, rename the copy to e.g. 80_my_analysis.R, edit it,
and restart the app. To hide an analysis, move its file out of the plugins folder.

NOTE ON STATISTICS
The models are a sound starting point, not a final thesis analysis. Check model
assumptions and the choice of random effects with your supervisor before publishing.
