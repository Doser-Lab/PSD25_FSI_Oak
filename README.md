# Multi-scale demographic analysis reveals divergent trajectories for oak species across the eastern United States

[Michelle Pretorius](https://www.doserlab.com/)<sup>1</sup>, Maya Shaver<sup>1</sup>, [Lance A. Vickers](https://orcid.org/0009-0006-9025-0434)<sup>2</sup>, [Jeffrey W. Doser](https://www.doserlab.com/)<sup>1</sup>

<sup>1</sup> Department of Forestry and Environmental Resources, North Carolina State University, Raleigh, NC, USA <br>
<sup>2</sup> Department of Forestry and Natural Resources, University of Kentucky, Lexington, KY, USA

Please contact the first author for questions: Michelle Pretorius (mpretor@ncsu.edu)

## R Shiny web application

We created an R Shiny web application to encourage further exploration of spatial patterns in FSI beyond the results presented in our manuscript. The application is freely available at: **<https://michellepretorius-oak-fsi-app.share.connect.posit.cloud/>**

## Abstract

Oaks (*Quercus* spp.) are fundamental species in eastern United States forests, yet concerns persist about regeneration failure and long-term canopy replacement. We used a quarter century (~1999–2025) of U.S. Forest Service Forest Inventory and Analysis (FIA) data from >50,000 plots across 37 states to quantify spatially explicit oak population dynamics for 26 species. We estimated population change using the Forest Stability Index (FSI), a standardized demographic metric describing average annual change in relative live tree density while accounting for stand development, and summarized FSI across multiple ecological strata and species-specific size classes. Population dynamics were highly heterogeneous across species. Eight species exhibited significant region-wide expansion (including several bottomland and generalist taxa), seven species exhibited significant decline (all xeric, upland-associated species), and eleven species showed no detectable region-wide change. Size-class analyses revealed widespread shifts in diameter structure, including evidence of recruitment bottlenecks for several common upland species where declines were concentrated in small-to-mid size-classes while the largest size classes were stable or increasing. Spatial stratification highlighted localized hot spots of expansion and decline, indicating that broad regional trends mask substantial within-range variation. Together, these results suggest that contemporary oak change across the eastern U.S. is driven more by habitat associations and context-dependent constraints on recruitment than by subgenus-wide responses. Our species and scale-specific FSI estimates provide a data-driven basis for prioritizing management interventions, identifying areas of greatest concern, and tailoring restoration strategies to local ecological settings.

## Software Requirements

This analysis was conducted using R (version 4.6.0). To ensure reproducibility, we used the following package versions:

+ `rFIA`: 1.2.1
+ `dplyr`: 1.2.1
+ `stringr`: 1.6.0

All FIA data were downloaded on **25 November 2026**.

## Repository structure

### [code/](/code/)

> Scripts are numbered in the order they should be run. The `01*` scripts were run on NC State's Hazel HPC cluster; each has a matching `*_submit.sh` LSF job script.

| File | Description |
|---|---|
| `00_add_fsi_groups.R` | Prepares FIA database before FSI is calculated. (1) Assigns each live tree of the 26 study species to a species-specific size class (`SPSC`): diameter percentiles calculated within species and site class, binned into deciles (0.05, 0.15, …, 0.95). (2) Adds ecological province (`ECOPROVCD`) and division (`ECODIVCD`) codes to the plot table, derived from each plot's ecological subsection code. |
| `01a_run_FSI_region.R` | Calculates region-wide FSI for each species across all 37 states, and saves model coefficients (`results/betas.rds`), which are reused by all other `01*` scripts. |
| `01c_run_FSI_size.R` | FSI for each species by size class (`SPSC`). |
| `01d_run_FSI_ECOSUBCD.R` | FSI for each species by ecological subsection (`ECOSUBCD`). |
| `01e_run_FSI_ECOPROV.R` | FSI for each species by ecological province (`ECOPROVCD`). |
| `01f_run_FSI_ECOPROV_size.R` | FSI for each species by ecological province × size class.|
| `01a_submit.sh` … `01f_submit.sh` | LSF batch scripts for running the matching `01*` script on HPC cluster. |
| `02_summary.R` | Loads all FSI results, summarizes them, and generates the manuscript figures. |
| `prep_data_shiny.R` | Combines the FSI results with the ecoregion shapefiles and trait table into the data files used by the Shiny app (`oak_shinyapp/oak-fsi-app/data/`). |

### [data/](/data/)

> **FIA data are not included** in this repository because of their size (~50 GB). They can be downloaded with `rFIA::getFIA()` and/or are publicly available from the [USDA Forest Service FIA DataMart](https://research.fs.usda.gov/products/dataandtools/fia-datamart).

| File / folder | Description |
|---|---|
| `USGS_Ecoregions/` | USDA Forest Service ECOMAP (2007) shapefiles of ecological provinces, sections, and subsections, used for mapping FSI. |
| `trait_summary_workbook.xlsx` | Oak species trait summary (subgenus, habitat class, fire/shade/drought tolerance), used for the Shiny app's trait table and filters. |

### [results/](/results/)

| Folder / file | Contents |
|---|---|
| `betas.rds` | FSI model coefficients shared by all FSI calculations. |
| `FSI-Regional/` | Region-wide FSI per species (`*_fsi_reg.rda`). |
| `FSI-SizeClass/` | FSI per species × size class (`*_fsi_sc.rda`). |
| `FSI-ECOSUB/` | FSI per species × ecological subsection (`*_fsi_ecosub.rda`). |
| `FSI-ECOPROV/` | FSI per species × ecological province (`*_fsi_ecoprov.rda`). |
| `FSI-ECOPROV-size/` | FSI per species × ecological province × size class (`*_fsi_ecoprov_size.rda`). |


### [figures/](/figures/)

All figures are generated by `code/02_summary.R`.


### [oak_shinyapp/](/oak_shinyapp/)

| File / folder | Description |
|---|---|
| `setup_and_run.R` | Installs any missing packages and launches the app locally. |
| `oak-fsi-app/app.R` | Main app file: page layout, sidebar navigation, and module wiring. |
| `oak-fsi-app/global.R` | Loads the app data and defines shared settings: color palettes, species common names, and helper functions. |
| `oak-fsi-app/R/mod_home.R` | Home tab: title, authors, abstract, how-to guide, terminology, and references. |
| `oak-fsi-app/R/mod_overview.R` | Species overview: region-wide % FSI for all species (interactive version of Figure 1). |
| `oak-fsi-app/R/mod_size.R` | Size class: % FSI by size class per species, plus a cross-species comparison at selected size classes. |
| `oak-fsi-app/R/mod_ecosub.R` | Subsection maps: per-species % FSI maps by ecological subsection, and maps of the number of expanding/declining species. |
| `oak-fsi-app/R/mod_ecoprov.R` | Province maps: per-species % FSI maps by ecological province. |
| `oak-fsi-app/R/mod_traits.R` | Trait table: sortable, downloadable table of FSI results and species traits. |
| `oak-fsi-app/data/` | Pre-processed `.rds` files created by `code/prep_data_shiny.R`. |
| `oak-fsi-app/www/` | Static assets (logo). |

## Acknowledgements

We acknowledge the computing resources provided by North Carolina State University High Performance Computing Shared Core Research Facility (RRID:SCR_022168).