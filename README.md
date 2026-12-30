# Biogeographic and spatial drivers of predatory fish assemblages on isolated seamount reefs in the Coral Sea

Code analysing how the abundance, species richness and composition of predatory fishes vary among remote Coral Sea reefs with:

- **Biogeography:** distance to the Coral Triangle and to the Great Barrier Reef
- **Isolation and size:** reef area within 100 km, and the area of the reef itself
- **Habitat:** benthic complexity, and its interaction with reef size

The data are 538 ROV transects from the outer slopes of 13 reefs (33 sites), surveyed between 2021 and 2023 from near the surface to 100 m. Depth patterns are analysed separately in [CoralSeaROVPredsDepth](https://github.com/bjcresswell/CoralSeaROVPredsDepth).

## Running the analysis

From the project root, in the RStudio console:

```r
source("code/run_all.R")
```

or in a terminal with Quarto on the path (or `QUARTO_PATH` set):

```sh
Rscript code/run_all.R
```

This wrangles the raw data, then renders each analysis in order. Rendered reports are written next to their source files and figures to `output/`. To run a single document, first run `code/wrangling/diw_rawdata.R`, then any model `_FIT` or `_HABGEO` script before the `_RESULTS` and `_FIGS` scripts that use it.

| Folder | Contents |
|---|---|
| `code/wrangling` | Builds the analysis tables from the raw data |
| `code/abundance` | Predator abundance models (`ABUN_*`) |
| `code/species_rich` | Predator species richness models (`SR_*`) |
| `code/composition` | Multivariate composition models (`boral`) |
| `code/mapping` | Study area map |
| `code/*.R` | Shared packages, plot theme and helper functions |

## Requirements

- R, with the packages listed in `code/packages.R` and at the top of the composition and mapping scripts, plus `here`, `quarto`, `HDInterval`, `loo`, `insight`, `cowplot` and `magick`
- [CmdStan](https://mc-stan.org/cmdstanr/) (model fitting) and [JAGS](https://mcmc-jags.sourceforge.io/) (composition models)
- Quarto, and a LaTeX installation for the PDF report

## Data

Data are not held in this repository; they will be archived on FigShare with a DOI on publication. The pipeline expects:

```
data/Rdata/fish_raw.Rdata        fish observations
data/Rdata/rmetadata_raw.Rdata   transect metadata
data/reef_biogeo.xlsx            reef-level biogeographic variables
data/reef_locs.csv               reef label positions (map)
data/North_Pointer.jpg           north arrow (map)
data/3dgbr_geomorph/shape/       reef and shelf shapefiles (map)
```

## Contact

For further information about the project please contact [Ben Cresswell](mailto:benjamin.cresswell@jcu.edu.au).
