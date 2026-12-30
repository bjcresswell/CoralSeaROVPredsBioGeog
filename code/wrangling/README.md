# Wrangling notes

`diw_rawdata.R` is the entry point (it sources `diw_metadata.R`). It combines the ROV fish observations with transect and reef-level metadata and saves:

| File | Contents |
|---|---|
| `rmetadata.Rdata` | Transect metadata |
| `preds.Rdata` | Predator observations (transects with none are kept as zeros) |
| `predsum.Rdata` | Predator abundance per transect |
| `tid_sr_obs.Rda` | Observed predator species richness per transect |

## Exclusion of lagoon transects
Lagoon (inner reef) transects are removed early, as these add only noise to the data. This needs a supporting reference, but it is an established concept. Only reefs with outer-reef transects remain, which drops Marion, Chilcott, Frederick and Saumarez, leaving 538 transects on 13 reefs.

## Sampling balance
Sampling is unbalanced, a result of the opportunistic and weather dependent nature of the project. A few reefs have very few transects (Wreck 3, Boot 3, Kenn 4) and are retained.

## Variables

### Response variables
1. Abundance of predators per transect (`No_Preds`)
2. Observed predator species richness per transect (`ObsRich`)
3. Community composition (species by site)

### Predictors
- `dCT`, `dGBR`: distance to the nearest edge of the Coral Triangle and of the Great Barrier Reef (km)
- `Reef_1_Area`: outer reef slope area (km²)
- `Reef_100`: outer reef slope area within 100 km (km²), plus 1
- `Benthic_Complexity`: transect-level structural complexity score (0-5)

### Random effects
The univariate models use `Site` as a random intercept. Nesting site within reef did not improve the species richness model.
