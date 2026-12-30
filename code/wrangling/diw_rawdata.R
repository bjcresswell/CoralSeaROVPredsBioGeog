## Wrangle raw data - run this first
# Inputs (not held in git, see README):
#   data/Rdata/fish_raw.Rdata, data/Rdata/rmetadata_raw.Rdata, data/reef_biogeo.xlsx
# Outputs, all in data/Rdata:
#   rmetadata.Rdata   transect metadata
#   preds.Rdata       predator observations
#   predsum.Rdata     predator abundance per transect
#   tid_sr_obs.Rda    observed predator species richness per transect

source(here::here("code/packages.R"))

# Raw fish observations (local copy of the FigShare file)
load(here::here("data/Rdata/fish_raw.Rdata"))

source(here::here("code/wrangling/diw_metadata.R"))


# Combine observations with metadata, keeping transects with no observations
fish <- fish_raw |>
  full_join(rmetadata) |>
  filter(Situation != "inner") |>   # Get rid of any transect not on an outside reef
  droplevels() |>
  mutate(Reef_1 = fct_reorder(Reef_1, desc(Site_lat))) |>  # N-S order in figures
  mutate(Number = replace_na(Number, 0))


# Extract predator fishes, based on established criteria
preds <- fish |>
  filter(str_detect(Functional.Group, "pisc") |
           str_detect(Functional.Group, "carn") |
           str_detect(Trophic.Group, "pisc") |
           Family == "Carangidae" |     # Trevallies
           Family == "Scombridae" |     # Mackerels/tunas
           Family == "Lethrinidae" |    # Emperors
           Family == "Lutjanidae" |     # Snappers
           Family == "Haemulidae" |     # Grunts/sweetlips
           Family == "Sphyraenidae" |   # Barracudas
           Family == "Serranidae" |     # Groupers (anthias etc. removed below)
           Family == "Synodontidae" |   # Lizardfishes
           Family == "Epinephelidae" |  # Some of the groupers are listed under this family
           Family == "Carcharhinidae" | # Sharks
           Family == "Aulostomidae" |   # Trumpet fish
           Family == "Pinguipedidae" |  # Sandperches
           Binomial == "Cheilinus undulatus") |>  # The one large omnivore allowed in
  filter(Family != "Echeneidae" &        # Remoras
           Genus != "Pseudanthias" &     # Fairy basslets/anthias
           Genus != "Serranocirrhitus" &
           Genus != "Pyronotanthias" &
           Genus != "Liopropoma" &
           Genus != "Selar" &            # Planktivorous carangid
           Genus != "Chromis" &          # Listed under Serranidae in error
           !grepl("cleaner", Functional.Group)) |>  # Cleaner wrasse etc.
  full_join(rmetadata) |>                # Add back transects with no predators..
  mutate(Number = replace_na(Number, 0)) |>  # ..as zeros
  droplevels()


# Predator abundance per transect
predsum <- preds |>
  group_by(Reef_1, Reef_2, Site,
           Site_lat, Site_long,
           dCT, dGBR, Region,
           Reef_1_Area, Reef_100,
           Depth, Site_Depth,
           Aspect_descriptive, Aspect_scale,
           Temperature, Benthic_Complexity,
           Situation, Habitat, Zone,
           T_ID) |>
  summarise(No_Preds = sum(Number)) |>
  ungroup()


# Observed predator species richness per transect
# (no rarefaction needed when analysing at transect scale)
tid_sr_obs <- preds |>
  group_by(T_ID, Binomial) |>
  summarise(present = any(Number > 0), .groups = "drop") |>
  group_by(T_ID) |>
  summarise(ObsRich = sum(present), .groups = "drop") |>
  left_join(preds |>
              select(T_ID, Region, Reef_1, Site, Depth, Site_Depth,
                     dCT, dGBR, Reef_100, Reef_1_Area) |>
              distinct(),
            by = "T_ID") |>
  left_join(rmetadata |> select(T_ID, Benthic_Complexity), by = "T_ID")


# Every outer-reef transect should be represented exactly once
stopifnot(
  !anyNA(preds$Number),
  nrow(predsum) == nrow(rmetadata),
  nrow(tid_sr_obs) == nrow(rmetadata)
)

save(preds, file = here::here("data/Rdata/preds.Rdata"))
save(predsum, file = here::here("data/Rdata/predsum.Rdata"))
save(tid_sr_obs, file = here::here("data/Rdata/tid_sr_obs.Rda"))
