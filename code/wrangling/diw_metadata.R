## Transect metadata
# Sourced by diw_rawdata.R. Builds `rmetadata`: one row per outer-reef transect


# Reef-level biogeographic parameters
reef_biogeo <- read_excel(here::here("data/reef_biogeo.xlsx"), 2) |>
  mutate_if(is.character, as.factor)

# Raw transect metadata (local copy of the FigShare file)
load(here::here("data/Rdata/rmetadata_raw.Rdata"))


rmetadata <- rmetadata_raw |>
  filter(Situation != "inner") |>   # Only keep transects on the outside of reefs
  droplevels() |>
  mutate(T_ID = paste(Survey, Site, Survey_Day, Dive_No, Transect, sep = "-")) |>
  mutate(Depth = factor(case_when(Depth_m < 31 ~ 'Shallow',
                                  Depth_m >= 31 & Depth_m < 61 ~ 'Upper',
                                  Depth_m >= 61 ~ 'Lower'))) |>
  mutate(Depth = fct_relevel(Depth, c("Shallow", "Upper"))) |>
  mutate(Site_Depth = factor(paste(Site, Depth, sep = "_"))) |>
  left_join(reef_biogeo) |>
  mutate_if(is.character, as.factor) |>
  mutate(Region = fct_relevel(Region, "Far_North", "North")) |>  # N-S order in figures
  mutate(Reef_1 = fct_reorder(Reef_1, desc(Site_lat))) |>       # N-S order in figures
  mutate(Zone = factor(      # Marine park protection status
    case_when(
      Reef_1 == "Bougainville" & Site_long < 147.108883 & Site_lat > -15.495 |
        Reef_1 == "Marion" & Site_lat < -19.118333 |
        Reef_1 == "Kenn" & Site_lat < -21.215283 |
        Reef_1 == "Ashmore" |
        Reef_1 == "Boot" |
        Reef_1 == "Diamond Islets" |
        Reef_1 == "Flinders" |
        Reef_1 == "Frederick" |
        Reef_1 == "Heralds Surprise" |
        Reef_1 == "Holmes" |
        Reef_1 == "Saumarez" |
        Reef_1 == "Willis" |
        Reef_1 == "Wreck"
      ~ "HPZ", .default = "NTMR")))

save(rmetadata, file = here::here("data/Rdata/rmetadata.Rdata"))
