# Inset globe for the study map. Sourced by CS_ROV_preds_mapping.qmd
# Based on https://stackoverflow.com/questions/70756215
# and https://gist.github.com/rafapereirabr/26965dd851debad32ad2e659024ba451

library(sf)
library(giscoR) # for the countries dataset

# Projection used for the polygons & ocean background
crs_string <- "+proj=ortho +lon_0=145 +lat_0=-10"

# Background for the globe - centre buffered by earth radius
ocean <- st_point(x = c(0,0)) %>%
  st_buffer(dist = 6371000) %>%
  st_sfc(crs = crs_string)

world <- gisco_countries_2024 %>%
  st_transform(crs = crs_string)

# Highlight Australia
world$fill_color <- ifelse(world$ISO3_CODE == "AUS", "interesting", "dull")

globe <-
  ggplot(data = world) +
  geom_sf(data = ocean, fill = "grey90") + # background first
  geom_sf(aes(fill = fill_color), colour = NA) + # now land over the oceans
  geom_rect(aes(xmin = 143.5, xmax = 147.9, ymin = -16.1, ymax = -13.4), color = "red", fill = NA) +
  scale_fill_manual(values = c("interesting" = "grey40", "dull" = "grey60"), guide = "none") +
  coord_sf() +
  theme_void()
