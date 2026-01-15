#--- Script details ------------------------------------------------------------
# Creation date: 07 August 2024
# Project:       clpinz-2024
# Author:        Nick Twort

library(tidyverse)
library(lubridate)
library(here)
library(janitor)
library(sf)
library(hknear)
library(hktools)
library(readxl)
library(glue)
library(leaflet)
library(leaflegend)
library(mapview)
library(leaflet.extras)
library(officer)

source("source/helpers.R")

locations <- tibble(
  id = c(
    "paradise",
    "bawarchi",
    "satya",
    "3"
  ),
  name = c(
    "Paradise Restaurant",
    "Bawarchi Restaurant",
    "Satya Restaurant",
    "Deccan Aroma"
  ),
  lat = c(
    -36.89297464354063,
    -36.89153750720145,
    -36.89136299478801,
    -36.88811078283406
  ),
  lng = c(
    174.73632312067957,
    174.73625282770823,
    174.73624273393358,
    174.73722397979822
  ),
  colour = hktools::hk_colours_new[1:4]
)

#--- Import data ---------------------------------------------------------------

# List the cel files available
cel <- hk_list_near()

cel_id <- cel$file
names(cel_id) <- cel$batch_id

# Read those files in
raw_data <- map_dfr(cel_id, hknear:::hk_read_near_raw, .id = "file") %>% 
  filter(!is.na(common_evening_lat),
         !is.na(common_evening_long))

trunc_data <- raw_data

# Stats on proportions
bind_rows(
  raw_data |> mutate(type = "full"),
  trunc_data |> mutate(type = "trunc")
) |>
  group_by(type) |> 
  summarise(
    devices = n_distinct(hashed_ubermedia_id),
    visits = sum(visits)
  ) |> 
  mutate(across(-type, list("prop_kept" = \(x) x / max(x))))

# Split up the datafiles and save back out to disk
hknear:::hk_export_near_raw(trunc_data) #will overwrite existing files

datafiles <- list.files("data/processed/", "near_", full.names = TRUE) |> 
  str_subset("polygon", negate = TRUE)

for (datafile in datafiles) {
  hk_process_near(datafile) |> 
    hk_save_near_polygon()
}


map_centre <- tibble(lat = -36.890486684339145, lng = 174.73668805237088)

#--- List of stores ------------------------------------------------------------

full_shortlist <- locations |> 
  rename(store_name = name, latitude = lat, longitude = lng) |> 
  mutate(
    group = store_name,
    data_file = glue("data/processed/near_polygon_{id}_all.rds")
  ) |> 
  mutate(size1 = "70%", size2 = "75%", size3 = "80%") |> 
  pivot_longer(names_to = NULL, values_to = "size", cols = size1:size3)

shortlist <- full_shortlist

all_ids <- full_shortlist |>  
  pull(id) |> 
  unique()

data <- pmap_dfr(select(full_shortlist, data_file, store_name, size, id), function(data_file, store_name, size, id) {
  
  id_num <- id
  size_num <- parse_number(size)
  
  read_rds(data_file) |> 
    filter(parse_number(level) == size_num) |> 
    mutate(id = id, size = size_num)
  
}
)

# Retrieve locations of individuals 
indiv_locations_trunc <- trunc_data %>% 
  st_as_sf(coords = c("common_evening_long", "common_evening_lat"), crs = 4326)

#--- Store catchments -----------------------------------------------------------------

# Create one map for each store
pwalk(select(full_shortlist, store_name, size, id), function(store_name, size, id) {
  
  store_numb <- id
  size_num <- parse_number(size)
  size_label <- glue("{size_num}% polygon (Near data)")
  which_size <- which(size_num == c(75, 70, 80))
  
  # Get the Near polygon for this store
  store_catchment <- filter(data, 
                            id == store_numb,
                            size == size_num)
  
  # Get the location of this store
  store_location <- full_shortlist |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    group_by(id) %>% 
    filter(id == store_numb, row_number()==1)
  
  # Get the catchment individuals
  catchment_individuals <- indiv_locations_trunc |> 
    filter(polygon_id == store_numb)
  
  # Get the location of other stores
  other_stores <- full_shortlist |>
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
    group_by(id) %>% 
    filter(id != store_numb, row_number()==1) 
  
  # Create 3/5/10km circles around store location
  bigger_areas <- map_dfr(c(1000, 3000, 5000), function(radius) {
    buffer_point(point = store_location, radius = radius, nQuadSegs = 1000) |>
      mutate(radius_label = paste0(round(radius / 1000, digits = 0), "km"))
  })
  
  m <- leaflet() |>
    setView(lat = map_centre$lat, lng = map_centre$lng,
            zoom = 11) %>% 
    addProviderTiles(providers$CartoDB.Voyager) |>
    addMapPane("polygons", zIndex = 400) |> 
    addMapPane("circles", zIndex = 500) |> 
    addPolygons(data = store_catchment,
                color = c("#008698", "#232C31", "#C94B20")[which_size],
                label = size_label,
                weight = 2,
                group = size_label,
                options = pathOptions(pane = "polygons")
    ) |> 
    addPolylines(data = bigger_areas,
                 color = "black",
                 opacity = 1,
                 fillOpacity = 0,
                 dashArray = "5,5",
                 label = ~radius_label,
                 weight = 2,
                 group = "Radii",
                 options = pathOptions(pane = "polygons")
    ) |> 
    addTripleCircleMarkers(
      data = other_stores,
      stroke = FALSE,
      fillOpacity = 1,
      fillColor = ~colour,
      label = ~store_name,
      radius = 7,
      group = "Locations", #~group,
      options = pathOptions(pane = "circles")
    ) |> 
    addTripleCircleMarkers(
      data = store_location,
      stroke = FALSE,
      fillOpacity = 1,
      radius = 11,
      label = ~store_name, 
      fillColor = ~colour,
      group = "Locations",
      options = pathOptions(pane = "circles")
    ) |> 
    addCircles(data = catchment_individuals,
               stroke = FALSE, 
               radius = 10,
               label = "Customer",
               fillColor = "black",
               fillOpacity = 0.5,
               group = "Customers") %>% 
    addScaleBar(position = "bottomright", options = scaleBarOptions(maxWidth = 200, imperial = FALSE))

    mapshot(
      x = m,
      file = glue("figures/png/{size_num}_pc_catchments/{id}_{store_name}_{size_num}_pc.png"),
      remove_controls = c("homeButton", "zoomControl", "layersControl")
    )
  
  
})

#--- Overlap metrics -----------------------------------------------------------

names(all_ids) <- all_ids

metrics <- map_dfr(all_ids, function(id) {
  
  this_store_customers <- raw_data |> 
    filter(polygon_id == id) |> 
    distinct(hashed_ubermedia_id)
  
  raw_data |> 
    semi_join(this_store_customers, by = "hashed_ubermedia_id") |> 
    filter(polygon_id != id) |> 
    group_by(polygon_id) |> 
    summarise(visits = sum(visits)) |> 
    mutate(proportion = visits / sum(visits))
  
  
}, .id = "store")

metrics <- metrics |> 
  left_join(locations, by = c("store" = "id")) |> 
  select(base_store = name, polygon_id, visits, proportion) |> 
  left_join(locations, by = c("polygon_id" = "id")) |> 
  select(base_store, other_store = name, visits, proportion)

metrics |> 
  filter(base_store == "Paradise Restaurant") |> 
  arrange(desc(proportion))

#--- Closest metrics -----------------------------------------------------------

data_sf <- raw_data |> 
  st_as_sf(coords = c("common_evening_long", "common_evening_lat"), crs = 4326)

locations_sf <- locations |> 
  st_as_sf(coords = c("lng", "lat"), crs = 4326)

data_with_closest_store <- data_sf |> 
  st_join(locations_sf, join = st_nearest_feature)

map_dfr(all_ids, function(pid) {
  data_with_closest_store |> 
    filter(id == pid) |> 
    mutate(dist = st_distance(geometry, st_as_sfc(filter(locations_sf, id == pid)))) |> 
    st_drop_geometry() |> 
    mutate(dist = as.numeric(dist)) |> filter(dist < 180) |> 
    group_by(polygon_id) |> 
    summarise(visits = sum(visits))
  
}, .id = "id") |> 
  filter(id == "3") |> 
  arrange(desc(visits)) |> 
  mutate(proportion = visits / sum(visits))

store_location <- full_shortlist |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  group_by(id) %>% 
  filter(id == "3", row_number()==1)

# Get the location of other stores
other_stores <- full_shortlist |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) |>
  group_by(id) %>% 
  filter(id != "3", row_number()==1) 

# Create 3/5/10km circles around store location
bigger_areas <- map_dfr(c(180), function(radius) {
  buffer_point(point = store_location, radius = radius, nQuadSegs = 1000) |>
    mutate(radius_label = paste0(round(radius / 1000, digits = 0), "km"))
})

m <- leaflet() |>
  addProviderTiles(providers$CartoDB.Voyager) |>
  addMapPane("polygons", zIndex = 400) |> 
  addMapPane("circles", zIndex = 500) |> 
  addPolylines(data = bigger_areas,
               color = "black",
               opacity = 1,
               fillOpacity = 0,
               dashArray = "5,5",
               label = ~radius_label,
               weight = 2,
               group = "Radii",
               options = pathOptions(pane = "polygons")
  ) |> 
  addTripleCircleMarkers(
    data = other_stores,
    stroke = FALSE,
    fillOpacity = 1,
    fillColor = ~colour,
    label = ~store_name,
    radius = 11,
    group = "Locations", #~group,
    options = pathOptions(pane = "circles")
  ) |> 
  addTripleCircleMarkers(
    data = store_location,
    stroke = FALSE,
    fillOpacity = 1,
    radius = 15,
    label = ~store_name, 
    fillColor = ~colour,
    group = "Locations",
    options = pathOptions(pane = "circles")
  ) |> 
  addScaleBar(position = "bottomright", options = scaleBarOptions(maxWidth = 200, imperial = FALSE))

mapshot(
  x = m,
  file = glue("figures/png/area_close_to_deccan.png"),
  remove_controls = c("homeButton", "zoomControl", "layersControl"),
  vwidth = 500, vheight = 500
)

m <- leaflet() |>
  addProviderTiles(providers$CartoDB.Voyager) |>
  addMapPane("polygons", zIndex = 400) |> 
  addMapPane("circles", zIndex = 500) |> 
  addPolygons(data = bigger_areas,
               color = "black",
               opacity = 1,
               fillOpacity = 0.15,
               dashArray = "5,5",
               label = ~radius_label,
               weight = 2,
               group = "Radii",
               options = pathOptions(pane = "polygons")
  ) |> 
  addTripleCircleMarkers(
    data = other_stores,
    stroke = FALSE,
    fillOpacity = 1,
    fillColor = ~colour,
    label = ~store_name,
    radius = 22,
    group = "Locations", #~group,
    options = pathOptions(pane = "circles")
  ) |> 
  addTripleCircleMarkers(
    data = store_location,
    stroke = FALSE,
    fillOpacity = 1,
    radius = 30,
    label = ~store_name, 
    fillColor = ~colour,
    group = "Locations",
    options = pathOptions(pane = "circles")
  ) |> 
  addScaleBar(position = "bottomright", options = scaleBarOptions(maxWidth = 200, imperial = FALSE))


mapshot(
  x = m,
  file = glue("figures/png/area_close_to_deccan_wide.png"),
  remove_controls = c("homeButton", "zoomControl", "layersControl"),
  vwidth = 2500, vheight = 1000
)
