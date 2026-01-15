#--- Script details ------------------------------------------------------------
# Creation date: 07 August 2024
# Project:       clpinz-2024
# Author:        Nick Twort

library(tidyverse)
library(lubridate)
library(here)
library(janitor)
library(sf)
library(leaflet)
library(mapview)

#--- Import data ---------------------------------------------------------------

locations <- tibble(
  id = 1:5,
  name = c(
    "Paradise Takeaway",
    "Paradise Restaurant",
    "Bawarchi Restaurant",
    "Satya Restaurant",
    "Deccan Aroma"
  ),
  lat = c(
    -36.892563074387944,
    -36.89297464354063,
    -36.89153750720145,
    -36.89136299478801,
    -36.88811078283406
  ),
  lng = c(
    174.73620014180145,
    174.73632312067957,
    174.73625282770823,
    174.73624273393358,
    174.73722397979822
  ),
  colour = c(
    hktools::hk_colours_new[1],
    hktools::hk_colours_new[1],
    hktools::hk_colours_new[2],
    hktools::hk_colours_new[3],
    hktools::hk_colours_new[4]
  )
)

m <- locations |> 
  leaflet() |>
  addProviderTiles(providers$CartoDB.Voyager) |>
  addCircles(stroke = FALSE, radius = 20, fillOpacity = 0.8, fillColor = ~colour) |>
  addCircles(stroke = FALSE, radius = 17, fillOpacity = 0.8, fillColor = "white") |>
  addCircles(stroke = FALSE, radius = 15, fillOpacity = 0.8, fillColor = ~colour) |>
  addScaleBar(position = "bottomright", options = scaleBarOptions(maxWidth = 200, imperial = FALSE))

h <- 744

mapshot(m, file = "outputs/location_map.png", vwidth = h / 8 * 17, vheight = h, remove_controls = "zoomControl")

