#' Put a buffer around a point or shape
#'
#' @param point Point or shape `sf` object
#' @param radius Radius in m
#' @param nQuadSegs How much accuracy?
#'
#' @return Buffered point
buffer_point <- function(point, radius, nQuadSegs = 30) {
  
  point |> 
    st_transform(3577) |> 
    st_buffer(radius, nQuadSegs = nQuadSegs) |> 
    st_transform(4326)
  
}

#' Add triple circle markers to leaflet map using AddCircleMarkers
#'
#' @param map the map to add awesome Markers to.
#' @param lng a numeric vector of longitudes, or a one-sided formula of the form
#'   \code{~x} where \code{x} is a variable in \code{data}; by default (if not
#'   explicitly provided), it will be automatically inferred from \code{data} by
#'   looking for a column named \code{lng}, \code{long}, or \code{longitude}
#'   (case-insensitively)
#' @param lat a vector of latitudes or a formula (similar to the \code{lng}
#'   argument; the names \code{lat} and \code{latitude} are used when guessing
#'   the latitude column from \code{data})
#' @param radius a numeric vector of radii for the circles; it can also be a
#'   one-sided formula, in which case the radius values are derived from the
#'   \code{data} (units in meters for circles, and pixels for circle markers)
#' @param layerId the layer id
#' @param group the name of the group the newly created layers should belong to
#'   (for \code{\link{clearGroup}} and \code{\link{addLayersControl}} purposes).
#'   Human-friendly group names are permitted--they need not be short,
#'   identifier-style names. Any number of layers and even different types of
#'   layers (e.g. markers and polygons) can share the same group name.
#' @param stroke whether to draw stroke along the path (e.g. the borders of
#'   polygons or circles)
#' @param color stroke color
#' @param weight stroke width in pixels
#' @param opacity stroke opacity (or layer opacity for tile layers)
#' @param fill whether to fill the path with color (e.g. filling on polygons or
#'   circles)
#' @param fillColor fill color
#' @param fillOpacity fill opacity
#' @param dashArray a string that defines the stroke
#'   \href{https://developer.mozilla.org/en-US/docs/Web/SVG/Attribute/stroke-dasharray}{dash
#'   pattern}
#' @param popup a character vector of the HTML content for the popups (you are
#'   recommended to escape the text using \code{\link[htmltools]{htmlEscape}()}
#'   for security reasons)
#' @param popupOptions A Vector of \code{\link{popupOptions}} to provide popups
#' @param label a character vector of the HTML content for the labels
#' @param labelOptions A Vector of \code{\link{labelOptions}} to provide label
#' options for each label. Default \code{NULL}
#' @param clusterOptions if not \code{NULL}, markers will be clustered using
#'   \href{https://github.com/Leaflet/Leaflet.markercluster}{Leaflet.markercluster};
#'    you can use \code{\link{markerClusterOptions}()} to specify marker cluster
#'   options
#' @param clusterId the id for the marker cluster layer
#' @param options a list of extra options for tile layers, popups, paths
#'   (circles, rectangles, polygons, ...), or other map elements
#' @param data a data object. Currently supported objects are matrix, data
#' frame, spatial data from the \pkg{sf} package,
#' \code{SpatVector} from the \pkg{terra} package, and the Spatial*
#' objects from the \pkg{sp} package that represent points, lines, or polygons.
#'
addTripleCircleMarkers <- function(map, lng = NULL, lat = NULL, radius = 10, layerId = NULL, 
                                   group = NULL, stroke = TRUE, color = "#03F", weight = 5, 
                                   opacity = 0.5, fill = TRUE, fillColor = color, fillOpacity = 0.2, 
                                   dashArray = NULL, popup = NULL, popupOptions = NULL, label = NULL, 
                                   labelOptions = NULL, options = pathOptions(), clusterOptions = NULL, 
                                   clusterId = NULL, data = getMapData(map)) {
  
  if (nrow(data) == 0) {
    return(map)
  }
  
  map |> 
    addCircleMarkers(
      radius = radius + 2, layerId = layerId, 
      group = group, stroke = stroke, color = color, weight = weight, 
      opacity = opacity, fill = fill, fillColor = fillColor, fillOpacity = fillOpacity, 
      dashArray = dashArray, popup = popup, popupOptions = popupOptions, label = NULL, 
      labelOptions = labelOptions, options = options, clusterOptions = clusterOptions, 
      clusterId = clusterId, data = data
    ) |>
    addCircleMarkers(
      radius = radius + 1, layerId = layerId, 
      group = group, stroke = stroke, color = color, weight = weight, 
      opacity = opacity, fill = fill, fillColor = "white", fillOpacity = fillOpacity, 
      dashArray = dashArray, popup = popup, popupOptions = popupOptions, label = NULL, 
      labelOptions = labelOptions, options = options, clusterOptions = clusterOptions, 
      clusterId = clusterId, data = data
    ) |>
    addCircleMarkers(
      radius = radius, layerId = layerId, 
      group = group, stroke = stroke, color = color, weight = weight, 
      opacity = opacity, fill = fill, fillColor = fillColor, fillOpacity = fillOpacity, 
      dashArray = dashArray, popup = popup, popupOptions = popupOptions, label = label, 
      labelOptions = labelOptions, options = options, clusterOptions = clusterOptions, 
      clusterId = clusterId, data = data
    )
  
}
