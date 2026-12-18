#' Fetch National Wetlands Inventory (NWI) Vectors
#'
#' Queries USFWS NWI REST API for wetland polygons intersecting a bounding box.
#'
#' @param bbox Numeric vector of length 4: c(xmin, ymin, xmax, ymax) in EPSG:4326.
#' @return An sf data frame containing NWI wetland vector polygons.
#' @export
fetch_nwi <- function(bbox) {
  base_url <- "https://fwspublicservices.wim.usgs.gov/wetlandsmapservice/rest/services/Wetlands/MapServer/0/query"

  bbox_str <- paste(bbox, collapse = ",")

  req <- httr2::request(base_url) |>
    httr2::req_url_query(
      geometry = bbox_str,
      geometryType = "esriGeometryEnvelope",
      inSR = "4326",
      spatialRel = "esriSpatialRelIntersects",
      outFields = "ATTRIBUTE,WETLAND_TYPE,ACRES",
      returnGeometry = "true",
      f = "geojson"
    )

  resp <- httr2::req_perform(req)
  json_text <- httr2::resp_body_string(resp)

  nwi_sf <- sf::st_read(json_text, quiet = TRUE)
  return(nwi_sf)
}

#' Fetch gSSURGO Hydric Soil Attributes
#'
#' Queries USDA Soil Data Access (SDA) SQL endpoint for hydric ratings within a bounding box.
#'
#' @param bbox Numeric vector of length 4: c(xmin, ymin, xmax, ymax) in EPSG:4326.
#' @return A data frame of map unit keys (mukey), component names, hydric ratings, and percentages.
#' @export
fetch_ssurgo_hydric <- function(bbox) {
  sda_url <- "https://sdmdataaccess.nrcs.usda.gov/Tabular/post.rest"

  # Build WKT polygon string in WGS84 (EPSG:4326)
  wkt_poly <- sprintf(
    "POLYGON((%f %f, %f %f, %f %f, %f %f, %f %f))",
    bbox[1], bbox[2],
    bbox[3], bbox[2],
    bbox[3], bbox[4],
    bbox[1], bbox[4],
    bbox[1], bbox[2]
  )

  # Valid SDA SQL query using spatial WKT intersection
  sql_query <- sprintf(
    "SELECT DISTINCT mu.mukey, c.compname, c.hydricrating, c.comppct_r FROM mapunit mu INNER JOIN component c ON mu.mukey = c.mukey WHERE mu.mukey IN (SELECT DISTINCT mukey FROM SDA_Get_Mukey_from_intersection_with_WktWgs84('%s'))",
    wkt_poly
  )

  req <- httr2::request(sda_url) |>
    httr2::req_body_form(query = sql_query, format = "JSON")

  resp <- httr2::req_perform(req)
  res_list <- httr2::resp_body_json(resp)

  if (is.null(res_list$Table) || length(res_list$Table) == 0) {
    return(data.frame(
      mukey = character(),
      compname = character(),
      hydricrating = character(),
      comppct_r = numeric(),
      stringsAsFactors = FALSE
    ))
  }

  df <- as.data.frame(do.call(rbind, res_list$Table), stringsAsFactors = FALSE)
  colnames(df) <- c("mukey", "compname", "hydricrating", "comppct_r")
  return(df)
}

#' Fetch USGS 3DEP Digital Elevation Model (DEM)
#'
#' Ingests 3DEP 1/3 arc-second elevation raster for a bounding box.
#'
#' @param bbox Numeric vector of length 4: c(xmin, ymin, xmax, ymax) in EPSG:4326.
#' @return A SpatRaster object from the terra package.
#' @export
fetch_3dep_dem <- function(bbox) {
  image_server_url <- "https://elevation.nationalmap.gov/arcgis/rest/services/3DEPElevation/ImageServer/exportImage"

  bbox_str <- paste(bbox, collapse = ",")

  req <- httr2::request(image_server_url) |>
    httr2::req_url_query(
      bbox = bbox_str,
      bboxSR = "4326",
      size = "1000,1000",
      format = "tiff",
      f = "json"
    )

  resp <- httr2::req_perform(req)
  body <- httr2::resp_body_json(resp)

  temp_tiff <- tempfile(fileext = ".tif")
  utils::download.file(body$href, temp_tiff, mode = "wb", quiet = TRUE)

  dem_raster <- terra::rast(temp_tiff)
  return(dem_raster)
}

#' Fetch All Public Spatial Datasets for Target Bounding Box
#'
#' Master wrapper querying NWI, gSSURGO, and 3DEP APIs for a specified bounding box.
#'
#' @param bbox Numeric vector of length 4: c(xmin, ymin, xmax, ymax) in EPSG:4326.
#' @return A named list containing raw fetched spatial objects (nwi, ssurgo, dem).
#' @export
fetch_data <- function(bbox) {
  message("Initiating automated API data fetch...")

  message("--> Querying USFWS National Wetlands Inventory REST API...")
  nwi_data <- fetch_nwi(bbox)

  message("--> Querying USDA Soil Data Access Service...")
  ssurgo_data <- fetch_ssurgo_hydric(bbox)

  message("--> Querying USGS 3DEP Elevation Image Server...")
  dem_data <- fetch_3dep_dem(bbox)

  output <- list(
    bbox = bbox,
    nwi = nwi_data,
    ssurgo = ssurgo_data,
    dem = dem_data
  )

  class(output) <- "wetlandR_data"
  return(output)
}
