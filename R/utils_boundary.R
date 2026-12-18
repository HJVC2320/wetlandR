#' Validate Input Spatial Boundary Cap
#'
#' Internal check to enforce HUC-12 / Township boundary thresholds.
#'
#' @param bbox_area_sqkm Numeric. Area of the selected bounding box in square kilometers.
#' @param max_sq_km Numeric. Maximum allowable processing area in square kilometers. Default 200.
#' @return Logical TRUE if valid; raises an error if cap is exceeded.
#' @noRd
check_boundary_cap <- function(bbox_area_sqkm, max_sq_km = 200) {
  if (bbox_area_sqkm > max_sq_km) {
    stop(
      sprintf(
        "Selected boundary size (%.1f sq km) exceeds the processing cap of %d sq km (HUC-12 scale). Please select a smaller watershed area.",
        bbox_area_sqkm, max_sq_km
      ),
      call. = FALSE
    )
  }
  return(TRUE)
}
