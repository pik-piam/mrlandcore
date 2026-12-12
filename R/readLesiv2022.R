#' @title readLesiv2022
#' @description Planted forest of Lesiv et al. 2022 (100 m, 2015) as shares of the 0.5 degree cell area on the
#' 67420 cells: planted forest with a rotation above 15 years (class 31) and plantation with a rotation up to
#' 15 years (class 32).
#' @return MAgPIE object on cellular level (x.y.iso), shares of the cell
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' readSource("Lesiv2022", convert = "onlycorrect")
#' }
#' @seealso [downloadLesiv2022()], [correctLesiv2022()]
readLesiv2022 <- function() {
  map <- terra::rast("FML_v3-2_with-colorbar.tif")
  classes <- c(planted = 31, plantation = 32)
  fact <- round(0.5 / terra::res(map))
  tmpl <- terra::rast(xmin = -180, xmax = 180, ymin = -90, ymax = 90, resolution = 0.5, crs = "EPSG:4326")
  cells <- toolGetMappingCoord2Country(pretty = TRUE)
  out <- NULL
  for (className in names(classes)) {
    # pixels of the class per pixel of the 0.5 degree block; NoData (non-forest, water) counts as 0
    # the full-resolution comparison is written as bytes if it goes to disk
    isClass <- terra::compare(map, classes[[className]], "==", wopt = list(datatype = "INT1U"))
    classShare <- terra::resample(terra::aggregate(isClass, fact = fact, fun = "sum", na.rm = TRUE) / prod(fact),
                                  tmpl, method = "bilinear")
    classMagpie <- as.magpie(terra::extract(classShare, cells[c("lon", "lat")])[, -1], spatial = 1)
    getItems(classMagpie, dim = 1, raw = TRUE) <- paste(cells$coords, cells$iso, sep = ".")
    getItems(classMagpie, dim = 2) <- "y2015"
    getItems(classMagpie, dim = 3) <- className
    out <- mbind(out, classMagpie)
  }
  getSets(out) <- c("x", "y", "iso", "year", "class")
  return(out)
}
