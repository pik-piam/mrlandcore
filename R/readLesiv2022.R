#' @title readLesiv2022
#' @description Forest management classes of Lesiv et al. 2022 (100 m, 2015) as shares of the 0.5 degree cell area:
#' natural forest without and with signs of management (classes 11, 20), planted forest with a rotation above
#' 15 years (31), plantation with a rotation up to 15 years (32), oil palm (40) and agroforestry (53).
#' @return MAgPIE object on 0.5 degree cells (x.y coordinates), shares of the cell
#' @author Florian Humpenoeder
#' @examples
#' \dontrun{
#' readSource("Lesiv2022", convert = "onlycorrect")
#' }
#' @seealso [downloadLesiv2022()], [correctLesiv2022()], [calcPlantedForestShare()]
readLesiv2022 <- function() {
  map <- terra::rast("FML_v3-2_with-colorbar.tif")
  classes <- c(natural_unmanaged = 11, natural_managed = 20, planted = 31, plantation = 32, oil_palm = 40,
               agroforestry = 53)
  fact <- round(0.5 / terra::res(map))
  tmpl <- terra::rast(xmin = -180, xmax = 180, ymin = -90, ymax = 90, resolution = 0.5, crs = "EPSG:4326")
  out <- NULL
  for (className in names(classes)) {
    # pixels of the class per pixel of the 0.5 degree block; NoData (non-forest, water) counts as 0
    classShare <- terra::resample(terra::aggregate(map == classes[[className]], fact = fact, fun = "sum",
                                                   na.rm = TRUE) / prod(fact),
                                  tmpl, method = "bilinear")
    cellTable <- terra::as.data.frame(classShare, xy = TRUE, na.rm = FALSE)
    coords <- paste(gsub(".", "p", formatC(cellTable$x, format = "f", digits = 2), fixed = TRUE),
                    gsub(".", "p", formatC(cellTable$y, format = "f", digits = 2), fixed = TRUE), sep = ".")
    classMagpie <- as.magpie(array(cellTable[[3]], dim = c(nrow(cellTable), 1, 1),
                                   dimnames = list(coords, "y2015", className)), spatial = 1)
    out <- if (is.null(out)) classMagpie else mbind(out, classMagpie)
  }
  getSets(out) <- c("x", "y", "year", "class")
  return(clean_magpie(out))
}
