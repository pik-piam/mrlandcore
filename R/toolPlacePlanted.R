#' @title toolPlacePlanted
#' @description Places the national forestry area by the planted-forest share of the cell, capped at the cell's
#'              secondary forest plus forestry area. Countries without mapped planted forest keep their split.
#'              The share (one map year) is used for every year of lu.
#'
#' @param lu           landuse initialisation on cell level (x.y.iso) with secdforest and forestry
#' @param plantedShare planted forest as share of the gross cell area (land and water) on the cells of lu, one year
#' @return lu with forestry and secdforest relocated within each country; their cell sum is unchanged
#'
#' @author Florian Humpenoeder
toolPlacePlanted <- function(lu, plantedShare) {
  tolerance <- 1e-9
  stopifnot(nyears(plantedShare) == 1)
  iso <- getItems(lu, dim = "iso", full = TRUE)
  # the share is of the gross cell area: planted area is proportional to share x cos(latitude)
  lat <- as.numeric(sub("p", ".", getItems(lu, dim = "y", full = TRUE), fixed = TRUE))
  weight <- as.numeric(plantedShare[getItems(lu, dim = 1), , ]) * cos(lat / 180 * pi)
  for (y in getYears(lu)) {
    pool <- as.numeric(lu[, y, "secdforest"]) + as.numeric(lu[, y, "forestry"])
    forestry <- as.numeric(lu[, y, "forestry"])
    for (country in unique(iso)) {
      countryCells <- which(iso == country)
      total <- sum(forestry[countryCells])
      if (total <= 0 || sum(weight[countryCells]) <= 0) {
        next
      }
      placed <- rep(0, length(countryCells))
      rest <- total
      # each pass fills at least one weighted cell or places the rest
      for (pass in seq_along(countryCells)) {
        open <- pool[countryCells] - placed
        openWeight <- weight[countryCells] * (open > tolerance)
        if (sum(openWeight) <= 0 || rest <= tolerance) {
          break
        }
        add <- pmin(rest * openWeight / sum(openWeight), open)
        placed <- placed + add
        rest <- rest - sum(add)
      }
      # area still unplaced goes to all cells of the country in proportion to their open pool
      if (rest > tolerance) {
        placed <- placed + rest * (pool[countryCells] - placed) / sum(pool[countryCells] - placed)
      }
      forestry[countryCells] <- placed
    }
    lu[, y, "forestry"] <- forestry
    lu[, y, "secdforest"] <- pool - forestry
  }
  return(lu)
}
