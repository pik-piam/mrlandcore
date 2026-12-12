#' @title toolFillPrimaryForest
#' @description Primary forest of countries that leave it blank in all FRA 2025 years: the primary share of
#'              naturally regenerating forest of the most recent earlier report, FRA 2020, else FRA 2015.
#'              Naturally regenerating forest other than primary is the difference, at least 0.
#'
#' @param primFor      FRA 2025 primary forest (country x year)
#' @param natFor       FRA 2025 naturally regenerating forest (country x year)
#' @param fra2020      FRA 2020 forest area with primary and naturallyRegeneratingForest
#' @param fra2015      FRA 2015 forest area with PrimFor and NatRegFor
#' @param reported2025 countries reporting primary forest in FRA 2025 (a reported 0 counts)
#' @param reported2020 countries reporting primary forest in FRA 2020
#' @return MAgPIE object with PrimFor and NatRegFor on the countries and years of primFor
#'
#' @author Florian Humpenoeder
toolFillPrimaryForest <- function(primFor, natFor, fra2020, fra2015, reported2025, reported2020) {
  .share <- function(prim, nat) {
    share <- collapseNames(prim) / collapseNames(nat)
    share[!is.finite(share)] <- 0
    return(time_interpolate(share, interpolated_year = getYears(primFor), integrate_interpolated_years = TRUE,
                            extrapolation_type = "constant")[, getYears(primFor), ])
  }
  fillFrom2020 <- setdiff(reported2020, reported2025)
  fillFrom2015 <- setdiff(getItems(primFor, 1), c(reported2025, fillFrom2020))
  primFor[fillFrom2020, , ] <- .share(fra2020[fillFrom2020, , "primary"],
                                      fra2020[fillFrom2020, , "naturallyRegeneratingForest"]) *
    natFor[fillFrom2020, , ]
  primFor[fillFrom2015, , ] <- .share(fra2015[fillFrom2015, , "PrimFor"],
                                      dimSums(fra2015[fillFrom2015, , c("PrimFor", "NatRegFor")], dim = 3)) *
    natFor[fillFrom2015, , ]
  natRegFor <- natFor - primFor
  # primary forest above naturally regenerating forest: calcForestArea rescales both to the latter
  natRegFor[natRegFor < 0] <- 0
  return(mbind(setNames(primFor, "PrimFor"), setNames(natRegFor, "NatRegFor")))
}
