test_that("toolFillPrimaryForest fills blank primary forest from FRA 2020, else FRA 2015", {
  countries <- c("AAA", "BBB", "CCC", "DDD")
  primFor <- new.magpie(countries, c("y2000", "y2010"), fill = 0)
  primFor["AAA", , ] <- 4
  natFor <- new.magpie(countries, c("y2000", "y2010"), fill = 10)
  fra2020 <- new.magpie(countries, c("y2000", "y2020"), c("primary", "naturallyRegeneratingForest"), fill = 10)
  fra2020[, , "primary"] <- 9
  fra2020["BBB", , "primary"] <- c(2, 6)
  fra2020["DDD", , "primary"] <- 6
  fra2020["DDD", , "naturallyRegeneratingForest"] <- 5
  fra2015 <- new.magpie("CCC", "y2000", c("PrimFor", "NatRegFor"), fill = 0)
  fra2015[, , "PrimFor"] <- 3
  fra2015[, , "NatRegFor"] <- 7

  # AAA reports in 2025; BBB (share interpolated to 2010) and DDD (share 1.2) from 2020; CCC from 2015
  out <- toolFillPrimaryForest(primFor, natFor, fra2020, fra2015,
                               reported2025 = "AAA", reported2020 = c("AAA", "BBB", "DDD"))

  expect_equal(as.vector(out[, "y2000", "PrimFor"]), c(4, 2, 3, 12))
  expect_equal(as.vector(out[, "y2010", "PrimFor"]), c(4, 4, 3, 12))
  expect_equal(as.vector(out[, "y2000", "NatRegFor"]), c(6, 8, 7, 0))
  expect_equal(as.vector(out[, "y2010", "NatRegFor"]), c(6, 6, 7, 0))
})
