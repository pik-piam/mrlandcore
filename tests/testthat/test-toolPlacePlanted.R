test_that("toolPlacePlanted places forestry by the planted share, capped at the cell pool", {
  cells <- c("0p25.0p25.AAA", "0p75.0p25.AAA", "1p25.0p25.AAA", "5p25.5p25.BBB", "5p75.5p25.BBB")
  landuse <- new.magpie(cells, "y1995", c("crop", "secdforest", "forestry"), fill = 0,
                        sets = c("x", "y", "iso", "year", "data"))
  landuse[, , "crop"]       <- c(8, 6, 6, 5, 5)
  landuse[, , "secdforest"] <- c(0, 2, 3, 4, 2)
  landuse[, , "forestry"]   <- c(2, 2, 1, 1, 1)
  # AAA: equal weights (0.1 x 10 Mha) in cells 1 and 2; BBB has no mapped planted forest
  plantedShare <- new.magpie(cells, "y2015", "planted", fill = 0, sets = c("x", "y", "iso", "year", "data"))
  plantedShare[1:2, , ] <- 0.1

  placed <- toolPlacePlanted(landuse, plantedShare)

  # AAA holds 5 Mha: 2.5 each in the first pass, cell 1 capped at its pool of 2, the open 0.5 goes to cell 2
  expect_equal(as.vector(placed[, , "forestry"]), c(2, 3, 0, 1, 1))
  expect_equal(as.vector(placed[, , "secdforest"]), c(0, 1, 4, 4, 2))
  expect_identical(placed[, , "crop"], landuse[, , "crop"])
})
