test_that("read.DeponsTrack keeps all IDs and both target coordinates", {
  track <- data.frame(tick = c(1, 1, 2, 2), Id = c(7, 2, 7, 2),
                      UtmX = 11:14, UtmY = 21:24, EnergyLevel = 1,
                      DeterStrength = 0, DispersalMode = 0, PSMActive = 1,
                      PSMTargetUtmX = 31:34, PSMTargetUtmY = 41:44)
  fname <- tempfile(fileext = ".csv")
  write.csv(track, fname, row.names = FALSE)
  result <- read.DeponsTrack(fname, simtime = "2024-01-01 00:00:00")

  expect_length(result@tracks, 2)
  expect_equal(result@tracks[[1]]$Id, c(2, 2))
  expect_equal(result@tracks[[2]]$Id, c(7, 7))
  expect_equal(result@tracks[[2]]$PSMTargetUtmX, c(31, 33))
  expect_equal(result@tracks[[2]]$PSMTargetUtmY, c(41, 43))
})
