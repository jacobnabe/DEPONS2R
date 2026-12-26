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

test_that("single and batch readers keep the DEPONS 3.2 deterrence fields", {
  track <- data.frame(run = 1, tick = 1:2, Id = 7, UtmX = 11:12, UtmY = 21:22,
                      EnergyLevel = 1, DeterTurbineStrength = c(0.1, 0.2),
                      DeterShipStrength = c(0.3, 0.4), LoudestShipSPL = c(91, 92),
                      DispersalMode = 0, PSMActive = 1,
                      PSMTargetUtmX = 31:32, PSMTargetUtmY = 41:42)
  dir <- tempfile()
  dir.create(dir)
  fname <- file.path(dir, "RandomPorpoise.csv")
  write.csv(track, fname, row.names = FALSE)
  write.csv(data.frame(run = 1, duration = 2),
            file.path(dir, "RandomPorpoise.batch_param.csv"), row.names = FALSE)

  simtime <- "2024-01-01 00:00:00"
  single <- read.DeponsTrack(fname, simtime = simtime)
  batch <- read.DeponsTrackBatch(dir, par = "duration", simtime = simtime)
  expect_equal(single@tracks[[1]]$DeterTurbineStrength, track$DeterTurbineStrength)
  expect_equal(single@tracks[[1]]$DeterShipStrength, track$DeterShipStrength)
  expect_equal(single@tracks[[1]]$LoudestShipSPL, track$LoudestShipSPL)
  expect_equal(batch$DeponsTrack$Run_1@tracks, single@tracks)
})
