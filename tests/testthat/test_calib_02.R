test_that("calib_02 keeps movement metrics with each animal's home range", {
  make_track <- function(id, start, step) {
    i <- 0:17
    data.frame(Id = id,
               date = as.POSIXct("2018-01-01", tz = "UTC") + 86400 * i,
               x = start + step * (i + (i %% 3) * 0.18),
               y = step * c(2, 3, 4, 3, 1, 2)[1 + i %% 6])
  }
  a <- make_track(1, 5000, 900)
  b <- make_track(2, 125000, 1450)
  tracks <- rbind(a, b)
  tracks <- tracks[order(tracks$date), ]
  tracks$Id <- factor(tracks$Id)

  for (option in c("large", "fine")) {
    expected <- rbind(calib_02(a, option, "href"), calib_02(b, option, "href"))
    expect_equal(calib_02(tracks, option, "href"), expected)
  }

  # Subsetting a factor leaves a level for the other animal.
  expect_equal(calib_02(tracks[tracks$Id == 2, ], "large", "href"),
               calib_02(b, "large", "href"))

  # Distinct numeric IDs can share a printed label.
  long_ids <- tracks
  long_ids$Id <- 2026122600000000 + as.integer(long_ids$Id)
  expect_equal(calib_02(long_ids, "large", "href"),
               rbind(calib_02(a, "large", "href"), calib_02(b, "large", "href")))

  tracks$Id[1] <- NA
  expect_error(calib_02(tracks, "large", "href"), "Id")
})
