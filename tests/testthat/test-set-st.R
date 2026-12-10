# set_st(): spatial coverage must be GeoJSON, i.e. [longitude, latitude].

test_that("set_st() writes GeoJSON positions as [longitude, latitude]", {
  dp <- R6_CamtrapDP$new()
  dp$data$deployments <- data.frame(
    latitude = c(35.0, 36.0),
    longitude = c(139.0, 140.5),
    deploymentStart = as.POSIXct(c("2024-01-01 00:00:00", "2024-02-01 00:00:00"), tz = "UTC"),
    deploymentEnd = as.POSIXct(c("2024-03-01 00:00:00", "2024-04-01 00:00:00"), tz = "UTC")
  )
  dp$set_st()

  expect_equal(dp$spatial$type, "Polygon")
  # bbox = [west, south, east, north]
  expect_equal(dp$spatial$bbox, c(139.0, 35.0, 140.5, 36.0))

  ring <- jsonlite::fromJSON(jsonlite::toJSON(dp$spatial$coordinates))[1, , ]
  expect_equal(ring[, 1], c(139.0, 140.5, 140.5, 139.0, 139.0)) # longitudes
  expect_equal(ring[, 2], c(35.0, 35.0, 36.0, 36.0, 35.0))      # latitudes
  # Exterior ring is counterclockwise (positive signed area).
  area <- sum(ring[-5, 1] * ring[-1, 2] - ring[-1, 1] * ring[-5, 2]) / 2
  expect_gt(area, 0)

  expect_equal(dp$temporal$start, min(dp$data$deployments$deploymentStart))
  expect_equal(dp$temporal$end, max(dp$data$deployments$deploymentEnd))
})
