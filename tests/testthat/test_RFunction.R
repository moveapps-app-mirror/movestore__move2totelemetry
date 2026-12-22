library(move2)
library(sf)

test_that("projected input gives WGS84 long/lat and finite x/y", {
  input <- readRDS(test_path("..", "..", "data", "raw", "input1_move2loc_Mollweide.rds"))
  expect_false(sf::st_is_longlat(input))
  
  actual <- rFunction(data = input)
  expected_ll <- sf::st_coordinates(sf::st_transform(input, 4326))
  
  for (tel in actual) {
    expect_false(anyNA(tel$x))
    expect_false(anyNA(tel$y))
    # long/lat fall inside the WGS84 extent of the input points
    expect_true(all(tel$longitude >= min(expected_ll[, 1]) - 1e-9 & 
                      tel$longitude <= max(expected_ll[, 1]) + 1e-9)
    )
    expect_true(all(tel$latitude >= min(expected_ll[, 2]) - 1e-9 &
                      tel$latitude <= max(expected_ll[, 2]) + 1e-9))
  }
})

test_that("geographic input still works", {
  input <- readRDS(test_path("..", "..", "data", "raw", "input1_move2loc_LatLon.rds"))
  actual <- rFunction(data = input)
  for (tel in actual) {
    expect_false(anyNA(tel$x))
    expect_false(anyNA(tel$y))
  }
})
