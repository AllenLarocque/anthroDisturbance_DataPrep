# The prepared layers are stored under a file name that holds a digest of the study area.
# digest::digest() of a SpatVector digests the R object around an external pointer and never sees the
# geometry: two areas built the same way get the same digest, so the layers of one area were returned
# for the other, and one area gets a different digest after its data was accessed.

areaCrs <- "EPSG:3005"
area <- function(x0, x1, crs = areaCrs) terra::vect(terra::ext(x0, x1, 0, 100), crs = crs)

test_that("different study areas have different digests", {
  areas <- list(area(0, 100), area(200, 300), area(0, 100.001), area(0, 100, "EPSG:3347"), area(0, 100, "EPSG:3348"),
                rbind(area(0, 50), area(50, 100)))
  expect_equal(anyDuplicated(vapply(areas, studyAreaDigest, character(1))), 0)
})

test_that("one study area has one digest, however it was made, read or used", {
  sa <- area(0, 100)
  ref <- studyAreaDigest(sa)
  expect_match(ref, "^[0-9a-f]+$") # part of a file name
  expect_identical(studyAreaDigest(area(0, 100)), ref)
  invisible(list(nrow(sa), terra::values(sa), terra::expanse(sa), terra::geom(sa), capture.output(print(sa))))
  expect_identical(studyAreaDigest(sa), ref)
  expect_identical(studyAreaDigest(terra::unwrap(terra::wrap(sa))), ref)
  expect_identical(studyAreaDigest(sf::st_as_sf(sa)), ref)
  named <- area(0, 100); named$name <- "only the geometry decides what is cropped"
  expect_identical(studyAreaDigest(named), ref)
  # a saved copy: the CRS text can come back with other labels (ESRI:102002 from a GeoPackage does)
  for (crs in c(areaCrs, "ESRI:102002", "EPSG:3347")) for (ext in c(".gpkg", ".shp")) {
    f <- tempfile(fileext = ext)
    terra::writeVector(area(0, 100, crs), f)
    expect_identical(studyAreaDigest(terra::vect(f)), studyAreaDigest(area(0, 100, crs)), label = paste(crs, ext))
  }
})

test_that("a changed study area under the same name gets its own layers; an unchanged one reuses them", {
  skip_on_cran()
  DT <- data.table::data.table(
    dataName = "mining", dataClass = "potentialMining", classToSearch = "", fieldToSearch = "",
    URL = "https://example.invalid/a.zip", fileName = NA_character_, dataType = "shapefile")
  nPrepared <- 0L
  prepare <- createDisturbanceList
  environment(prepare) <- list2env(list(
    prepInputs = function(..., studyArea) {
      nPrepared <<- nPrepared + 1L
      studyArea$Class <- "potentialMining"
      studyArea
    },
    checkPath = function(path, create) {
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
      path
    }), parent = environment(createDisturbanceList))
  dest <- tempfile("digest_")
  run <- function(sa) {
    out <- suppressMessages(prepare(DT, dest, sa, "sameName", terra::rast(sa, resolution = 10), FALSE))
    unname(as.vector(terra::ext(out$mining$potentialMining)))[1:2]
  }
  expect_equal(run(area(0, 100)), c(0, 100))
  expect_equal(run(area(200, 300)), c(200, 300))
  expect_equal(nPrepared, 2L)
  expect_equal(run(area(0, 100)), c(0, 100))
  expect_equal(nPrepared, 2L)
})
