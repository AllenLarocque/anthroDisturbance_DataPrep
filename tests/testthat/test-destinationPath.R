## Where the layers are prepared: parameter `destinationPath`, or the option
## `reproducible.destinationPath` when it is not set. Nothing is prepared here: the function that
## would do it records the folder it is given.

## The folder that createDisturbanceList() gets in a run with the module parameters `params`.
folderUsed <- function(params = list()) {
  template <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100, ymin = 0, ymax = 100,
                          vals = 1, crs = "EPSG:3857")
  area <- terra::as.polygons(terra::ext(template), crs = "EPSG:3857")
  DT <- data.table::data.table(dataName = "mining", dataClass = "potentialMining", classToSearch = "",
                               fieldToSearch = "", URL = "", fileName = NA_character_,
                               dataType = "raster")
  modules <- withr::local_tempdir()
  module <- file.path(modules, "anthroDisturbance_DataPrep")
  dir.create(module)
  root <- testthat::test_path("..", "..")
  file.copy(file.path(root, c("anthroDisturbance_DataPrep.R", "R")), module, recursive = TRUE)
  used <- "not called"
  suppressWarnings(suppressMessages({
    sim <- SpaDES.core::simInit(
      modules = "anthroDisturbance_DataPrep", times = list(start = 0, end = 1),
      params = list(anthroDisturbance_DataPrep = params),
      paths = list(modulePath = modules, inputPath = tempfile(), outputPath = tempfile(),
                   cachePath = tempfile()),
      objects = list(studyArea = area, rasterToMatch = template, disturbanceDT = DT))
    sim$.mods$anthroDisturbance_DataPrep$createDisturbanceList <- function(destinationPath, ...) {
      used <<- destinationPath
      list(mining = list())
    }
    SpaDES.core::spades(sim)
  }))
  used
}

test_that("without the parameter, the folder is the option's, as before", {
  skip_on_cran()
  withr::local_options(reproducible.destinationPath = "from-the-option")
  expect_identical(folderUsed(), "from-the-option")
})

test_that("the parameter sets the folder, whatever the option is, and leaves the option alone", {
  skip_on_cran()
  withr::local_options(reproducible.destinationPath = "from-the-option")
  expect_identical(folderUsed(list(destinationPath = "from-the-run")), "from-the-run")
  expect_identical(getOption("reproducible.destinationPath"), "from-the-option")
  withr::local_options(reproducible.destinationPath = NULL)
  expect_identical(folderUsed(list(destinationPath = "from-the-run")), "from-the-run")
})
