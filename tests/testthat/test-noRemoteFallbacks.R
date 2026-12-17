## No mutable remote fallbacks: a missing disturbanceDT and a MIF layer with no prepared cache
## stop with a clear error and never fetch. Nothing here uses the network: every fetch binding
## is replaced by a guard that records the call and stops.

## Replace a function both in its package namespace (qualified calls) and in the global
## environment (unqualified calls from sourced module code); undone when `frame` ends.
local_guard <- function(name, pkg, log, frame = parent.frame()) {
  guard <- function(...) {
    log$calls <- c(log$calls, name)
    stop("GUARD: ", name, " was called (a fetch)", call. = FALSE)
  }
  testthat::local_mocked_bindings(.package = pkg, .env = frame,
                                  !!name := guard)
  had <- exists(name, envir = globalenv(), inherits = FALSE)
  old <- if (had) get(name, envir = globalenv(), inherits = FALSE)
  assign(name, guard, envir = globalenv())
  withr::defer({
    if (had) assign(name, old, envir = globalenv()) else rm(list = name, envir = globalenv())
  }, envir = frame)
  invisible(NULL)
}

## The offline boundary of the plan: unroutable proxies for any child or client, and a guard on
## base::url. Undone when `frame` ends.
local_offline <- function(log, frame = parent.frame()) {
  withr::local_envvar(c(http_proxy = "http://127.0.0.1:9", https_proxy = "http://127.0.0.1:9",
                        HTTP_PROXY = "http://127.0.0.1:9", HTTPS_PROXY = "http://127.0.0.1:9"),
                      .local_envir = frame)
  testthat::local_mocked_bindings(
    url = function(...) { log$calls <- c(log$calls, "url"); stop("GUARD: url was called") },
    .package = "base", .env = frame)
  local_guard("prepInputs", "reproducible", log, frame)
  local_guard("download.file", "utils", log, frame)
  local_guard("drive_download", "googledrive", log, frame)
}

modRoot <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)

## A module folder with the module source but no data/disturbanceDT.csv
local_module_copy <- function(withCsv = NULL, frame = parent.frame()) {
  mp <- tempfile("mods_"); md <- file.path(mp, "anthroDisturbance_DataPrep")
  dir.create(file.path(md, "data"), recursive = TRUE)
  file.copy(file.path(modRoot, "anthroDisturbance_DataPrep.R"), md)
  file.copy(file.path(modRoot, "R"), md, recursive = TRUE)
  if (!is.null(withCsv)) data.table::fwrite(withCsv, file.path(md, "data", "disturbanceDT.csv"))
  withr::defer(unlink(mp, recursive = TRUE), envir = frame)
  mp
}

fixtureSpace <- function() {
  rtm <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 100, ymin = 0, ymax = 100, vals = 1)
  terra::crs(rtm) <- "EPSG:3857"
  sa <- terra::as.polygons(terra::ext(rtm)); terra::crs(sa) <- terra::crs(rtm)
  list(rtm = rtm, sa = sa)
}

tinyDT <- function() {
  data.table::data.table(dataName = "mining", dataClass = "potentialMining", classToSearch = "",
                         fieldToSearch = "", URL = "", fileName = NA_character_,
                         dataType = "raster")
}

runInit <- function(mp, ..., extra = list()) {
  fx <- fixtureSpace()
  suppressWarnings(suppressMessages(SpaDES.core::simInit(
    modules = "anthroDisturbance_DataPrep",
    paths = list(modulePath = mp, inputPath = tempfile(), outputPath = tempfile(),
                 cachePath = tempfile()),
    objects = c(list(studyArea = fx$sa, rasterToMatch = fx$rtm), extra),
    times = list(start = 0, end = 1))))
}

test_that("init without disturbanceDT or a local CSV errors and does not fetch", {
  skip_on_cran()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  mp <- local_module_copy()
  expect_error(runInit(mp), "no file .*disturbanceDT.csv.*supply `disturbanceDT` as an object")
  expect_equal(log$calls, character())
})

test_that("init with a supplied disturbanceDT works and does not fetch", {
  skip_on_cran()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  mp <- local_module_copy()
  sim <- runInit(mp, extra = list(disturbanceDT = tinyDT()))
  expect_s4_class(sim, "simList")
  expect_equal(sim$disturbanceDT, tinyDT())
  expect_equal(log$calls, character())
})

test_that("init with a local disturbanceDT.csv in the module data folder works", {
  skip_on_cran()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  mp <- local_module_copy(withCsv = tinyDT())
  sim <- runInit(mp)
  expect_equal(nrow(sim$disturbanceDT), 1L)
  expect_equal(sim$disturbanceDT$dataClass, "potentialMining")
  expect_equal(log$calls, character())
})

mifDT <- function(url) {
  data.table::data.table(dataName = "roads", dataClass = "paved", classToSearch = "ROAD",
                         fieldToSearch = "", URL = url, fileName = "tiles.zip",
                         dataType = "mif")
}

test_that("a MIF layer with an empty prepared cache errors and does not fetch", {
  skip_on_cran()
  fx <- fixtureSpace()
  for (url in c("https://example.invalid/tiles.zip",
                "https://drive.google.com/file/d/1AbCdEfGhIjKlMnOpQrStUvWxYz012345/view")) {
    log <- new.env(); log$calls <- character()
    local_offline(log)
    dest <- tempfile("dl_"); dir.create(dest)
    expect_error(
      suppressMessages(createDisturbanceList(mifDT(url), dest, fx$sa, "UT", fx$rtm, FALSE)),
      "not in the cache.*Supply the layer through prepInputs.*or as an object")
    expect_equal(log$calls, character())
  }
})

test_that("a MIF layer with a populated prepared cache is read from the cache", {
  skip_on_cran()
  fx <- fixtureSpace()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  flName <- paste("UT", "roads", "paved", "ROAD", 1, sep = "_")
  intDir <- file.path(dest, flName); dir.create(intDir)
  cached <- terra::vect(matrix(c(10,10, 20,10, 20,20, 10,20, 10,10), ncol = 2, byrow = TRUE),
                        type = "polygons", crs = terra::crs(fx$sa))
  terra::writeVector(cached, file.path(intDir, paste0(flName, "_", studyAreaDigest(fx$sa), ".shp")),
                     filetype = "ESRI Shapefile")
  out <- suppressMessages(createDisturbanceList(mifDT("https://example.invalid/tiles.zip"),
                                                dest, fx$sa, "UT", fx$rtm, FALSE))
  expect_s4_class(out$roads$paved, "SpatVector")
  expect_equal(nrow(out$roads$paved), 1L)
  expect_equal(log$calls, character())
})

test_that("a MIF layer prepared under an older digest, without its tiles, stops and says what to do", {
  skip_on_cran()
  fx <- fixtureSpace()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  flName <- paste("UT", "roads", "paved", "ROAD", 1, sep = "_")
  intDir <- file.path(dest, flName); dir.create(intDir)
  # What an installation from before studyAreaDigest() holds: the prepared layer of this very area
  oldFile <- paste0(flName, "_", digest::digest(fx$sa), ".shp")
  old <- terra::vect(matrix(c(10,10, 20,10, 20,20, 10,20, 10,10), ncol = 2, byrow = TRUE),
                     type = "polygons", crs = terra::crs(fx$sa))
  terra::writeVector(old, file.path(intDir, oldFile), filetype = "ESRI Shapefile")
  run <- function() suppressMessages(createDisturbanceList(mifDT("https://example.invalid/tiles.zip"),
                                                           dest, fx$sa, "UT", fx$rtm, FALSE))
  msg <- tryCatch({run(); "no error"}, error = conditionMessage)
  expect_match(msg, oldFile, fixed = TRUE)              # the file it does not trust
  expect_match(msg, "does not show which study area")   # why
  expect_match(msg, "put the original .mif tiles", fixed = TRUE)
  expect_match(msg, "known source")
  expect_equal(log$calls, character())
  # following the advice works, and the old file is left alone
  tile <- terra::vect(terra::ext(fx$sa), crs = terra::crs(fx$sa))
  tile$ROAD_class <- 5
  terra::writeVector(tile, file.path(intDir, "tile1.mif"), filetype = "MapInfo File")
  expect_equal(nrow(run()$roads$paved), 1L)
  expect_true(file.exists(file.path(intDir, oldFile)))
})

test_that("a MIF layer whose .mif tiles are already in the cache folder is processed without a fetch", {
  skip_on_cran()
  fx <- fixtureSpace()
  log <- new.env(); log$calls <- character()
  local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  intDir <- file.path(dest, paste("UT", "roads", "paved", "ROAD", 1, sep = "_")); dir.create(intDir)
  tile <- function(x0, x1, value) {
    v <- terra::vect(matrix(c(x0,0, x1,0, x1,100, x0,100, x0,0), ncol = 2, byrow = TRUE),
                     type = "polygons", crs = terra::crs(fx$sa))
    v$ROAD_class <- value
    v
  }
  terra::writeVector(tile(0, 50, 5), file.path(intDir, "tile1.mif"), filetype = "MapInfo File")
  terra::writeVector(tile(50, 100, 6), file.path(intDir, "tile2.mif"), filetype = "MapInfo File")
  out <- suppressMessages(createDisturbanceList(mifDT("https://example.invalid/tiles.zip"),
                                                dest, fx$sa, "UT", fx$rtm, FALSE))
  expect_s4_class(out$roads$paved, "SpatVector")
  expect_gte(nrow(out$roads$paved), 1L)
  expect_equal(log$calls, character())
})

mifTile <- function(sa, x0, x1, value, field = "ROAD_class") {
  v <- terra::vect(matrix(c(x0,0, x1,0, x1,100, x0,100, x0,0), ncol = 2, byrow = TRUE),
                   type = "polygons", crs = terra::crs(sa))
  v[[field]] <- value
  v
}
seedTiles <- function(dest, tiles, nm = "UT_roads_paved_ROAD_1") {
  intDir <- file.path(dest, nm); dir.create(intDir, showWarnings = FALSE)
  for (i in seq_along(tiles))
    terra::writeVector(tiles[[i]], file.path(intDir, paste0("tile", i, ".mif")),
                       filetype = "MapInfo File")
  intDir
}

test_that("a cache with a single intersecting tile works", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  seedTiles(dest, list(mifTile(fx$sa, 0, 50, 5)))
  out <- suppressMessages(createDisturbanceList(mifDT("https://example.invalid/t.zip"),
                                                dest, fx$sa, "UT", fx$rtm, FALSE))
  expect_s4_class(out$roads$paved, "SpatVector")
  expect_gte(nrow(out$roads$paved), 1L)
})

test_that("one intersecting tile among tiles wholly outside the study area works", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  seedTiles(dest, list(mifTile(fx$sa, 0, 50, 5), mifTile(fx$sa, 500, 600, 6)))
  out <- suppressMessages(createDisturbanceList(mifDT("https://example.invalid/t.zip"),
                                                dest, fx$sa, "UT", fx$rtm, FALSE))
  expect_s4_class(out$roads$paved, "SpatVector")
})

test_that("a cache whose tiles all lie outside the study area gives no layer, not an error", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  seedTiles(dest, list(mifTile(fx$sa, 500, 600, 6)))
  out <- suppressMessages(createDisturbanceList(mifDT("https://example.invalid/t.zip"),
                                                dest, fx$sa, "UT", fx$rtm, FALSE))
  expect_null(out$roads$paved)
})

test_that("a blank or NA URL MIF row with no cache stops with the cache error", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  for (u in list("", NA_character_)) {
    dest <- tempfile("dl_"); dir.create(dest)
    expect_error(suppressMessages(
      createDisturbanceList(mifDT(u), dest, fx$sa, "UT", fx$rtm, FALSE)),
      "not in the cache.*Supply the layer through prepInputs.*or as an object")
  }
  expect_equal(log$calls, character())
})

test_that("a blank or NA URL MIF row reads the local cache, also with a factor dataType", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  seedTiles(dest, list(mifTile(fx$sa, 0, 50, 5), mifTile(fx$sa, 50, 100, 6)))
  for (u in list("", NA_character_)) {
    DT <- mifDT(u); DT[, dataType := factor(dataType)]
    out <- suppressMessages(createDisturbanceList(DT, dest, fx$sa, "UT", fx$rtm, FALSE))
    expect_s4_class(out$roads$paved, "SpatVector")
  }
})

test_that("the proportions diagnostic prepares only the table's own sources, no Drive reference", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  urls <- character()
  fake <- function(url, ...) {
    urls <<- c(urls, url)
    v <- terra::vect(matrix(c(10,10, 40,10, 40,40, 10,40, 10,10), ncol = 2, byrow = TRUE),
                     type = "polygons", crs = terra::crs(fx$sa))
    v$Class <- "x"; v
  }
  old <- get("prepInputs", envir = globalenv())
  assign("prepInputs", fake, envir = globalenv())
  withr::defer(assign("prepInputs", old, envir = globalenv()))
  DT <- data.table::data.table(fileName = "layer1.shp", dataType = "shapefile",
                               dataClass = "roads", URL = "https://example.invalid/pinned/layer1.zip")
  dest <- tempfile("dl_"); dir.create(dest)
  suppressMessages(suppressWarnings(
    checkDisturbanceProportions(DT, dest, fx$sa, fx$rtm)))
  expect_equal(urls, "https://example.invalid/pinned/layer1.zip")
  expect_false(any(grepl("drive.google", urls)))
})

test_that("a .mif.xml sidecar or a directory named .mif does not count as a tile", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  intDir <- seedTiles(dest, list())
  file.create(file.path(intDir, "tile1.mif.xml")); dir.create(file.path(intDir, "x.mif"))
  expect_error(suppressMessages(createDisturbanceList(mifDT("https://example.invalid/t.zip"),
                                                      dest, fx$sa, "UT", fx$rtm, FALSE)),
               "not in the cache")
})

test_that("the proportions diagnostic does not fetch a MIF row", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  dest <- tempfile("dl_"); dir.create(dest)
  seedTiles(dest, list(mifTile(fx$sa, 0, 50, 5), mifTile(fx$sa, 50, 100, 6)))
  expect_error(suppressMessages(
    createDisturbanceList(mifDT("https://example.invalid/t.zip"), dest, fx$sa, "UT", fx$rtm, TRUE)),
    "proportions.*MIF")
  expect_equal(log$calls, character())
})

test_that("the proportions diagnostic with only potential rows prepares nothing and does not fail", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  DT <- data.table::data.table(fileName = "p.shp", dataType = "shapefile",
                               dataClass = "potentialWind", URL = "https://example.invalid/p.zip")
  dest <- tempfile("dl_"); dir.create(dest)
  expect_no_error(suppressMessages(
    checkDisturbanceProportions(DT, dest, fx$sa, fx$rtm)))
  expect_equal(log$calls, character())   # prepInputs guard never called
})

test_that("the proportions diagnostic whose only layer is empty does not fail", {
  skip_on_cran()
  fx <- fixtureSpace(); log <- new.env(); log$calls <- character(); local_offline(log)
  calls <- 0L
  fake <- function(url, ...) {
    calls <<- calls + 1L
    r <- terra::rast(fx$rtm); terra::values(r) <- 0; r
  }
  old <- get("prepInputs", envir = globalenv())
  assign("prepInputs", fake, envir = globalenv())
  withr::defer(assign("prepInputs", old, envir = globalenv()))
  DT <- data.table::data.table(fileName = "e.tif", dataType = "raster",
                               dataClass = "roads", URL = "https://example.invalid/e.zip")
  dest <- tempfile("dl_"); dir.create(dest)
  expect_no_error(suppressMessages(suppressWarnings(
    checkDisturbanceProportions(DT, dest, fx$sa, fx$rtm))))
  expect_equal(calls, 1L)
})
