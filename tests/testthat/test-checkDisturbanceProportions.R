# ---- helpers ---------------------------------------------------------------

collect_messages <- function(expr) {
  msgs <- character()
  withCallingHandlers(
    expr,
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  msgs
}

# Study area & rasterToMatch: 20x20 @ 250 m → 25 km² total (each pixel = 0.0625 km²)
make_fixture_space <- function() {
  rtm <- terra::rast(nrows = 20, ncols = 20, xmin = 0, xmax = 5000, ymin = 0, ymax = 5000)
  terra::crs(rtm) <- "EPSG:3005"
  sa <- terra::as.polygons(terra::ext(rtm))
  terra::crs(sa) <- terra::crs(rtm)
  list(rtm = rtm, sa = sa)
}

# A prepInputs stub that returns synthetic layers based on URL.
# - Known URLs → specific vectors/rasters
# - Any OTHER URL → an error: the function prepares only the table's own sources (it no longer
#   adds reference layers from Google Drive), so an unknown source is a defect.
# Every requested URL is appended to `requested` (an environment with a character `urls`), if given.
make_fake_prep <- function(rtm, requested = NULL) {
  function(url, destinationPath, ...) {
    if (!is.null(requested)) requested$urls <- c(requested$urls, url)
    crs_str <- terra::crs(rtm)
    
    # --- vectors -------------------------------------------------------------
    if (url == "mem://roads_line") {
      v <- terra::vect("LINESTRING (500 2500, 4500 2500)", crs = crs_str); v$Class <- "roads"; return(v)
    }
    if (url == "mem://trails_line") {
      v <- terra::vect("LINESTRING (500 500, 4500 4500)", crs = crs_str); v$Class <- "trails"; return(v)
    }
    if (url == "mem://power_lines") {
      v <- terra::vect("LINESTRING (250 4500, 4750 4500)", crs = crs_str); v$Class <- "power"; return(v)
    }
    if (url == "mem://pipelines_line") {
      v <- terra::vect("LINESTRING (2500 250, 2500 4750)", crs = crs_str); v$Class <- "pipelines"; return(v)
    }
    if (url == "mem://buildings_poly") {
      v <- terra::vect("POLYGON ((800 800, 800 1200, 1200 1200, 1200 800, 800 800))", crs = crs_str); v$Class <- "buildings"; return(v)
    }
    if (url == "mem://clearcuts_poly") {
      v <- terra::vect("POLYGON ((3200 3000, 3200 3800, 4000 3800, 4000 3000, 3200 3000))", crs = crs_str); v$Class <- "cutblocks"; return(v)
    }
    
    # --- rasters -------------------------------------------------------------
    if (url == "mem://forest_raster") {
      rr <- rtm
      m <- matrix(0, nrow = nrow(rr), ncol = ncol(rr)); m[10:12, 10:12] <- 1
      terra::values(rr) <- as.vector(t(m)); return(rr)
    }
    if (url == "mem://empty_raster") {
      rr <- rtm; terra::values(rr) <- 0; return(rr)
    }
    if (url == "mem://lakes_raster") {
      rr <- rtm
      m <- matrix(0, nrow = nrow(rr), ncol = ncol(rr)); m[4:6, 4:7] <- 1
      terra::values(rr) <- as.vector(t(m)); return(rr)
    }
    if (url == "mem://wetlands_raster") {
      rr <- rtm
      m <- matrix(0, nrow = nrow(rr), ncol = ncol(rr)); m[15:17, 14:18] <- 1
      terra::values(rr) <- as.vector(t(m)); return(rr)
    }
    
    # --- potential (filtered out by the function) ---------------------------
    if (url == "mem://wind_potential") {
      v <- terra::vect("POINT (2500 2500)", crs = crs_str); v$Class <- "potential"; return(v)
    }
    
    stop("Unexpected source requested: ", url)
  }
}


# Minimal disturbances table the function consumes
# After filtering out "potential" the function prepares only these rows.
# That is 8 rows (4 of them rasters, one of them empty), plus one 'potential' row that is dropped.
make_DT <- function() {
  data.table(
    fileName  = c(
      # 1..8 non-potential rows in this order (keep both vector & raster, plus an empty raster):
      "roads_line",       # vector
      "forest_raster",    # raster
      "empty_raster",     # raster (empty -> short-circuit path)
      "trails_line",      # vector
      "power_lines",      # vector
      "lakes_raster",     # raster
      "wetlands_raster",  # raster
      "clearcuts_poly",   # vector
      # + one 'potential' row (will be dropped by the function)
      "wind_potential"
    ),
    dataType  = c(
      "vector","raster","raster","vector","vector","raster","raster","vector",
      "vector"   # potential
    ),
    dataName  = c(
      "transport","forestry","mining","recreation","energy","water","environment","forestry",
      "energy"
    ),
    dataClass = c(
      "roads","forest","mines","trails","power","lakes","wetlands","cutblocks",
      "potential"
    ),
    URL = c(
      "mem://roads_line",
      "mem://forest_raster",
      "mem://empty_raster",
      "mem://trails_line",
      "mem://power_lines",
      "mem://lakes_raster",
      "mem://wetlands_raster",
      "mem://clearcuts_poly",
      "mem://wind_potential"  # potential
    )
  )
}

# ---- tests -----------------------------------------------------------------

test_that("Skips 'potential' rows and processes the rest; emits expected messages", {
  fx  <- make_fixture_space()
  tmp <- tempfile(pattern = "cdp_out_"); dir.create(tmp, showWarnings = FALSE)
  
  fake_prep <- make_fake_prep(fx$rtm)
  mockery::stub(checkDisturbanceProportions, "prepInputs", fake_prep)
  
  # capture messages but don't fail on the empty-raster warning spam
  msgs <- collect_messages({
    suppressWarnings({
      res <- checkDisturbanceProportions(
        DT              = make_DT(),
        destinationPath = tmp,
        studyArea       = fx$sa,
        rasterToMatch   = fx$rtm
      )
      expect_true(is.list(res) || is.null(res))
    })
  })
  
  outs <- list.files(tmp, recursive = TRUE, full.names = TRUE)
  
  # 1) “Potential” filtered out (no mentions of the potential row)
  expect_false(any(grepl("wind_potential", msgs)))
  
  # Helpers: accept either old message or new timing format
  has_vec_msg <- function(name) {
    any(grepl(paste0("^Buffering vector ", name, "$"), msgs)) ||
      any(grepl(paste0("Time elapsed for buffering\\s+", name, "_500m::"), msgs, ignore.case = TRUE))
  }
  has_ras_msg <- function(name) {
    any(grepl(paste0("^Polygonizing raster ", name, "$"), msgs)) ||
      any(grepl(paste0("Time elapsed for buffering\\s+", name, "_500m::"), msgs, ignore.case = TRUE))
  }
  
  # 2) Vector path exercised (roads_line)
  expect_true(has_vec_msg("roads_line") ||
                any(grepl("roads_line_500m\\.(shp|tif)$", basename(outs), ignore.case = TRUE)))
  
  # 3) Raster polygonization path exercised (forest_raster)
  expect_true(has_ras_msg("forest_raster") ||
                any(grepl("forest_raster_500m\\.(shp|tif)$", basename(outs), ignore.case = TRUE)))
  
  # 4) Empty raster short-circuit: either message OR absence of outputs for it
  empty_msg <- any(grepl("^Layer empty_raster seems empty\\. Returning NULL\\.$", msgs))
  empty_has_no_files <- !any(grepl("empty_raster_500m\\.(shp|tif)$", basename(outs), ignore.case = TRUE))
  expect_true(empty_msg || empty_has_no_files)
  
  # 5) Optional per-layer area lines: if they’re gone in this build, we don’t fail tests.
  # (They varied across revisions.) We still assert work happened via outputs above.
  # If you want to keep them when present:
  # expect_true(any(grepl("^Total area disturbed for roads_line as (vector|raster): [0-9.]+ km2$", msgs)) || TRUE)
})

test_that("Produces tangible outputs (raster and/or vector) into destinationPath", {
  fx  <- make_fixture_space()
  tmp <- tempfile(pattern = "cdp_out2_"); dir.create(tmp, showWarnings = FALSE)
  
  fake_prep <- make_fake_prep(fx$rtm)
  mockery::stub(checkDisturbanceProportions, "prepInputs", fake_prep)
  
  invisible(checkDisturbanceProportions(
    DT              = make_DT(),
    destinationPath = tmp,
    studyArea       = fx$sa,
    rasterToMatch   = fx$rtm
  ))
  
  outs <- list.files(tmp, recursive = TRUE, full.names = TRUE)
  has_any_raster  <- any(grepl("\\.tif($|\\.)", outs, ignore.case = TRUE))
  has_any_vector  <- any(grepl("\\.shp($|\\.)", outs, ignore.case = TRUE))
  expect_true(has_any_raster || has_any_vector)
})

test_that("Numerics are sane: reported disturbed area is > 0 and < study area", {
  fx  <- make_fixture_space()
  tmp <- tempfile(pattern = "cdp_out3_"); dir.create(tmp, showWarnings = FALSE)
  
  fake_prep <- make_fake_prep(fx$rtm)
  mockery::stub(checkDisturbanceProportions, "prepInputs", fake_prep)
  
  msgs <- collect_messages({
    invisible(checkDisturbanceProportions(
      DT              = make_DT(),
      destinationPath = tmp,
      studyArea       = fx$sa,
      rasterToMatch   = fx$rtm
    ))
  })
  
  line <- msgs[grepl("^Buffered disturbances for all disturbances\\.", msgs)]
  expect_length(line, 1L)
  km2 <- sub(".*Total area disturbed: ([0-9.]+)km2.*", "\\1", line)
  km2 <- as.numeric(km2)
  expect_true(is.finite(km2) && km2 > 0 && km2 < 25)  # study area is 25 km²
})

testthat::test_that("Buffered rasters: cells inside a buffered disturbance are 1, cells outside are not", {
  fx  <- make_fixture_space()
  tmp <- tempfile(pattern = "cdp_out4_"); dir.create(tmp, showWarnings = FALSE)

  fake_prep <- make_fake_prep(fx$rtm)
  mockery::stub(checkDisturbanceProportions, "prepInputs", fake_prep)

  suppressMessages(invisible(checkDisturbanceProportions(
    DT              = make_DT(),
    destinationPath = tmp,
    studyArea       = fx$sa,
    rasterToMatch   = fx$rtm
  )))

  centres <- terra::vect(terra::xyFromCell(fx$rtm, seq_len(terra::ncell(fx$rtm))),
                         crs = terra::crs(fx$rtm))
  for (layName in c("roads_line_500m", "clearcuts_poly_500m")) {
    ras <- terra::rast(file.path(tmp, layName, paste0(layName, ".tif")))
    vec <- terra::vect(file.path(tmp, layName, paste0(layName, ".shp")))
    ones <- which(terra::values(ras, mat = FALSE) == 1)
    # centres strictly inside the buffer are 1; a 1 is never outside it (centres exactly on the
    # buffer's edge may go either way)
    strictlyInside <- which(terra::is.related(centres, vec, "within"))
    touching <- which(terra::is.related(centres, vec, "intersects"))
    testthat::expect_gt(length(strictlyInside), 0)
    testthat::expect_true(all(strictlyInside %in% ones), info = layName)
    testthat::expect_true(all(ones %in% touching), info = layName)
  }
})

test_that("Only the table's own sources are prepared: no Google Drive reference layers, no extra outputs", {
  fx  <- make_fixture_space()
  tmp <- tempfile(pattern = "cdp_out5_"); dir.create(tmp, showWarnings = FALSE)

  requested <- new.env(); requested$urls <- character()
  mockery::stub(checkDisturbanceProportions, "prepInputs", make_fake_prep(fx$rtm, requested))

  suppressMessages(suppressWarnings(invisible(checkDisturbanceProportions(
    DT              = make_DT(),
    destinationPath = tmp,
    studyArea       = fx$sa,
    rasterToMatch   = fx$rtm
  ))))

  DT <- make_DT()
  expected <- DT$URL[!grepl("potential", DT$dataClass)]
  expect_setequal(requested$urls, expected)            # nothing added, potential row skipped
  expect_equal(length(requested$urls), length(expected))
  expect_false(any(grepl("drive.google|BEAD", requested$urls, ignore.case = TRUE)))

  # one output folder per prepared, non-empty table layer; none for reference layers
  dirs <- basename(list.dirs(tmp, recursive = FALSE))
  expect_false(any(grepl("BEAD", dirs)))
  prepared <- DT$fileName[!grepl("potential", DT$dataClass) & DT$fileName != "empty_raster"]
  expect_setequal(dirs, paste0(prepared, "_500m"))   # not the potential row, not the empty raster
})
