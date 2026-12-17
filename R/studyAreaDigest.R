# Digest of the geometry and CRS of the study area, as one string that can be part of a file name. The
# attributes of the study area are left out: they do not change what is cropped. digest::digest() of
# a SpatVector digests the R object around an external pointer: it does not see the geometry, and it
# changes when the object's data is accessed. .robustDigest() does not see the CRS. The CRS enters by
# its PROJ string and code, not its full text, whose labels can change when a layer is saved and read.
studyAreaDigest <- function(studyArea) {
  if (!inherits(studyArea, "SpatVector")) studyArea <- terra::vect(studyArea)
  geometry <- unlist(reproducible::.robustDigest(studyArea[, 0]), use.names = FALSE)
  code <- unlist(terra::crs(studyArea, describe = TRUE)[c("authority", "code")], use.names = FALSE)
  digest::digest(c(geometry, terra::crs(studyArea, proj = TRUE), as.character(code)))
}
