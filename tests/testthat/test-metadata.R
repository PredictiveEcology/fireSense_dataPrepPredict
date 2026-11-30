## The module's metadata is its public contract: a project using this module binds
## to these object names and classes. Renaming or retyping one breaks every caller,
## which is exactly the class of change the raster -> terra migration makes, so it is
## worth asserting here rather than discovering downstream.
##
## When a change is deliberate, update this file in the same commit and bump the
## module version to match: removed, renamed or retyped is a MAJOR bump.

test_that("module metadata parses", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_type(md, "list")
  expect_identical(md$name, moduleName)
})

test_that("inputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  inputs <- stats::setNames(md$inputObjects$objectClass, md$inputObjects$objectName)
  expect_identical(
    inputs[order(names(inputs))],
    c(.ELFind                  = "character",
      climateVariables         = "list",
      climateVariablesForFire  = "list",
      climateYear              = "numeric",
      cohortData               = "data.table",
      cohortDatas              = "list",
      currentClimateRasters    = "SpatRaster",
      disturbancePixelsByYear  = "list",
      firePolys                = "list",
      firePolysForAge          = "list",
      flammableRTM             = "SpatRaster",
      flammableRTMs            = "list",
      historicalFireRaster     = "SpatRaster",
      ignitionFirePoints       = "SpatVector",
      landcoverDT              = "data.table",
      landcoverDTs             = "list",
      lightningMaps            = "SpatRaster",
      missingLCCgroup          = "character",
      missingLCCgroupList      = "list",
      nonEscapedFireSizesHa    = "numeric",
      nonForest_timeSinceDisturbances = "list",
      nonForestedLCCGroups     = "list",
      nonForestedLCCGroupsList = "list",
      pixelGroupMap            = "SpatRaster",
      pixelGroupMaps           = "list",
      projectedClimateRasters  = "list",
      rasterToMatch            = "SpatRaster",
      rasterToMatchELF         = "SpatRaster",
      rasterToMatchLargeELF    = "SpatRaster",
      rstCurrentBurn           = "SpatRaster",
      rstLCC_RTM               = "SpatRaster",
      rstLCCs                  = "list",
      sppEquiv                 = "data.table",
      sppEquivs                = "list",
      standAgeMap              = "SpatRaster",
      standAgeMaps             = "list",
      studyArea                = "SpatVector",
      studyAreaWithSpreadParams = "sf")
  )
})

test_that("outputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  outputs <- stats::setNames(md$outputObjects$objectClass, md$outputObjects$objectName)
  expect_identical(
    outputs[order(names(outputs))],
    c(climateVariables                     = "list",
      climateVariablesForFire              = "list",
      cohortData                           = "data.table",
      currentClimateRasters                = "SpatRaster",
      fireSense_igAndEscapePred_Covariates = "data.table",
      fireSense_SpreadCovariates           = "data.table",
      flammableRTM                         = "SpatRaster",
      ignitionFitRTM                       = "SpatRaster",
      landcoverDT                          = "data.table",
      lightningMaps                        = "SpatRaster",
      missingLCCgroupList                  = "list",
      nonForest_timeSinceDisturbance       = "SpatRaster",
      nonForestedLCCGroupsList             = "list",
      pixelGroupMap                        = "SpatRaster",
      rstLCC_RTM                           = "SpatRaster",
      sppEquivs                            = "list",
      standAgeMap                          = "SpatRaster",
      studyAreaWithSpreadParams            = "sf")
  )
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    sort(c(".runInitialTime", ".studyAreaName", ".useCache", "blendNeighbourELFs", "cutoffForYoungAge", "dataYear",
           "fireTimeStep", "flammabilityThreshold", "forestedLCC", "fuelClassCol",
           "igAggFactor", "nonflammableLCC", "nonForestCanBeYoungAge", "scanfiVersion",
           "spreadFitFilename", "spreadFitGoogleDriveFolder", "sppEquivCol", "whichModulesToPrepare",
           "replayFrom", "replaySave"))
  )
})

test_that("loadOrder names the renamed fit modules", {
  ## moduleMetadata() does not return `loadOrder`, so read it from the parsed defineModule() call
  parsed <- parse(file.path(moduleRoot, paste0(moduleName, ".R")), keep.source = TRUE)
  dm <- Filter(function(e) grepl("^defineModule", paste(deparse(e), collapse = "")), as.list(parsed))
  lo <- eval(dm[[1]][[3]]$loadOrder)
  expect_true(all(c("fireSense_ignitionFit", "fireSense_spreadFit") %in% lo$after))
})
