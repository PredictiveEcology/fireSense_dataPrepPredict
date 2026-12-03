# fireSense_dataPrepPredict (development version)

* A prediction run reads its stored spread fits with `fireSenseUtils::readFitLedger("spread", ..., doFit = FALSE)`: when the ledger file named by `spreadFitFilename` is missing or empty (a hindcast with no ledger of its own), it reads the newest production fits (`"latest"`) instead of stopping. Needs fireSenseUtils with `readFitLedger()` (Depends-on PredictiveEcology/fireSenseUtils, number below); the `reqdPkgs` floor is to be set when it is bumped.

* A hindcast's `youngAge` takes the fires (and cuts) after the data year from `disturbancePixelsByYear` when `fireSense_dataPrepFit` made one (Biomass_borealDataPrep `ageDisturbanceSources = "all"`), as the fit does; otherwise from `historicalFireRaster` or `firePolysForAge`, as before.

* `ELFlabels()` reads the ELF of each cell with `fireSenseUtils::elfCellLabels()`, the lookup `fireSense_spreadPredict` uses too, instead of its own copy. The set it returns is now the labels of the cells (`unique()`, without `NA`): a category no cell has is no longer in it. Needs fireSenseUtils with `elfCellLabels()` (Depends-on PredictiveEcology/fireSenseUtils#244); the `reqdPkgs` floor is set after that merges.

* `fireSense_igAndEscapePred_Covariates` has a `coreFraction` column, the share of each coarse pixel's flammable cells that are core (`fireSenseUtils::addCoreFraction()` on `flammableRTM` and `rasterToMatchLargeELF`, with `igAggFactor`, which is forced to the fit module's value), as `fireSense_dataPrepFit` gives it to the fit. `fireSense_ignitionPredict`'s year climate term averages the core pixels only, as the fit does; without the column it would average the buffer too. It does not depend on the year, so it is kept in the module and remade only when `flammableRTM`, `rasterToMatchLargeELF` or `igAggFactor` change. A pixel with no flammable cell gets 0 with one warning. A multi-ELF categorical raster or none gives 1. Needs fireSenseUtils (>= 0.2.3.9183).
* `fitFileSuffix` is removed: in a run without `fireSense_dataPrepFit`, name the ledger to predict from in full (`spreadFitFilename`); `"latest"` takes each ELF's newest usable fit from any ledger file. The stop for a ledger with no fit for the study area names `spreadFitFilename`.
* `lightningMaps` and `ignitionFitRTM` are now built here whenever they are NULL when the ignition covariates are made, not only when no other module declares them. `fireSense_dataPrepFit` declares both but makes neither when it skips its ignition prep (`skipUnusedFitPrep`, a ledger ignition fit reused), which left `fireSense_ignitionPredict` without `ignitionFitRTM`. Runs where `fireSense_dataPrepFit` makes them, or is absent, are unchanged.

* A hindcast or forecast with a `~ 1` spread fit (no spread climate variable, so `climateVariablesForFire$spread` is empty) stopped when the covariates were built (`terra` cannot select no layer). The spread covariate table now has `pixelID` and `youngAge` and the fuels, with no climate column; the ignition covariates are unchanged. Together with `fireSenseUtils::climateRasterToDataTable()` returning a table for no raster (PredictiveEcology/fireSenseUtils, null-arm hindcasts of `fireSense_dataPrepFit`).

* A hindcast of year Y built `youngAge` differently from the fit, for the spread and the ignition covariates: it used the cohort ages and the data year's time since disturbance as they were, and did not see a fire between the data year and Y (youngAge was 2.8% of burned pixels in ELF 6.6.2 in 2010, 1.5% in the fit). It now resolves it as `fireSense_dataPrepFit` does: the data year's time since disturbance aged to Y and every fire after it, from `fireSenseUtils::youngAgeAtYear()` (spread) and `fireSenseUtils::prepare_FuelCovsCoarseByYear()` (ignition), with the fires from `historicalFireRaster`, else `firePolysForAge` (`fireSenseUtils::firePixelsByYear()`, as the fit chooses). Fuel, non-forest land cover and treed wetland are cleared where `youngAge` is 1 in the covariate table itself (`fireSenseUtils::clearYoungAge()`, which the ignition fit uses), so a fit on log-scale fuel, for which `fireSense_spreadPredict` clears only the indicators, is right too. A hindcast with `nonForestCanBeYoungAge = FALSE` stops, as the fit does (`fireSenseUtils::stopIfNonForestCannotBeYoung()`). New inputs `firePolysForAge` and `historicalFireRaster` (from `fireSense_dataPrepFit`); a hindcast with neither stops. Hindcast covariates, and so their cache keys, change. Forecasts (a module simulates `cohortData`) are unchanged. Needs the fireSenseUtils version after PredictiveEcology/fireSenseUtils#239 merges; the `reqdPkgs` floor is set after that merge's version bump.

* New parameters `replaySave` (default `FALSE`) and `replayFrom` (default `NA`): no change unless set. `replaySave = TRUE` writes, once after the first covariate build, the spread-prediction inputs that do not depend on the spread parameters to `outputPath(sim)` through SpaDES.core's `outputs()` (its `save` event): `fireSense_SpreadCovariates`, `flammableRTM`, `rasterToMatch`, `rasterToMatchELF`, `rasterToMatchLargeELF`, `studyAreaWithSpreadParams`, `nonEscapedFireSizesHa`, `ignitionFirePoints` and `firePolys` (those present), as `replay_<name>_year<time>.<ext>`: `.tif` (`terra::writeRaster()`, keeps categories), `.gpkg` for vectors (`terra::writeVector()`; `firePolys` stacked into one, element names in a column), `.qs2` for tables and `studyAreaWithSpreadParams` (its list columns survive). `replayFrom = <that folder>` reads them back in `.inputObjects` through `inputs()`/`loadFiles()` and schedules no covariate event, so a job needs no climate, vegetation, fit or ELF module. The module declares the objects other modules make as inputs only. `qs2` is now in `reqdPkgs`.

* Inside one year (the reps of a hindcast, `fireTimeStep` < 1) the ignition and spread covariates are built once, not at every step. They are rebuilt when the year, the climate, `cohortData`, `pixelGroupMap`, `flammableRTM`, `landcoverDT`, `rstLCC_RTM`, the non-forest time since disturbance, `lightningMaps` (ignition) or the fitted rows (`studyAreaWithSpreadParams`: ELF, polygons, fitted parameter names) changed; inputs are compared by rlang::hash() of their values (`covariatesBuilt()`, `inputDigest()`). Same covariates; their `year` label is the first step's time. About 12 s per rep saved on a hindcast year.
* The land cover of the per-ELF fuel sets (`mod$ELFrstLCC`, `mod$ELFlandcoverDTs`) was made once per run and never refreshed, so a change of `rstLCC_RTM` or `flammableRTM` inside a run was not seen; it is now made again when either changed. `rlang` is in `reqdPkgs`.

* `dataYear` defaults to 2020 (was 2011), the default of Biomass_core, Biomass_borealDataPrep, Biomass_speciesData and burnSummaries, and may be up to 2025. `.inputObjects` stops when another module has a different `dataYear` (`SpaDES.core::paramCheckOtherMods()`). It is read only when `fireSense_dataPrepFit` does not supply the land cover, stand age and non-forest time since disturbance (a run that only predicts), so runs with `fireSense_dataPrepFit` predict as before.

* A run without `fireSense_dataPrepFit` (one that only predicts) now works: `.inputObjects` reads the stored fits of the ELFs the study area touches from the SpreadFit ledger (`predictInputsFromLedger()`, with `fireSenseUtils::readSpreadFitLedger()`), sets the per-ELF `sppEquivs`, `nonForestedLCCGroupsList` and `missingLCCgroupList`, asks canClimateData for the fits' climate variables (`climateVariables`, `climateVariablesForFire`; the 'MDC' default made the ignition covariates fail with "[subset] invalid name(s)"), and makes `lightningMaps` (`fireSenseUtils::prepare_LightningData()`). `prepIgAndEscPredictData` makes `ignitionFitRTM`, the coarse grid of the ignition covariates, unless another module supplies it (`fireSense_ignitionPredict` stopped on a NULL one). New parameters `fitFileSuffix`, `spreadFitFilename`, `spreadFitGoogleDriveFolder` (as in `fireSense_dataPrepFit`). A `studyAreaWithSpreadParams` supplied as `NULL` predicts without stored fits, as before.
* Over several ELFs (`.ELFind` of a `studyAreaLarge`), each simulated ELF keeps its row of `studyAreaWithSpreadParams` (only the first was kept).

- The ignition covariate event keeps the part of the coarse covariates that does not change from year to year (`fireSenseUtils::fuelCovsStatic()`) in `mod$fuelCovsStatic`, one per fuel set, and passes it to `prepare_FuelCovsCoarse(static = )` each year; it stores the `static` the call hands back, which the package rebuilds when land cover or `flammableRTM` changes. Same covariates, about 0.2 s less per fuel set and simulated year on the 11.3 NRV state. Needs the fireSenseUtils version after PredictiveEcology/fireSenseUtils#191 merges; the `reqdPkgs` floor is set after that merge's version bump.
- The ignition and escape covariate table now keeps a coarse cell that holds a non-flammable pixel, as fireSenseUtils >= 0.2.3.9111 (`fuelCovsToCoarse()`) does; before, such a cell got `NA` and its row was dropped, with its ignitions. The tests now expect that row. Needs fireSenseUtils >= 0.2.3.9111.
- A hindcast saw the fires it predicts when its year was a SCANFI year (1990, 1995, ..., 2020): `init` took the vegetation of the data year not after the start year, and SCANFI of year Y already shows year Y's burns. The fit pairs a fire year with the data year strictly before it (`fireSense_dataPrepFit`, `fireSenseUtils::dataYearElement(before = TRUE)`). A hindcast (no module simulates `cohortData`) now does the same, so a hindcast of 1990 uses 1985's vegetation and a hindcast of the first data year stops. Forecasts are unchanged: objects no module simulates still take the data year not after the start year, so an NRV run from 2020 uses 2020's land cover. Hindcast years Y+1 (1986, 1991, ...) are unchanged. Needs fireSenseUtils >= 0.2.3.9099.
- In a single-ELF run, `blendNeighbourELFs = TRUE` (the default) drops every neighbour ELF in the ledger rows, because `rasterToMatchLargeELF` labels no ELF there. That is expected, so it is now one message naming the neighbours instead of a warning for each. A neighbour that cannot be blended in a run where `rasterToMatchLargeELF` does label ELFs is still dropped with a warning.
- `sf` is now in `reqdPkgs` (`sf::st_read` is used).
- One rule for the vegetation a run predicts with, in place of the `vegetationYear` parameter (removed): the latest available. In a forecast that is the simulated `cohortData` and `pixelGroupMap` (e.g. from Biomass_core), read by every covariate event and never replaced by this module. When no module simulates an object (a hindcast: no vegetation module, times in a past year), `init` sets it to the element of its `fireSense_dataPrepFit` per-year list (`cohortDatas`, `pixelGroupMaps`, `landcoverDTs`, `nonForest_timeSinceDisturbances`, `rstLCCs`, `flammableRTMs`, `standAgeMaps`) of the data year closest to and not after the start year (`fireSenseUtils::dataYearElement()`, the rule the fit matches fire years to data years with). Land cover, which no module simulates, is the latest real data year in every run, so an NRV run from 2020 uses 2020's data, as before. `ageNonForest` runs in every run but ages time since disturbance by the whole calendar years passed since the last event: 0 inside one year (the reps of a hindcast, whose burns count from the next year, as in the fit), 1 per year as before. `dataYear` is again the only year of the module's own fallbacks. Needs fireSenseUtils >= 0.2.3.9093.
- A cached `init` lost the objects it sets. SpaDES.core restores only `createsOutput` objects on a cache hit, and `climateVariablesForFire`, `cohortData`, `flammableRTM`, `landcoverDT`, `pixelGroupMap`, `rstLCC_RTM` and `standAgeMap` (set by `Init`, from the per-year lists with `vegetationYear`) were declared only as inputs, so a hit left `pixelGroupMap` and `cohortData` `NULL` (`compareGeom(NULL, ...)` in `getClimateRasters`) and the other vegetation as supplied rather than the year's. They are now also declared as outputs.
- New parameter `vegetationYear` (integer, default `NA`: no change). When set, `Init` takes that year's `year<vegetationYear>` element of `fireSense_dataPrepFit`'s per-year lists (`cohortDatas`, `pixelGroupMaps`, `landcoverDTs`, `nonForest_timeSinceDisturbances`, `rstLCCs`, `flammableRTMs`, `standAgeMaps`, now declared as inputs) in place of the last-year objects, stops with a message if one is missing, and does not schedule `ageNonForest`, so vegetation and time since disturbance stay as in that year over all simulated years. It also replaces `dataYear` in the module's own fallbacks. For hindcasts of an observed year.
- The message for an unset `.studyAreaName` comes from `reproducible::studyAreaName(notSupplied = ".studyAreaName")` (PredictiveEcology/reproducible#638), so it reads the same in every module that uses it: "`.studyAreaName` not supplied; using a hash of `<object>`: <hash>". With an older reproducible the name is the same and there is no message.

# fireSense_dataPrepPredict 1.1.0

This release makes the data prepared for forecasting match the data the models were fitted on. Fuel types, land-cover groups and young-forest rules are now taken from each fitted model rather than worked out again from the forecast area, so a model is never asked to predict with inputs it was not trained on. Several errors that stopped forecasts, or quietly used the wrong data, are fixed: neighbouring regions' fits were sometimes picked up, rock was not treated as non-flammable, and climate maps from a previous year could be reused.

Each year's fuel maps are now built once instead of twice, which saves time. Settings shared across the fireSense modules now come from one place, so they no longer drift apart. Projects that list the forecast modules by name need the new lower-case names, and models fitted with the older "other fuel" covariate must be refitted.

- The spread fuel roles came from row 1 of `sim$studyAreaWithSpreadParams`, by position, but that object holds every ledger row touching the study area: a single-ELF run of 13.1 took neighbour 4.2.2's row and stopped on its `other_agb` term. Rows are now matched by `polygonID`: the simulated ELF's (`sim$.ELFind`) comes first and a missing one stops. New parameter `blendNeighbourELFs` (default `TRUE`): `FALSE` keeps only that row; `TRUE` also keeps neighbours that are fitted with the current fuel covariates, labelled in `sim$rasterToMatchLargeELF` and present in the named `sppEquivs`/`nonForestedLCCGroupsList`/`missingLCCgroupList`, and drops the rest with a warning. A single-ELF run's `rasterToMatchLargeELF` labels no neighbour, so it predicts with its own row either way. `studyAreaWithSpreadParams` is now also an output, so a cached covariate event restores the reduced rows.

# fireSense_dataPrepPredict 1.0.4.9012

- A comment said `treedWetland_agb` is not on the `logMinB()` floor scale. In `domSecWetland` mode it is (`fireSenseUtils::fireSenseCovariatesCreate()` logs it like `dom_agb_*` and `sec_agb_*`); only the species-mode 0/1 `treedWetland` is not. Comment only, no behaviour change.

- Treed wetland is predicted only when the fit has its term (`treedWetland_agb`, or an older fit's `treedWetland`): `fireSense_dataPrepFit`'s new `minCovariateProp` leaves it out of ELFs with little treed wetland, whose AGB is then ordinary `dom_agb_*`/`sec_agb_*` fuel. `fuelClassRolesFromTermNames()` returns `treedWetland` and it is passed to `fireSenseUtils::fireSenseCovariatesCreate()`. Needs fireSenseUtils >= 0.2.3.9081 (PredictiveEcology/fireSenseUtils#129).
- The fuel classes are made once per year, not twice: the ignition and spread covariates are built from the same `cohortData`, `pixelGroupMap`, `flammableRTM`, `landcoverDT`, `sppEquiv` and `cutoffForYoungAge`, so whichever event runs first makes them with `fireSenseUtils::cohortsToFuelClasses(asTable = TRUE)` and the second reuses them through `fireSenseCovariatesCreate(fuelClassTable =)`. The second event builds its own if `cohortData`, `pixelGroupMap` or `flammableRTM` changed in between. The covariates are identical. Needs the `fireSenseUtils` change that adds `asTable` and `fuelClassTable` (PredictiveEcology/fireSenseUtils#121).

- The pooled `other_agb` spread covariate is gone, and `fuelCovariates = "domSecOther"` is renamed `"domSecWetland"` in the call to `fireSenseUtils::fireSenseCovariatesCreate()`: prediction builds `dom_agb_<class>`, `sec_agb_<class>` and `treedWetland_agb`. A fitted model with an `other_agb` term now stops with a message to refit, instead of being predicted without that term. Needs the `fireSenseUtils` change that renames the value (PredictiveEcology/fireSenseUtils#116).

- reqdPkgs now lists `LandR`, `reproducible` and `SpaDES.core`, which the module calls (`LandR::.compareRas`, `postProcess`, `Cache`, `asPath`, `.suffix`, `paramCheckOtherMods`); it relied on another module attaching them. Version 1.0.4.9010.

- `fireSense_EscapePredict` no longer exists (`fireSense_ignitionPredict` predicts ignition and escape): it is removed from the
  `whichModulesToPrepare` default (now `fireSense_ignitionPredict` and `fireSense_spreadPredict`) and naming it stops with a message.

- With one fitted ELF, the covariates (and that ELF's `landcoverDT`) are built from that ELF's groups in `nonForestedLCCGroupsList` and
  `missingLCCgroupList` whenever those are present, as with several ELFs. Before, a predict-only run with one ELF used the
  module default `nonForestedLCCGroups` (`nf`) and the spread prediction failed on the fitted `nfLCC_*` terms.

- `loadOrder` and the `whichModulesToPrepare` default and comparisons use the renamed `fireSense_ignitionFit`, `fireSense_spreadFit`,
  `fireSense_ignitionPredict` and `fireSense_spreadPredict` (formerly `fireSense_IgnitionFit`, `fireSense_SpreadFit`,
  `fireSense_IgnitionPredict`, `fireSense_SpreadPredict`). A project setting `whichModulesToPrepare` must use the new names.


- `forestedLCC`, `cutoffForYoungAge`, `nonForestCanBeYoungAge`, `flammabilityThreshold`,
  `fuelClassCol` and `igAggFactor` now default to `fireSenseUtils`'s shared constants
  (`fireSenseForestedLCC`, `fireSenseYoungAgeCutoff`, `fireSenseNonForestCanBeYoungAge`,
  `fireSenseFlammabilityThreshold`, `fireSenseFuelClassCol`, `fireSenseIgAggFactor`), as
  `nonflammableLCC` already did, so a fit and its predictions cannot silently use different
  values. Values are unchanged. New parameter `scanfiVersion` (default
  `fireSenseUtils::fireSenseSCANFIVersion`), the SCANFI land-cover version used when this module
  builds its own land cover, passed to `makeFireSenseLCC()`. `fireSenseCovariatesCreate()` is now
  called with `::`, not `:::` (it is exported). Needs `fireSenseUtils@development (>= 0.2.3.9062)`.
  Version 1.0.4.9006.
- Fixed: `nonflammableLCC`'s default (`c(0, 20, 31, 32, 33)`) missed SCANFI's rock/exposed code
  (`30`), so rock entered predictions as flammable non-forest. The default now comes from
  `fireSenseUtils::fireSenseNonflammableLCC`, the single source of truth `makeFireSenseLCC()`
  also uses. Needs `fireSenseUtils@development (>= 0.2.3.9060)`. Version 1.0.4.9005.
- `prepare_SpreadPredict()` now passes `rstLCC` to `fireSenseCovariatesCreate()` (previously never
  passed, so `treedWetland` never appeared). It now also reads `sim$studyAreaWithSpreadParams`
  (the fitted SpreadFit ledger rows `fireSense_ELFs` supplies, also read undeclared by
  `fireSense_SpreadPredict`): when an ELF's fitted parameter names include `dom_agb_<class>`/
  `sec_agb_<class>` (new `fuelClassRolesFromTermNames()`), prediction builds that ELF's
  `dom_agb_<class>`/`sec_agb_<class>`/`other_agb`/`treedWetland_agb` columns using THOSE classes,
  not the classes that happen to dominate the prediction area. An older, per-species fit (no such
  terms), or no fitted parameters yet, predicts as before: the previous one-column-per-fuel-class
  covariates. Needs `fireSenseUtils@development (>= 0.2.3.9057)`. Version 1.0.4.9004.

- `studyArea` is now a declared input. `.inputObjects` used it to mask the fire polygons, land cover and stand age it
  makes, but an undeclared object is not visible there, so it was always `NULL` and nothing was masked. It also made
  an unset `.studyAreaName` come from the extent of `rasterToMatch` in `.inputObjects` but from `studyArea` in `Init`.
  That `rasterToMatch` fallback is removed: without a `studyArea`, an unset `.studyAreaName` stays `NA`.
- New parameter `.studyAreaName` (default `NA`). The module already read `P(sim)$.studyAreaName` without defining it,
  so it was always `NULL`, whatever the user set. Left `NA`, it becomes a hash of `studyArea` (or of the extent of
  `rasterToMatch`), as in Biomass_borealDataPrep. It names the study area in the landcover file
  (`rstLCC_<dataYear>_<studyAreaName>.tif`) and in cache tags, so caches built before this rebuild.
- Several fitted ELFs in one study area: with `sppEquivs`, `nonForestedLCCGroupsList` and `missingLCCgroupList` from `fireSense_dataPrepFit` (one element per ELF), every ELF's fuel covariates are made for every pixel, each with its own species table, non-forest groups and `landcoverDT`, and merged by `pixelID` (spread) or by layer (ignition). `fireSense_SpreadPredict` and `fireSense_IgnitionPredict` then apply each ELF's model to its own columns. One ELF works as before.

# fireSense_dataPrepPredict 1.0.2

First release from `development` since `main` was last updated (2022-02-28). Full history: https://github.com/PredictiveEcology/fireSense_dataPrepPredict/compare/9b276ed...v1.0.2

## Breaking changes

- Removed input `PCAveg` (prcomp).
- Removed input `climateComponentsToUse` (character).
- Removed input `nonForest_timeSinceDisturbance` (RasterLayer).
- Removed input `projectedClimateLayers` (list).
- Removed input `rstLCC` (RasterLayer).
- Removed input `terrainDT` (data.table).
- Removed input `vegComponentsToUse` (character).
- Input `flammableRTM` is now `SpatRaster` (was `RasterLayer`).
- Input `pixelGroupMap` is now `SpatRaster` (was `RasterLayer`).
- Input `rstCurrentBurn` is now `SpatRaster` (was `RasterLayer`).
- Removed output `currentClimateLayers` (list).
- Removed output `fireSense_IgnitionAndEscapeCovariates` (data.table).
- Output `nonForest_timeSinceDisturbance` is now `SpatRaster` (was `RasterLayer`).
- Removed parameters: `ignitionFuelClassCol`, `missingLCCgroup`, `spreadFuelClassCol`.

## New features

- New inputs: `climateVariablesForFire`, `climateYear`, `currentClimateRasters`, `fireSense_IgnitionFitted`, `lightningMaps`, `missingLCCgroup`, `projectedClimateRasters`, `propFlammable`, `rasterToMatch`, `rstLCC_RTM`, `standAgeMap`.
- New outputs: `currentClimateRasters`, `fireSense_igAndEscapePred_Covariates`.
- New parameters: `.runInitialTime`, `dataYear`, `flammabilityThreshold`, `fuelClassCol`, `igAggFactor`, `nonForestCanBeYoungAge`, `nonflammableLCC`.

## Dependencies

- No longer depends on `raster`.
- Now depends on `terra`.

## Testing

- testthat suite and CI (`testthat-module`), including a snapshot of the module's inputs, outputs and parameters in `tests/testthat/test-metadata.R`.
