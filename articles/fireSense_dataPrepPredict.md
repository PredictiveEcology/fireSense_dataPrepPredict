---
title: "fireSense_dataPrepPredict Manual"
subtitle: "v.1.1.0.9016"
date: "Last updated: 2026-12-03"
output:
  bookdown::html_document2:
    toc: true
    toc_float: true
    theme: sandstone
    number_sections: false
    df_print: paged
    keep_md: yes
editor_options:
  chunk_output_type: console
bibliography: citations/references_fireSense_dataPrepPredict.bib
link-citations: true
always_allow_html: true
pkgdown:
  as_is: true
---

# fireSense_dataPrepPredict Module

<!-- the following are text references used in captions for LaTeX compatibility -->
(ref:fireSense-dataPrepPredict) *fireSense_dataPrepPredict*



#### Authors:

Ian Eddy <ian.eddy@nrcan-rncan.gc.ca> [aut, cre], Eliot McIntire <eliot.mcintire@nrcan-rncan.gc.ca> [aut], Alex M Chubaty <achubaty@for-cast.ca> [ctb]
<!-- ideally separate authors with new lines, '\n' not working -->

## Module Overview

### Module summary

Prepares, each year, the covariate tables that the fireSense [@Marchal:2017a; @Marchal:2017b; @Marchal:2019] predict modules use:

- `fireSense_igAndEscapePred_Covariates` for *fireSense_ignitionPredict* (ignition and escape): fuel classes, non-forest landcover, `youngAge`, ignition climate and lightning days, aggregated by `igAggFactor`.
- `fireSense_SpreadCovariates` for *fireSense_spreadPredict*: the same fuel, landcover and `youngAge` columns plus spread climate, at the resolution of `flammableRTM`.

Fuel classes come from `cohortData` and `pixelGroupMap`, grouped by the `fuelClassCol` column of `sppEquiv`.
The covariates are built by the same *fireSenseUtils* functions that *fireSense_dataPrepFit* uses, so they match the fitted models.

### Module inputs and parameters

`cohortData`, `pixelGroupMap` and `rstCurrentBurn` come from the vegetation and fire modules during the simulation.
`sppEquiv`, `nonForestedLCCGroups`, `missingLCCgroup`, `lightningMaps`, `flammableRTM` and `landcoverDT` should be the ones used by *fireSense_dataPrepFit*.
Climate is either `currentClimateRasters`, or `projectedClimateRasters` with layers named `year<year>`.
`igAggFactor` is overwritten in `init` with the value set in the other modules.

Table \@ref(tab:moduleInputs-fireSense-dataPrepPredict) shows the full list of module inputs.

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleInputs-fireSense-dataPrepPredict)(\#tab:moduleInputs-fireSense-dataPrepPredict)List of (ref:fireSense-dataPrepPredict) input objects and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
   <th style="text-align:left;"> sourceURL </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> .ELFind </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> The simulated ELF (from `fireSense_ELFs`), the `polygonID` of its row in `studyAreaWithSpreadParams`. Unsupplied: the rows are used as they are. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> climateVariables </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> The climate layers canClimateData prepares (`climateData::climateLayers()`). Unsupplied (no `fireSense_dataPrepFit`), `.inputObjects` asks for the stored fits' variables: historical climate for the simulated years up to `climateData::latestHistoricalYear()`, projected for canClimateData's `projectedClimateYears`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> climateVariablesForFire </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Named list (`ignition`, `spread`) of the layer names in `currentClimateRasters` used by each process. A length-one list is used for both. Unsupplied: the stored fits' variables when `.inputObjects` reads the SpreadFit ledger (no `fireSense_dataPrepFit`), else 'MDC' for both. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> climateYear </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> Optional year (e.g. 2009) used instead of `time(sim)` to build `currentClimateRasters`. See PredictiveEcology/climateYear. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> currentClimateRasters </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Climate layers for the current year, one layer per climate variable. If absent, built from `projectedClimateRasters`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cohortData </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Cohorts by `pixelGroup` (LandR). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cohortDatas </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: the real per-year datasets of `cohortData`, a named list (`year&lt;year&gt;`) from `fireSense_dataPrepFit`. Used only when no module simulates `cohortData` (a hindcast): `Init` takes the latest data year before the start year (see `createsOutput`). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> flammableRTMs </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: as `cohortDatas`, for `flammableRTM`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> landcoverDTs </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: as `cohortDatas`, for `landcoverDT`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForest_timeSinceDisturbances </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: as `cohortDatas`, for `nonForest_timeSinceDisturbance`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> pixelGroupMaps </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: as `cohortDatas`, for `pixelGroupMap`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> standAgeMaps </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional: as `cohortDatas`, for `standAgeMap`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> missingLCCgroup </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> Forested pixels that are absent from `cohortData` are assigned to this class. Must be one of the names of `nonForestedLCCGroups`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> flammableRTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Binary raster of flammable pixels at `start(sim)`. If absent, derived from the default landcover and `nonflammableLCC`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForestedLCCGroups </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Named list of non-forested landcover groups, e.g. `list('wetland' = c(19, 23, 32))`. Only used if `landcoverDT` is not supplied. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> lightningMaps </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Lightning layers: lightningDays, lightningDensity, positiveCG, lightningMaxDensity. Only `lightningDays` is used. Unsupplied, or declared by `fireSense_dataPrepFit` but not made (it skips its ignition prep): `fireSenseUtils::prepare_LightningData()`, as `fireSense_dataPrepFit` makes it. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> pixelGroupMap </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Map of the `pixelGroup`s in `cohortData`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> projectedClimateRasters </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Named list (one element per climate variable) of SpatRasters whose layers are named 'year&lt;year&gt;'. Only used if `currentClimateRasters` is not supplied. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rasterToMatch </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Template raster for the study area. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rasterToMatchELF </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> From `fireSense_ELFs`. Only saved and replayed (`replaySave`, `replayFrom`). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonEscapedFireSizesHa </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> From `fireSense_dataPrepFit`. Only saved and replayed (`replaySave`, `replayFrom`). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFirePoints </td>
   <td style="text-align:left;"> SpatVector </td>
   <td style="text-align:left;"> From `fireSense_dataPrepFit`. Only saved and replayed (`replaySave`, `replayFrom`). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> firePolys </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Annual fire polygons, if supplied. Only saved and replayed (`replaySave`, `replayFrom`). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> disturbancePixelsByYear </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> From `fireSense_dataPrepFit`, optional: the pixels with a stand-replacing fire or harvest in each year (fire and harvest records the stand ages use). Replaces `firePolysForAge` and `historicalFireRaster` for a hindcast's `youngAge`, as in the fit. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> firePolysForAge </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> From `fireSense_dataPrepFit`: annual fire polygons, named `year&lt;year&gt;`, from before the first fit year. A hindcast needs it or `historicalFireRaster`: the fires after the data year make a pixel `youngAge` in the hindcast year. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> historicalFireRaster </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> From `fireSense_dataPrepFit`, optional: fire year of each pixel. Replaces `firePolysForAge`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rasterToMatchLargeELF </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> From `fireSense_ELFs`. A neighbour ELF is blended (`blendNeighbourELFs`) only if this raster labels its pixels, which is how `fireSense_spreadPredict` weights each ELF. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rstCurrentBurn </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Binary raster with 1 where the pixel burned this year. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rstLCC_RTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Landcover raster, only used if `landcoverDT` is not supplied. Defaults to the last layer of `rstLCCs`, else NTEMS landcover for `dataYear`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rstLCCs </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Optional named list of landcover `SpatRaster`s, one per data year, as produced by `fireSense_dataPrepFit`: as `cohortDatas`, for `rstLCC_RTM` (`.inputObjects` takes the last element when `rstLCC_RTM` is not supplied). </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> sppEquivs </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Only with several fitted ELFs: one `sppEquiv` per ELF, from `fireSense_dataPrepFit`. Each ELF's fuel covariates are made with its own, for every pixel. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForestedLCCGroupsList </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Only with several fitted ELFs: one `nonForestedLCCGroups` per ELF, in the order of `sppEquivs`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> missingLCCgroupList </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Only with several fitted ELFs: one `missingLCCgroup` per ELF, in the order of `sppEquivs`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> sppEquiv </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Table of LandR species equivalencies; must have columns `sppEquivCol` and `fuelClassCol`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> studyAreaWithSpreadParams </td>
   <td style="text-align:left;"> sf </td>
   <td style="text-align:left;"> The fitted SpreadFit ledger rows (from `fireSense_dataPrepFit`, else read by `.inputObjects`; also read, undeclared, by `fireSense_spreadPredict`), one row per fitted ELF, matched to `sppEquivs` by `polygonID` when `sppEquivs` is named (as `fireSense_dataPrepFit` makes it), else by order. With `.ELFind`, reduced to the simulated ELF's row and the neighbours `blendNeighbourELFs` keeps (see `createsOutput`). Each row's `params[[1]]` column names are the fitted formula's terms: an ELF whose terms include `dom_agb_&lt;class&gt;`/`sec_agb_&lt;class&gt;` predicts with those classes' AGB columns, matching what that ELF was fitted with; otherwise (an older, per-species fit) with the previous one-column-per-fuel-class covariates. Unsupplied (a run without `fireSense_dataPrepFit`), `.inputObjects` reads it from the SpreadFit ledger (`predictInputsFromLedger()`). Supplied as `NULL`: no stored fits, and every ELF predicts per-fuel-class, as before this was read. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> standAgeMap </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Stand age (years) at `start(sim)`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> studyArea </td>
   <td style="text-align:left;"> SpatVector </td>
   <td style="text-align:left;"> Polygon of the study area. The fire polygons, land cover and stand age made in `.inputObjects` are masked to it. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> landcoverDT </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> `pixelID` plus one binary column per non-forest landcover group, for flammable pixels, at `start(sim)`. </td>
   <td style="text-align:left;"> NA </td>
  </tr>
</tbody>
</table>

Summary of user-visible parameters (Table \@ref(tab:moduleParams-fireSense-dataPrepPredict))


<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleParams-fireSense-dataPrepPredict)(\#tab:moduleParams-fireSense-dataPrepPredict)List of (ref:fireSense-dataPrepPredict) parameters and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> paramName </th>
   <th style="text-align:left;"> paramClass </th>
   <th style="text-align:left;"> default </th>
   <th style="text-align:left;"> min </th>
   <th style="text-align:left;"> max </th>
   <th style="text-align:left;"> paramDesc </th>
   <th style="text-align:left;"> cacheKey </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> blendNeighbourELFs </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> `sim$studyAreaWithSpreadParams` holds every ledger row whose polygon touches the study area: the simulated ELF (`sim$.ELFind`) and its neighbours. `FALSE` keeps only the simulated ELF's row. `TRUE` also keeps each neighbour that `fireSense_spreadPredict` can blend: fitted with the current fuel covariates, labelled in `sim$rasterToMatchLargeELF` and with its own `sppEquivs`, `nonForestedLCCGroupsList` and `missingLCCgroupList` entries; any other neighbour is dropped with a warning. A single-ELF run's `rasterToMatchLargeELF` labels no neighbour, so there `TRUE` keeps only the simulated ELF's row too, and says so in one message instead of a warning per neighbour. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cutoffForYoungAge </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 15 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Age at and below which pixels are considered 'young' (i.e., `age &lt;= cutoffForYoungAge`). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> dataYear </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 2020 </td>
   <td style="text-align:left;"> 1985 </td>
   <td style="text-align:left;"> 2025 </td>
   <td style="text-align:left;"> Year of the default landcover and stand age maps, and last year of the fires used to initialise `nonForest_timeSinceDisturbance`, when those inputs are not supplied (as in a run without `fireSense_dataPrepFit`). The same parameter as in Biomass_core, Biomass_borealDataPrep, Biomass_speciesData and burnSummaries (2020); a module with another value is an error. Set it for all with `.globals = list(dataYear = )`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireTimeStep </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 1 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Interval between events of this module, in years. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> forestedLCC </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 81, 210,.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Forested landcover classes in `rstLCC_RTM`. Only used if `landcoverDT` is not supplied. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> flammabilityThreshold </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0.1 </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:left;"> 1 </td>
   <td style="text-align:left;"> Minimum proportion of flammable pixels for an upscaled pixel to be flammable, when building the default landcover. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fuelClassCol </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> FuelClass </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Column of `sppEquiv` that defines the fuel classes, for both ignition and spread. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> igAggFactor </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 4 </td>
   <td style="text-align:left;"> 1 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Aggregation factor for the ignition and escape covariates. Overwritten in `init` by the value set in other modules. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonflammableLCC </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0, 20, 3.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Non-flammable landcover classes, used to create `flammableRTM` and the default landcover if not supplied. The default, `fireSenseUtils::fireSenseNonflammableLCC`, is no data, water, rock, snow/ice and barren land. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForestCanBeYoungAge </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Should burned non-forest pixels be `youngAge` until `cutoffForYoungAge`? </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> replayFrom </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Path of a reference hindcast job's `outputPath` (one ELF x year folder) made with `replaySave = TRUE`. When set, `.inputObjects` loads the spread-prediction inputs that do not depend on the spread parameters from it (`replayObjects`) and no covariate events are scheduled. `NA`: build as usual. The same name is a parameter of `fireSense_burn`, so `.globals = list(replayFrom = ...)` sets both. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> replaySave </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Write those inputs (`replay_spreadInputs.qs2`, `replay_&lt;name&gt;.tif`, `replay_&lt;name&gt;.gpkg`) to `outputPath(sim)` once, after the first covariate build, for a later job's `replayFrom`. For a job of one year. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> scanfiVersion </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> V3 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> SCANFI land-cover version for non-forest land cover, when this module builds its own landcover (only used if `rstLCC_RTM`/`rstLCCs` is not supplied). </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> sppEquivCol </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> LandR </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Column of `sppEquiv` with the species names used in `cohortData`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> spreadFitFilename </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> latest </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> As in `fireSense_dataPrepFit`: the SpreadFit ledger file in `spreadFitGoogleDriveFolder`; `"latest"` takes each ELF's newest fit this run can use, from any ledger file; a name (e.g. an experiment's) reads that file only, unless it is missing or empty: this module never fits, so it then reads `"latest"` from the production folder. Read only in a run without `fireSense_dataPrepFit`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> spreadFitGoogleDriveFolder </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> https://.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> As in `fireSense_dataPrepFit`: the Google Drive folder of the SpreadFit ledger (`fireSenseUtils::spreadFitLedgerFolder()`). Read only in a run without `fireSense_dataPrepFit`. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> whichModulesToPrepare </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> fireSens.... </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Predict modules to prepare covariates for: `fireSense_ignitionPredict` for the ignition/escape table, `fireSense_spreadPredict` for the spread table. Defaults to both. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .runInitialTime </td>
   <td style="text-align:left;"> numeric </td>
   <td style="text-align:left;"> 0 </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Time of the first climate and covariate preparation events. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .studyAreaName </td>
   <td style="text-align:left;"> character </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Human-readable name for the study area used. </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> .useCache </td>
   <td style="text-align:left;"> logical </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> Should this entire module be run with caching activated? This is generally intended for data-type modules, where stochasticity and time are not relevant </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
</tbody>
</table>

### Events

All events after `init`, except `save`, repeat every `fireTimeStep` years.

- `init`: aligns `standAgeMap` and `rstLCC_RTM` to `rasterToMatch`; builds `landcoverDT` if absent; builds `nonForest_timeSinceDisturbance` if absent, from the fire polygons of the `cutoffForYoungAge` years up to `dataYear`.
- `getClimateRasters` (from `.runInitialTime`): a supplied `currentClimateRasters` (e.g. from the `climateYear` module) is left alone. If it is absent, or this module built it for another year, takes layer `year<Y>` of each element of `projectedClimateRasters`, where `Y` is `climateYear` if supplied, else `time(sim)`. Stops if it does not match `pixelGroupMap`.
- `prepIgAndEscPredictData` (from `.runInitialTime`): builds `fireSense_igAndEscapePred_Covariates`. Scheduled if `whichModulesToPrepare` has `fireSense_ignitionPredict`; the module `fireSense_EscapePredict` no longer exists and is rejected.
- `prepSpreadPredictData` (from `.runInitialTime`): builds `fireSense_SpreadCovariates`. Scheduled if `whichModulesToPrepare` has `fireSense_spreadPredict`.
- `ageNonForest` (from `time(sim) + 1`): adds 1 to `nonForest_timeSinceDisturbance` and resets pixels burned in `rstCurrentBurn` to 0.
- `save`: does nothing except emit a message. The module never schedules it.

The module does not plot or save anything.

### Module outputs

Description of the module outputs (Table \@ref(tab:moduleOutputs-fireSense-dataPrepPredict)).

<table class="table" style="margin-left: auto; margin-right: auto;">
<caption>(\#tab:moduleOutputs-fireSense-dataPrepPredict)(\#tab:moduleOutputs-fireSense-dataPrepPredict)List of (ref:fireSense-dataPrepPredict) outputs and their description.</caption>
 <thead>
  <tr>
   <th style="text-align:left;"> objectName </th>
   <th style="text-align:left;"> objectClass </th>
   <th style="text-align:left;"> desc </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> climateVariablesForFire </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> As the input; a single entry is expanded in `init` to `ignition` and `spread`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> cohortData </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> The latest vegetation available. When another module simulates it (declares it as an output, e.g. Biomass_core in a forecast), it is that module's current state, read by every covariate event, and this module never replaces it. Otherwise (a hindcast: no vegetation module, times in a past year) `Init` sets it to the element of `cohortDatas` of the latest data year strictly before the start year, as the fit pairs a fire year with its vegetation (`fireSenseUtils::dataYearElement(before = TRUE)`): SCANFI of year Y already shows Y's burns. In a forecast, objects no module simulates take the latest data year not after the start year, so an NRV run from 2020 uses 2020's land cover. If `cohortDatas` is not supplied, the input stands. The same rule for the other objects below, from their per-year lists. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> flammableRTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> As `cohortData`, from `flammableRTMs`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> landcoverDT </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> As `cohortData`, from `landcoverDTs`; built in `init` if neither is supplied. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> pixelGroupMap </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> As `cohortData`, from `pixelGroupMaps`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> rstLCC_RTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> As `cohortData`, from `rstLCCs`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> standAgeMap </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> As `cohortData`, from `standAgeMaps`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> currentClimateRasters </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Climate layers for the current year, one layer per climate variable. Built from `projectedClimateRasters` if not supplied. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireSense_igAndEscapePred_Covariates </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Ignition and escape covariates at the aggregated (`igAggFactor`) resolution; `pixelID` is the cell index of the aggregated raster. `coreFraction` is the share of the pixel's flammable cells in the core of `rasterToMatchLargeELF` (`fireSenseUtils::addCoreFraction()`, as `fireSense_dataPrepFit` gives it to the fit); it is an exposure, not a covariate. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> fireSense_SpreadCovariates </td>
   <td style="text-align:left;"> data.table </td>
   <td style="text-align:left;"> Spread covariates; `pixelID` is the cell index of `flammableRTM`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForest_timeSinceDisturbance </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Years since last burn, used to set `youngAge` in non-forest pixels. At `init` as `cohortData`, from `nonForest_timeSinceDisturbances`; then aged by `ageNonForest`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> climateVariables </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Set by `.inputObjects` when unsupplied (see `expectsInput`), for canClimateData. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> ignitionFitRTM </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Unless `fireSense_dataPrepFit` (which skips its ignition prep when it reuses a ledger fit) or a user has made it by then: the coarse grid (`igAggFactor`) of `fireSense_igAndEscapePred_Covariates`, whose `pixelID`s are its cells; `fireSense_ignitionPredict` predicts on it. Set with those covariates. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> lightningMaps </td>
   <td style="text-align:left;"> SpatRaster </td>
   <td style="text-align:left;"> Set by `.inputObjects`, or at `prepIgAndEscPredictData` if still NULL (see `expectsInput`). </td>
  </tr>
  <tr>
   <td style="text-align:left;"> sppEquivs </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Set by `.inputObjects` from the SpreadFit ledger in a run without `fireSense_dataPrepFit`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> nonForestedLCCGroupsList </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Set by `.inputObjects` from the SpreadFit ledger in a run without `fireSense_dataPrepFit`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> missingLCCgroupList </td>
   <td style="text-align:left;"> list </td>
   <td style="text-align:left;"> Set by `.inputObjects` from the SpreadFit ledger in a run without `fireSense_dataPrepFit`. </td>
  </tr>
  <tr>
   <td style="text-align:left;"> studyAreaWithSpreadParams </td>
   <td style="text-align:left;"> sf </td>
   <td style="text-align:left;"> With `.ELFind`: the simulated ELF's row first, then the neighbours `blendNeighbourELFs` keeps; set by the covariate events, before `fireSense_spreadPredict` reads it. In a run without `fireSense_dataPrepFit` (prediction only), `.inputObjects` reads it from the SpreadFit ledger first: the rows whose polygons intersect `studyArea` (`fireSenseUtils::readFitLedger()`). </td>
  </tr>
</tbody>
</table>

### Links to other modules

Runs after *Biomass_borealDataPrep*, *fireSense_dataPrepFit*, *fireSense_ignitionFit* and *fireSense_spreadFit*, and supplies *fireSense_ignitionPredict* (ignition and escape) and *fireSense_spreadPredict*.
It is normally run as part of the [fireSense](https://github.com/PredictiveEcology/fireSense) module group.

### Getting help

- <https://github.com/PredictiveEcology/fireSense_dataPrepPredict/issues>

## References

<!-- autogenerated from bibligraphy -->
