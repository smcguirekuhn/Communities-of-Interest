
# Script 07: Assemble Combined Data Frames for Colorado

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(stringr)
library(tigris)
library(tidygraph)
library(wru)
library(zipWRUext2)
library(humaniformat)
library(rurality)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
coWebCommentsFilename <- "COWebComments.rds"
coHearingLocationsFilename <- "COHearingLocations.csv"
coWebCommentRequestsFilename <- "COWebCommentRequests.rds"
coWebCommentLocationsMatchedFilename <- "COWebCommentLocationsMatched.rds"
coWebCommenterInfoFilename <- "COWebCommenterInfo.rds"
coZCTAsFilename <- "COZCTAs.rds"
coCongruenceMatrixFilename <- "COCongruenceMatrix.rds"
coWebCommentCongruenceFilename <- "COWebCommentCongruence.rds"

# import colorado web comments ----
coWebComments <- readRDS(file = file.path(dataPath, coWebCommentsFilename))

## import hearing locations ----
coHearingLocations <- read.csv(file = file.path(dataPath, coHearingLocationsFilename)) |>
  dplyr::mutate(ZIP = as.character(ZIP))

# import colorado web comment requests ----
coWebCommentRequests <- readRDS(file = file.path(dataPath, coWebCommentRequestsFilename))

# import colorado web comment locations with matches ----
coWebCommentLocationsMatched <- readRDS(file = file.path(dataPath, coWebCommentLocationsMatchedFilename))


# create web commenter info with local contexts ----

## import colorado zip code boundaries ----
coZCTABoundaries <- tigris::zctas(state = "CO", year = 2010)

## import census data by zip code ----
coZCTADemographics <- wru::get_census_data(
  key = Sys.getenv("CENSUS_API_KEY"),
  states = "CO",
  age = TRUE,
  census.geo = "zcta",
  year = "2020"
) |>
  purrr::pluck("CO") |>
  purrr::pluck("zcta") |>
  dplyr::rowwise() |>
  dplyr::mutate(
    `Proportion Over 65` = sum(dplyr::c_across(dplyr::ends_with(match = paste0("0", c(20:25, 44:49), "N"))))/`Total Population`,
    `Total Population` = sum(dplyr::c_across(dplyr::ends_with("001N"))),
    `Proportion White` = P12I_001N/`Total Population`,
    `Proportion Black` = P12J_001N/`Total Population`,
    `Proportion Hispanic` = P12H_001N/`Total Population`,
    `Proportion Asian` = P12L_001N/`Total Population`,
    `Proportion Other` = (P12K_001N + P12M_001N + P12N_001N + P12O_001N)/`Total Population`
  ) |>
  dplyr::filter(`Total Population` > 0) |>
  dplyr::select(ZIPCode = zcta, `Total Population`, dplyr::starts_with("Proportion"))

## add demographic covariates to zip code boundaries ----
coZCTAs <- coZCTABoundaries |>
  dplyr::rename(ZIPCode = ZCTA5CE10) |>
  dplyr::left_join(coZCTADemographics, by = "ZIPCode") |>
  dplyr::mutate(
    `Hearing Held` = ZIPCode %in% coHearingLocations[["ZIP"]],
    `Logged Population` = log1p(`Total Population`),
    Rurality = rurality::get_ruca(zip = ZIPCode) |> dplyr::pull(primary_ruca),
    `RUCA Code Category` = dplyr::case_when(
      Rurality %in% c(1:3) ~ "Metropolitan Area",
      Rurality %in% c(4:6) ~ "Micropolitan Area",
      Rurality %in% c(7:9) ~ "Small Town Area",
      Rurality == 10 ~ "Rural Area",
    ) |> factor(levels = c("Metropolitan Area", "Micropolitan Area", "Small Town Area", "Rural Area"))
  ) |>
  dplyr::select(
    ZIPCode,
    `Hearing Held`,
    `Total Population`,
    `Logged Population`,
    `RUCA Code Category`,
    dplyr::starts_with("Proportion")
  )

## save colorado zcta data ----
coZCTAs |> saveRDS(file = file.path(dataPath, coZCTAsFilename))

## format colorado web commenter zip codes ----
coWebCommenterInfo <- coWebComments |>
  dplyr::select(CommentID, Characters, COI, Date, Name, ZIPCode) |>
  dplyr::rowwise() |>
  dplyr::mutate(ZIPCode = strsplit(ZIPCode, split = "-")[[1]][1]) |>
  dplyr::filter(ZIPCode %in% coZCTAs[["ZIPCode"]]) |>
  dplyr::mutate(
    ZIPCode = dplyr::case_when(
      ZIPCode %in% c("80477", "80488") ~ "80487",
      ZIPCode == "80497" ~ "80498",
      .default = ZIPCode
    )
  )

## format colorado web commenter last names ----
coWebCommenterInfo <- coWebCommenterInfo |>
  dplyr::mutate(
    `Last Name` = Name |>
      humaniformat::format_period() |>
      humaniformat::format_reverse() |>
      humaniformat::last_name() |>
      stringr::str_to_lower() |>
      stringr::str_remove("[[:punct:]]+$"),
    .after = "Name"
  ) |>
  tidyr::drop_na() |>
  dplyr::filter(stringr::str_length(`Last Name`) > 1)

## estimate race of commenters using wru modeling by zcta ----
coWebCommenterInfo <- coWebCommenterInfo |>
  zipWRUext2::zip_wru(
    state = "COLORADO",
    year1 = 2020,
    zip_col = "ZIPCode",
    surname_field = "Last Name"
  ) |>
  dplyr::rename(
    `Last Name` = surname,
    `WRU White` = pred.whi,
    `WRU Black` = pred.bla,
    `WRU Hispanic` = pred.his,
    `WRU Asian` = pred.asi,
    `WRU Other` = pred.oth
  ) |>
  dplyr::select(-surname.match) |>
  dplyr::relocate(ZIPCode = zcta5, .after = "WRU Other") |>
  tidyr::drop_na()

## add zcta demographics to commenter info ----
coWebCommenterInfo <- coWebCommenterInfo |>
  dplyr::left_join(
    y = coZCTAs |>
      sf::st_point_on_surface() |>
      dplyr::mutate(
        Latitude = sf::st_coordinates(geometry)[, 2],
        Longitude = sf::st_coordinates(geometry)[, 1]
      ) |>
      sf::st_drop_geometry(),
    by = "ZIPCode"
  )

## arrange colorado web commenter info ----
coWebCommenterInfo <- coWebCommenterInfo |>
  dplyr::arrange(CommentID, Date) |>
  tidyr::drop_na()

## save colorado web commenter info ----
coWebCommenterInfo |> saveRDS(file = file.path(dataPath, coWebCommenterInfoFilename))


# create matched requests data ----

## pair web comment requests with matched precincts ----
coWebCommentRequestsMatched <- coWebCommentRequests |>
  dplyr::group_by(Location1, Location2, Request) |>
  dplyr::summarise(Commenters = dplyr::n()) |>
  dplyr::ungroup() |>
  dplyr::arrange(dplyr::desc(Commenters)) |>
  dplyr::left_join(
    y = coWebCommentLocationsMatched |>
      dplyr::select(Location1 = FullLocationName, Location1Match = Match, Precincts1 = Precincts),
    by = "Location1"
  ) |>
  dplyr::left_join(
    y = coWebCommentLocationsMatched |>
      dplyr::select(Location2 = FullLocationName, Location2Match = Match, Precincts2 = Precincts),
    by = "Location2"
  ) |>
  tidyr::drop_na()


# calculate congruence metrics ----

## import colorado plan simulations ----
coStateMap <- alarmdata::alarm_50state_map(state = "CO")
coStatePlans <- alarmdata::alarm_50state_plans(state = "CO", year = 2020)
coStatePrecinctMatrix <- as.data.frame(redist::get_plans_matrix(coStatePlans))
coStatePrecinctMatrix <- coStatePrecinctMatrix |>
  dplyr::mutate(PrecinctID = coStateMap[["GEOID"]], .before = 1)

## evaluate raw congruence for all matched requests ----
coCongruenceMatrix <- purrr::pmap(
  .progress = "Calculating Request Congruence",
  .l = list(
    coWebCommentRequestsMatched$Precincts1,
    coWebCommentRequestsMatched$Precincts2,
    coWebCommentRequestsMatched$Request
  ),
  .f = \(precincts1, precincts2, request) {
    if (request %in% c("kept whole", "grouped")) {
      
      ### collect grouped precincts ----
      groupedPrecincts <- dplyr::bind_rows(precincts1, precincts2) |> dplyr::distinct()
      
      ### calculate congruence data ----
      congruenceMatrix <- calculateGroupedCongruence(
        statePrecinctMatrix = coStatePrecinctMatrix,
        groupedPrecincts = groupedPrecincts
      ) |> dplyr::pull(Congruence) |> matrix(nrow = 1)
      
      ### return congruence scores for all plans ----
      return(congruenceMatrix)
      
    } else if (request == "separated") {
      
      ### calculate congruence data ----
      congruenceMatrix <- calculateSeparatedCongruence(
        statePrecinctMatrix = coStatePrecinctMatrix,
        group1Precincts = precincts1,
        group2Precincts = precincts2
      ) |> dplyr::pull(Congruence) |> matrix(nrow = 1)
      
      ### return congruence scores for all plans ----
      return(congruenceMatrix)
    }
  }
)

## convert congruence data to matrix form ----
coCongruenceMatrix <- do.call(rbind, coCongruenceMatrix)
colnames(coCongruenceMatrix) <- names(coStatePrecinctMatrix)[-1]

## save colorado congruence matrix ----
coCongruenceMatrix |> saveRDS(file = file.path(dataPath, coCongruenceMatrixFilename))

## assign simulation predicted seat counts ----
coRedistrictingOutcomes <- coStatePlans |>
  dplyr::mutate(
    RepublicanWinProb = stats::pt(
      q = (redist::group_frac(map = coStateMap, group_pop = nrv, total_pop = nrv + ndv) - 0.5)/0.02985,
      df = 2.5436
    ),
    MinorityShare = redist::group_frac(map = coStateMap, group_pop = vap - vap_white, total_pop = vap),
    Competitiveness = redistmetrics::compet_talisman(
      plans = coStatePlans,
      shp = coStateMap,
      rvote = nrv,
      dvote = ndv
    )
  ) |>
  dplyr::group_by(draw) |>
  dplyr::summarise(
    RepublicanSeats = sum(RepublicanWinProb),
    MinoritySumOfSquares = sum(MinorityShare^2)/dplyr::n(),
    MeanCompetitiveness = mean(Competitiveness),
    MeanCompactness = mean(comp_polsby)
  ) |>
  dplyr::ungroup()

## compile matched request congruence data ----
coWebCommentCongruence <- coWebCommentRequestsMatched |>
  dplyr::mutate(
    
    ### add total population ----
    `Total Population` = purrr::map2_dbl(
      .x = Precincts1,
      .y = Precincts2,
      .f = \(precincts1, precincts2) {
        dplyr::bind_rows(precincts1, precincts2) |>
        dplyr::distinct() |>
        dplyr::pull(Population) |>
        sum()
      }
    ),
    
    ### add congruence metrics ----
    `Raw Congruence` = coCongruenceMatrix[, "cd_2020"],
    `Nonpartisan Congruence` = rowMeans(coCongruenceMatrix[, -1]),
    `Benchmarked Congruence` = (coCongruenceMatrix[, "cd_2020"] - rowMeans(coCongruenceMatrix[, -1]))/
      apply(X = coCongruenceMatrix[, -1], MARGIN = 1, FUN = sd),
    
    ### add redistricting heuristics ----
    `Republican Advantage` = apply(
      X = coCongruenceMatrix[, -1],
      MARGIN = 1,
      FUN = cor,
      y = coRedistrictingOutcomes$RepublicanSeats[-1]
    ),
    `Minority Share Advantage` = apply(
      X = coCongruenceMatrix[, -1],
      MARGIN = 1,
      FUN = cor,
      y = coRedistrictingOutcomes$MinoritySumOfSquares[-1]
    ),
    `Competition Advantage` = apply(
      X = coCongruenceMatrix[, -1],
      MARGIN = 1,
      FUN = cor,
      y = coRedistrictingOutcomes$MeanCompetitiveness[-1]
    ),
    `Compactness Advantage` = apply(
      X = coCongruenceMatrix[, -1],
      MARGIN = 1,
      FUN = cor,
      y = coRedistrictingOutcomes$MeanCompactness[-1]
    )
  )

## save colorado web comment request congruence data ----
coWebCommentCongruence |>
  saveRDS(file = file.path(dataPath, coWebCommentCongruenceFilename))
