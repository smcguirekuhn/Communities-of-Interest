
# Script 09b: Model Request Networks for Colorado Web Comments on HPC

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(sf)
library(alarmdata)
library(igraph)
library(sna)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
coWebCommentCongruenceFilename <- "COWebCommentCongruence.rds"
coPrecinctsFilename <- "COPrecincts.rds"

# import colorado web comment request congruence ----
coWebCommentCongruence <- readRDS(file = file.path(dataPath, coWebCommentCongruenceFilename))

# import colorado precincts ----
coPrecincts <- readRDS(file = file.path(dataPath, coPrecinctsFilename))


# creation of precinct by precinct networks ----

## import colorado precincts data ----
coPrecincts <- alarmdata::alarm_census_vest(state = "CO", geometry = TRUE) |>
  sf::st_transform(crs = "NAD83") |>
  sf::st_make_valid() |>
  dplyr::mutate(
    PrecinctID = GEOID20,
    Population = pop,
    County = county,
    PercentWhite = pop_white/pop,
    RepublicanVoteShare = pre_20_rep_tru/(pre_20_rep_tru + pre_20_dem_bid),
    PopulationDensity = log1p(as.numeric(pop/(sf::st_area(geometry) |> units::set_units("km^2"))))
  ) |>
  dplyr::select(PrecinctID, Population, County, PercentWhite, RepublicanVoteShare, PopulationDensity) |>
  tidyr::replace_na(replace = list(PercentWhite = 0, RepublicanVoteShare = 0)) |>
  sf::st_transform(crs = 26913)

## initialize kept whole precinct adjacency matrix ----
keptWholeMatrix <- matrix(
  data = 0,
  nrow = nrow(coPrecincts),
  ncol = nrow(coPrecincts),
  dimnames = list(coPrecincts[["PrecinctID"]], coPrecincts[["PrecinctID"]])
)

## initialize grouped precinct adjacency matrix ----
groupedMatrix <- matrix(
  data = 0,
  nrow = nrow(coPrecincts),
  ncol = nrow(coPrecincts),
  dimnames = list(coPrecincts[["PrecinctID"]], coPrecincts[["PrecinctID"]])
)

## initialize separated precinct adjacency matrix ----
separatedMatrix <- matrix(
  data = 0,
  nrow = nrow(coPrecincts),
  ncol = nrow(coPrecincts),
  dimnames = list(coPrecincts[["PrecinctID"]], coPrecincts[["PrecinctID"]])
)

## add connected precincts for each coi to adjacency matrix ----
purrr::pwalk(
  .progress = "Calculating Precinct Matches",
  .l = list(
    coWebCommentCongruence |> dplyr::pull(Precincts1),
    coWebCommentCongruence |> dplyr::pull(Precincts2),
    coWebCommentCongruence |> dplyr::pull(Commenters),
    coWebCommentCongruence |> dplyr::pull(Request)
  ),
  .f = \(precincts1, precincts2, commenters, request) {
    
    ### assign request precincts ----
    precincts1 <- precincts1$PrecinctID[precincts1$Weight >= 0.5]
    precincts2 <- precincts2$PrecinctID[precincts2$Weight >= 0.5]
    
    ### add weighted precinct edges to appropriate matrix ----
    if (request == "kept whole") {
      precincts <- c(precincts1, precincts2) |> unique()
      precinctEdges <- expand.grid(precincts, precincts) |> as.matrix()
      keptWholeMatrix[precinctEdges] <<- keptWholeMatrix[precinctEdges] + commenters
    } else if (request == "grouped") {
      precincts <- c(precincts1, precincts2) |> unique()
      precinctEdges <- expand.grid(precincts, precincts) |> as.matrix()
      groupedMatrix[precinctEdges] <<- groupedMatrix[precinctEdges] + commenters
    } else if (request == "separated") {
      if (length(precincts1) >= length(precincts2)) {
        precincts1 <- precincts1[!precincts1 %in% precincts2]
      } else {
        precincts2 <- precincts2[!precincts2 %in% precincts1]
      }
      precinctEdges <- expand.grid(precincts1, precincts2) |> as.matrix()
      precinctEdges <- rbind(precinctEdges, precinctEdges[, 2:1])
      separatedMatrix[precinctEdges] <<- separatedMatrix[precinctEdges] + commenters
    }
  }
)

# rectify diagonal elements along kept whole and grouped matrices ----
diag(keptWholeMatrix) <- 0
diag(groupedMatrix) <- 0

# qap regression on combined graph ----

## assign permutation count ----
permutationCount <- 20

## create combined endorsement matrix ----
endorsementMatrix <- keptWholeMatrix + groupedMatrix - separatedMatrix

## assemble attribute matrices ----
attributeMatrices <- list(
  
  ### distance matrix ----
  DistanceMatrix = coPrecincts |>
    sf::st_geometry() |>
    sf::st_centroid() |>
    sf::st_coordinates() |>
    stats::dist() |>
    as.matrix()/1000,
  
  ### county matrix ----
  CountyMatrix = 1*outer(
    X = coPrecincts$County,
    Y = coPrecincts$County,
    FUN = "=="
  ),
  
  ### percent white matrix ----
  PercentWhiteMatrix = abs(
    x = outer(
      X = coPrecincts$PercentWhite,
      Y = coPrecincts$PercentWhite,
      FUN = "-"
    )
  ),
  
  ### republican vote share matrix ----
  RepublicanVoteShareMatrix = abs(
    x = outer(
      X = coPrecincts$RepublicanVoteShare,
      Y = coPrecincts$RepublicanVoteShare,
      FUN = "-"
    )
  ),
  
  ### population density matrix ----
  PopulationDensityMatrix = abs(
    x = outer(
      X = coPrecincts$PopulationDensity,
      Y = coPrecincts$PopulationDensity,
      FUN = "-"
    )
  )
)

## fit colorado qap model ----
purrr::walk(.x = 1:50, .f = function(iteration) {
  coQAPResultsPath <- sprintf(fmt = file.path(dataPath, "QAPResults/COQAPChunk%02d.rds"), iteration)
  if (file.exists(coQAPResultsPath)) return(invisible(x = NULL))
  
  ## fit qap model for a single iteration ----
  set.seed(seed = 1998 + iteration)
  coQAPModel <- sna::netlm(
    y = endorsementMatrix,
    x = attributeMatrices,
    mode = "graph",
    diag = FALSE,
    nullhyp = "qapspp",
    test.statistic = "t-value",
    reps = permutationCount
  )
  
  ## save qap results for a single iteration ----
  saveRDS(
    object = list(
      Terms = c("intercept", names(x = attributeMatrices)),
      Estimate = coQAPModel$coefficients,
      TStatistic = coQAPModel$tstat,
      PermutedStatistics = coQAPModel$dist
    ),
    file = coQAPResultsPath
  )
  
  ## display progress message ----
  message("Finished chunk ", iteration, " at ", Sys.time())
})
