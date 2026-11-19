
# Script 09: Analyze Request Networks for Colorado Web Comments

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(ggplot2)
library(patchwork)
library(alarmdata)
library(redist)
library(igraph)
library(backbone)
library(signnet)
library(RSpectra)
library(spdep)
library(rgeoda)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
tablesPath <- "./Tables/Colorado"
figurePath <- "./Figures/Colorado"
coWebCommentDataFilename <- "COWebComments.rds"
coWebCommenterInfoFilename <- "COWebCommenterInfo.rds"
coWebCommentRequestsFilename <- "COWebCommentRequests.rds"
coWebCommentRequestCongruenceFilename <- "COWebCommentRequestCongruence.rds"
requestSummaryTableFilename <- "RequestSummaryTable.rds"
weekConcentrationFigureFilename <- "WeekConcentrationFigure.png"
zctaConcentrationFigureFilename <- "ZCTAConcentrationFigure.png"
strengthMetricsFigureFilename <- "StrengthMetricsFigure.png"
networkBackboneStatisticsFilename <- "NetworkBackboneStatistics.rds"
eigenValueFigureFilename <- "EigenValueFigure.png"

# import colorado web comment data ----
coWebCommentData <- readRDS(file = file.path(dataPath, coWebCommentDataFilename))

# import colorado web commenter info ----
coWebCommenterInfo <- readRDS(file = file.path(dataPath, coWebCommenterInfoFilename))

# import colorado web comment requests ----
coWebCommentRequests <- readRDS(file = file.path(dataPath, coWebCommentRequestsFilename))

# import colorado web comment request congruence ----
coWebCommentRequestCongruence <- readRDS(file = file.path(dataPath, coWebCommentRequestCongruenceFilename))


# descriptive table of requests ----

## summarize pairwise requests ----
coRequestSummary <- coWebCommentRequests |>
  dplyr::group_by(Location1, Location2, Request) |>
  dplyr::summarise(Commenters = dplyr::n()) |>
  dplyr::ungroup() |>
  dplyr::arrange(dplyr::desc(Commenters)) |>
  dplyr::slice_head(n = 20) |>
  dplyr::mutate(
    Location1 = Location1 |> stringr::str_remove("\\s*\\([^)]+\\)$"),
    Location2 = Location2 |> stringr::str_remove("\\s*\\([^)]+\\)$"),
    Request = dplyr::case_when(
      Request == "kept whole" ~ paste(Location1, Request),
      Request == "grouped" ~ paste(Location1, Request, "with", Location2),
      Request == "separated" ~ paste(Location1, Request, "from", Location2)
    )
  ) |>
  dplyr::select(Request, Commenters)

# save request summary ----
coRequestSummary |> saveRDS(file = file.path(tablesPath, requestSummaryTableFilename))


# permutation tests of commenter concentration ----

## assign comment ids to each unique request ----
commentersByRequest <- coWebCommentRequests |>
  dplyr::group_by(Location1, Location2, Request) |>
  dplyr::mutate(Commenters = dplyr::n()) |>
  tidyr::nest(CommenterIDs = CommentID) |>
  dplyr::arrange(dplyr::desc(Commenters))

## add week variable to colorado commenter info ----
coWebCommenterInfo <- coWebCommenterInfo |>
  dplyr::mutate(Week = lubridate::week(Date), .after = "Date")

## simulate concentration of commenter traits compared to concentration of observed traits ----
concentrationSimulations <- purrr::map_dfr(
  .progress = "Simulating Concentration Metrics",
  .x = 1:1001,
  .f = \(iteration) {
    
    ### randomly permute commenter ids for simulated iterations ----
    if (iteration == 101) {
      coWebCommenterInfoSample <- coWebCommenterInfo
    } else {
      coWebCommenterInfoSample <- coWebCommenterInfo |> dplyr::mutate(CommentID = sample(CommentID))
    }
    
    ### calculate concentration statistics ----
    commentersByRequest |>
      dplyr::filter(Commenters >= 10) |>
      dplyr::mutate(
        Concentration = purrr::map(
          .x = CommenterIDs,
          .f = \(commenterIDs) {
            neighborComments <- coWebCommenterInfoSample |>
              dplyr::filter(CommentID %in% commenterIDs$CommentID)
            list(
              ZIPCodeConcentration = neighborComments |>
                dplyr::pull(ZIPCode) |> table() |> prop.table() |> (\(x) x^2)() |> sum(),
              WeekConcentration = neighborComments |>
                dplyr::pull(Week) |> table() |> prop.table() |> (\(x) x^2)() |> sum()
            )
          }
        )
      ) |>
      dplyr::mutate(
        Iteration = ifelse(
          test = iteration == 101,
          yes = "Observed",
          no = "Simulated"
        ),
        .before = 1
      ) |>
      tidyr::unnest_wider(col = Concentration) |>
      dplyr::select(-CommenterIDs)
  }
)

## calculate quantiles for each observation among permutated values distribution ----
concentrationSimulationQuantiles <- concentrationSimulations |>
  dplyr::mutate(IsObserved = Iteration == "Observed") |>
  dplyr::group_by(Location1, Location2, Request, Commenters) |>
  dplyr::summarise(
    ZIPCodeQuantile = stats::ecdf(ZIPCodeConcentration[!IsObserved])(ZIPCodeConcentration[IsObserved]),
    WeekQuantile = stats::ecdf(WeekConcentration[!IsObserved])(WeekConcentration[IsObserved])
  )

## add commenter count quintile memberships ----
concentrationSimulationQuantiles[["Commenter Count Quintile"]] <- ggplot2::cut_number(
  x = concentrationSimulationQuantiles$Commenters,
  n = 5
)

concentrationSimulationQuantiles |> saveRDS(file = file.path(dataPath, "ConcentrationSimulationQuantiles.rds"))

## create concentration simulation figure for week concentration ----
weekConcentrationFigure <- concentrationSimulations |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = WeekConcentration)) +
  ggplot2::geom_boxplot(mapping = ggplot2::aes(color = factor(Iteration), fill = factor(Iteration))) +
  ggplot2::scale_color_manual(values = c("Observed" = "#FF0000", "Simulated" = "#444444")) +
  ggplot2::scale_fill_manual(values = c("Observed" = "#FF9999", "Simulated" = "#EBEBEB")) +
  ggplot2::facet_wrap(
    facets = ~factor(`Commenter Count Quintile`),
    nrow = 5,
    labeller = ggplot2::as_labeller(\(x) paste0("Commenter Range: ", x))
  ) +
  ggplot2::labs(
    x = "Pr(Same Week)",
    color = "Draw",
    fill = "Draw",
    title = "Concentration of Commenters by Week\nAcross Request Popularity Quintiles"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    axis.ticks.y = ggplot2::element_blank(),
    axis.text.y = ggplot2::element_blank(),
    axis.title.y = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.minor.y = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "#DDDDDD"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save week concentration figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, weekConcentrationFigureFilename),
  plot = weekConcentrationFigure,
  width = 8, 
  height = 6, 
  units = "in", 
  dpi = 600
)

## create concentration simulation figure for zcta concentration ----
zctaConcentrationFigure <- concentrationSimulations |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = ZIPCodeConcentration)) +
  ggplot2::geom_boxplot(mapping = ggplot2::aes(color = factor(Iteration), fill = factor(Iteration))) +
  ggplot2::scale_color_manual(values = c("Observed" = "#FF0000", "Simulated" = "#444444")) +
  ggplot2::scale_fill_manual(values = c("Observed" = "#FF9999", "Simulated" = "#EBEBEB")) +
  ggplot2::facet_wrap(
    facets = ~factor(`Commenter Count Quintile`),
    nrow = 5,
    labeller = ggplot2::as_labeller(\(x) paste0("Commenter Range: ", x))
  ) +
  ggplot2::labs(
    x = "Pr(Same Week)",
    color = "Draw",
    fill = "Draw",
    title = "Concentration of Commenters by ZCTA\nAcross Request Popularity Quintiles"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    axis.ticks.y = ggplot2::element_blank(),
    axis.text.y = ggplot2::element_blank(),
    axis.title.y = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_blank(),
    panel.grid.minor.y = ggplot2::element_blank(),
    panel.background = ggplot2::element_rect(fill = "#DDDDDD"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save zcta concentration figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, zctaConcentrationFigureFilename),
  plot = zctaConcentrationFigure,
  width = 8, 
  height = 6, 
  units = "in", 
  dpi = 600
)

## create concentration simulation figure for week dispersion ----
concentrationSimulations |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = Commenters, y = WeekConcentration)) +
  ggplot2::geom_point(
    mapping = ggplot2::aes(
      color = factor(Iteration),
      alpha = factor(Iteration),
      shape = factor(Iteration)
    )
  ) +
  ggplot2::scale_color_manual(values = c("Observed" = "#FF0000", "Simulated" = "#ACACAC")) +
  ggplot2::scale_alpha_manual(values = c("Observed" = 0.25, "Simulated" = 0.15)) +
  ggplot2::scale_shape_manual(values = c("Observed" = 15, "Simulated" = 16)) +
  ggplot2::scale_y_sqrt() +
  ggplot2::labs(
    x = "Commenters Per Request",
    y = "Pr(Same Week)",
    color = "Draw",
    alpha = "Draw",
    shape = "Draw",
    title = "Concentration of Commenters for Each Request by Week"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create concentration simulation figure for zcta dispersion ----
concentrationSimulations |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = Commenters, y = ZIPCodeConcentration)) +
  ggplot2::geom_point(
    mapping = ggplot2::aes(
      color = factor(Iteration),
      alpha = factor(Iteration),
      shape = factor(Iteration)
    )
  ) +
  ggplot2::scale_color_manual(values = c("Observed" = "#FF0000", "Simulated" = "#ACACAC")) +
  ggplot2::scale_alpha_manual(values = c("Observed" = 0.25, "Simulated" = 0.15)) +
  ggplot2::scale_shape_manual(values = c("Observed" = 15, "Simulated" = 16)) +
  ggplot2::scale_y_sqrt() +
  ggplot2::labs(
    x = "Commenters Per Request",
    y = "Pr(Same ZCTA)",
    color = "Draw",
    alpha = "Draw",
    shape = "Draw",
    title = "Concentration of Commenters for Each Request by ZCTA"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )


# creation of precinct by precinct networks ----

## import colorado precincts data ----
coPrecincts <- alarmdata::alarm_census_vest(state = "CO", geometry = TRUE) |>
  sf::st_transform(crs = "NAD83") |>
  sf::st_make_valid() |>
  dplyr::mutate(
    PrecinctID = GEOID20,
    Population = pop,
    PercentWhite = pop_white/pop,
    RepublicanVoteShare = pre_20_rep_tru/(pre_20_rep_tru + pre_20_dem_bid),
    PopulationDensity = log1p(as.numeric(pop/(sf::st_area(geometry) |> units::set_units("km^2"))))
  ) |>
  dplyr::select(PrecinctID, Population, PercentWhite, RepublicanVoteShare, PopulationDensity) |>
  tidyr::replace_na(replace = list(PercentWhite = 0, RepublicanVoteShare = 0))

## designate cities to include in figures ----
citiesToPlot <- c(
  "Denver",
  "Boulder",
  "Fort Collins",
  "Colorado Springs",
  "Pueblo",
  "Grand Junction",
  "Greeley"
)

## assign point geometries to relevant cities ----
coCities <- tigris::places(state = "CO", year = 2020) |>
  dplyr::filter(NAME %in% citiesToPlot) |>
  sf::st_centroid() |>
  dplyr::select(City = NAME)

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
    coWebCommentRequestCongruence |> dplyr::pull(Precincts1),
    coWebCommentRequestCongruence |> dplyr::pull(Precincts2),
    coWebCommentRequestCongruence |> dplyr::pull(Commenters),
    coWebCommentRequestCongruence |> dplyr::pull(Request)
  ),
  .f = \(precincts1, precincts2, commenters, request) {
    
    precincts1 <- precincts1$PrecinctID[precincts1$Weight >= 0.5]
    precincts2 <- precincts2$PrecinctID[precincts2$Weight >= 0.5]
    
    ### add weighted precinct edges to appropriate matrix ----
    if (request == "kept whole") {
      precincts <- c(precincts1, precincts2) |> unique()
      precinctEdges <- expand.grid(precincts, precincts) |> as.matrix()
      keptWholeMatrix[precinctEdges] <<- keptWholeMatrix[precinctEdges] + commenters
    } else if (request == "grouped") {
      if (length(precincts1) >= length(precincts2)) {
        precincts1 <- precincts1[!precincts1 %in% precincts2]
      } else {
        precincts2 <- precincts2[!precincts2 %in% precincts1]
      }
      precinctEdges <- expand.grid(precincts1, precincts2) |> as.matrix()
      precinctEdges <- rbind(precinctEdges, precinctEdges[, 2:1])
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

# rectify diagonal elements along kept whole matrix ----
diag(keptWholeMatrix) <- 0

## construct kept whole precinct graph ----
keptWholeGraph <- igraph::graph_from_adjacency_matrix(
  adjmatrix = keptWholeMatrix,
  mode = "undirected",
  weighted = TRUE
)

## construct grouped precinct graph ----
groupedGraph <- igraph::graph_from_adjacency_matrix(
  adjmatrix = groupedMatrix,
  mode = "undirected",
  weighted = TRUE
)

## construct separated precinct graph ----
separatedGraph <- igraph::graph_from_adjacency_matrix(
  adjmatrix = separatedMatrix,
  mode = "undirected",
  weighted = TRUE
)


# average node strength figures ----

## assign kept whole request strengths ----
keptWholeStrength <- igraph::strength(keptWholeGraph) |>
  tibble::enframe(name = "PrecinctID", value = "Kept Whole Strength") |>
  dplyr::mutate(`Kept Whole Strength` = `Kept Whole Strength`/igraph::degree(keptWholeGraph))

## assign grouped request strengths ----
groupedStrength <- igraph::strength(groupedGraph) |>
  tibble::enframe(name = "PrecinctID", value = "Grouped Strength") |>
  dplyr::mutate(`Grouped Strength` = `Grouped Strength`/igraph::degree(groupedGraph))

## assign separated request strengths ----
separatedStrength <- igraph::strength(separatedGraph) |>
  tibble::enframe(name = "PrecinctID", value = "Separated Strength") |>
  dplyr::mutate(`Separated Strength` = `Separated Strength`/igraph::degree(separatedGraph))

## compile grouped and separated strengths and calculate ratios ----
strengthMetrics <- keptWholeStrength |>
  dplyr::left_join(groupedStrength, by = "PrecinctID") |>
  dplyr::left_join(separatedStrength, by = "PrecinctID") |>
  dplyr::mutate(`Strength Ratio` = (`Kept Whole Strength` + `Grouped Strength`)/`Separated Strength`)

## create kept whole strength figure ----
keptWholeStrengthFigure <- coPrecincts |>
  dplyr::left_join(y = strengthMetrics, by = "PrecinctID") |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = `Kept Whole Strength`), color = NA) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient(low = "#bed6cf", high = "#2c3834") +
  ggplot2::labs(
    title = "Kept Whole Network",
    fill = "Kept Whole Strength"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create grouped strength figure ----
groupedStrengthFigure <- coPrecincts |>
  dplyr::left_join(y = strengthMetrics, by = "PrecinctID") |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = `Grouped Strength`), color = NA) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient(low = "#bed6cf", high = "#2c3834") +
  ggplot2::labs(
    title = "Grouped Network",
    fill = "Grouped Strength"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create separated strength figure ----
separatedStrengthFigure <- coPrecincts |>
  dplyr::left_join(y = strengthMetrics, by = "PrecinctID") |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = `Separated Strength`), color = NA) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient(low = "#bed6cf", high = "#2c3834") +
  ggplot2::labs(
    title = "Separated Network",
    fill = "Separated Strength"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create strength ratio figure ----
strengthRatioFigure <- coPrecincts |>
  dplyr::left_join(y = strengthMetrics, by = "PrecinctID") |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = `Strength Ratio`), color = NA) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient(low = "#bed6cf", high = "#2c3834") +
  ggplot2::labs(
    title = "Strength Ratios",
    fill = "Strength Ratio"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create combined strength metrics figure ----
strengthMetricsFigure <- (keptWholeStrengthFigure + groupedStrengthFigure)/
  (separatedStrengthFigure + strengthRatioFigure) +
  patchwork::plot_annotation(
    title = "Average Node Strength for Precinct Networks of each Request Type",
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold",
        size = 20
      )
    )
  )

## save strength metrics figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, strengthMetricsFigureFilename),
  plot = strengthMetricsFigure,
  width = 12, 
  height = 12, 
  units = "in", 
  dpi = 600
)


# backbone assortativity table ----

## create backbones of each network ----
keptWholeBackbone <- backbone::backbone_from_weighted(W = keptWholeGraph, alpha = 0.05)
keptWholeBackboneMatrix <- keptWholeBackbone |> igraph::as_adjacency_matrix(sparse = FALSE)
groupedBackbone <- backbone::backbone_from_weighted(W = groupedGraph, alpha = 0.05)
groupedBackboneMatrix <- groupedBackbone |> igraph::as_adjacency_matrix(sparse = FALSE)
separatedBackbone <- backbone::backbone_from_weighted(W = separatedGraph, alpha = 0.05)
separatedBackboneMatrix <- separatedBackbone |> igraph::as_adjacency_matrix(sparse = FALSE)

## create table of network descriptive statistics ----
networkBackboneStatistics <- purrr::map_dfr(
  .progress = "Calculating Network Statistics",
  .x = c("keptWhole", "grouped", "separated"),
  .f = \(networkType, precinctMetric) {
    dplyr::tibble(
      `Network Type` = snakecase::to_title_case(networkType),
      `Edge Density` = igraph::edge_density(get(paste0(networkType, "Backbone"))),
      `Percent White` = getContinuousAssortativity(
        precinctNetwork = get(paste0(networkType, "BackboneMatrix")),
        precinctValues = coPrecincts$PercentWhite
      ),
      `Republican Vote` = getContinuousAssortativity(
        precinctNetwork = get(paste0(networkType, "BackboneMatrix")),
        precinctValues = coPrecincts$RepublicanVoteShare
      ),
      `Population Density` = getContinuousAssortativity(
        precinctNetwork = get(paste0(networkType, "BackboneMatrix")),
        precinctValues = coPrecincts$PopulationDensity
      )
    )
  }
)

## save table of descriptive network statistics ----
networkBackboneStatistics |> saveRDS(file = file.path(tablesPath, networkBackboneStatisticsFilename))


# clustering on signed laplacian of combined precinct network ----

## construct combined precinct graph ----
combinedGraph <- igraph::graph_from_adjacency_matrix(
  adjmatrix = keptWholeMatrix + groupedMatrix - separatedMatrix,
  mode = "undirected",
  weighted = TRUE
)

## deconstruct weights into signs and magnitudes for combined graph ----
igraph::E(combinedGraph)$sign <- ifelse(test = igraph::E(combinedGraph)$weight > 0, yes = 1, no = -1)
igraph::E(combinedGraph)$weight <- abs(igraph::E(combinedGraph)$weight)

## construct a normalized and signed laplacian from the weighted precinct graph ----
laplacianMatrix <- combinedGraph |> signnet::laplacian_matrix_signed(norm = TRUE, sparse = TRUE)

## extract 8 smallest eigenvectors from laplacian matrix and normalize ----
eigenVectors <- laplacianMatrix |> RSpectra::eigs_sym(k = 8, which = "SM")
normalizedEigenVectors <- eigenVectors$vectors/sqrt(rowSums(eigenVectors$vectors^2) + 1e-12)

## display map of colorado for loadings of smallest eigenvalue ----
firstEigenValueFigure <- coPrecincts |>
  dplyr::mutate(EigenValue = normalizedEigenVectors[, 8]) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = EigenValue, color = EigenValue)) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::scale_color_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "Smallest Eigenvalue",
    fill = "Precinct Eigenvector Value",
    color = "Precinct Eigenvector Value"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## display map of colorado for loadings of second smallest eigenvalue ----
secondEigenValueFigure <- coPrecincts |>
  dplyr::mutate(EigenValue = eigenVectors$vectors[, 7]) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = EigenValue, color = EigenValue)) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::scale_color_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "Second Smallest Eigenvalue",
    fill = "Precinct Eigenvector Value",
    color = "Precinct Eigenvector Value"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## display map of colorado for loadings of third smallest eigenvalue ----
thirdEigenValueFigure <- coPrecincts |>
  dplyr::mutate(EigenValue = eigenVectors$vectors[, 6]) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = EigenValue, color = EigenValue)) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::scale_color_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "Third Smallest Eigenvalue",
    fill = "Precinct Eigenvector Value",
    color = "Precinct Eigenvector Value"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## display map of colorado for loadings of fourth smallest eigenvalue ----
fourthEigenValueFigure <- coPrecincts |>
  dplyr::mutate(EigenValue = eigenVectors$vectors[, 5]) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = EigenValue, color = EigenValue)) +
  ggplot2::geom_sf(data = coCities, color = "#000000", shape = 15) +
  ggplot2::geom_sf_text(
    data = coCities,
    mapping = ggplot2::aes(label = City),
    color = "#000000",
    size = 2.5,
    hjust = 0,
    vjust = 0,
    nudge_x = 0.1
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::scale_color_gradient2(
    low = "#8c4a00",
    mid = "#FFFFFF",
    high = "#93bbb0",
    midpoint = 0
  ) +
  ggplot2::labs(
    title = "Fourth Smallest Eigenvalue",
    fill = "Precinct Eigenvector Value",
    color = "Precinct Eigenvector Value"
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(1, "null"),
    legend.margin = ggplot2::margin(l = 0.05, r = 0.05, unit = "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## create combined eigenvalue figure ----
eigenValueFigure <- (firstEigenValueFigure + secondEigenValueFigure)/
  (thirdEigenValueFigure + fourthEigenValueFigure) +
  patchwork::plot_annotation(
    title = "Latent Community Structure from Eigenvectors of Signed Laplacian",
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold",
        size = 20
      )
    )
  )

## save strength metrics figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, eigenValueFigureFilename),
  plot = eigenValueFigure,
  width = 12, 
  height = 12, 
  units = "in", 
  dpi = 600
)


# additional clustering and network analysis considerations ----

## assign skater clusters from normalized eigenvectors ----
skaterClusters <- rgeoda::skater(
  k = 35,
  w = coPrecincts |> rgeoda::queen_weights(),
  df = as.data.frame(normalizedEigenVectors),
  bound_variable = rep(1, nrow(coPrecincts)),
  min_bound = 50
)

## gather precinct shapefile into clusters ----
coPrecinctClusters <- coPrecincts |>
  dplyr::mutate(Cluster = skaterClusters$Clusters) |>
  dplyr::group_by(Cluster) |>
  summarise(`2020 Vote Share` = sum(Population*RepublicanVoteShare)/sum(Population))

## initialize map object ----
coRedistMap <- redist::redist_map(
  coPrecincts,
  ndists = 8,
  total_pop = Population,
  pop_tol = 0.05
)

eigenSumOfSquares <- function(plan, distr) {
  idx <- which(plan == distr)
  if (length(idx) <= 1) return(0)
  return(sum(scale(x = normalizedEigenVectors[idx, , drop = FALSE], scale = FALSE)^2))
}

constr <- coRedistMap |>
  redist::redist_constr() |>
  redist::add_constr_custom(strength = 1.0, fn = eigenSumOfSquares)

plans <- redist::redist_smc(
  map = coRedistMap,
  nsims = 10,
  constraints = constr,
  compactness = 0
)

redist::redist.plot.plans(
  plans = plans, 
  draws = "2", 
  shp = coPrecincts
)


# create location network ----
coLocationNetwork <- coPairwiseRequests |>
  dplyr::group_by(from, to, request) |>
  dplyr::summarise(weight = dplyr::n()) |>
  igraph::graph_from_data_frame(directed = FALSE) |>
  tidygraph::as_tbl_graph()

# visualize location network ----
coLocationNetwork |>
  ggraph::ggraph(layout = "fr") +
  ggraph::geom_edge_link(
    mapping = ggplot2::aes(
      color = factor(request),
      linewidth = weight,
      linetype = factor(request)
    ),
    alpha = 0.2
  ) +
  ggraph::geom_node_point(color = "#AAAAAA", alpha = 0.3) +
  ggraph::geom_node_text(mapping = ggplot2::aes(label = name), size = 2) +
  ggraph::scale_edge_color_manual(
    values = c(
      "\ngrouped with\n" = "#3B5973",
      "\nseparated from\n" = "#D7836C"
    )
  ) +
  ggplot2::guides(edge_linetype = "none") +
  ggplot2::labs(
    title = "Ground Truth Location Network for Colorado",
    edge_colour = "Request",
    edge_width = "Commenters"
  ) +
  ggraph::theme_graph()

# create commenter and location bipartite network ----
coBipartiteNetwork <- coPairwiseEdges |> igraph::graph_from_data_frame(directed = FALSE)
igraph::V(coBipartiteNetwork)$type <- igraph::V(coBipartiteNetwork)$name %in% coPairwiseRequests[["commentID"]]

# visualize bipartite network ----
coBipartiteNetwork |>
  tidygraph::as_tbl_graph() |>
  tidygraph::activate(nodes) |>
  dplyr::mutate(Mode = dplyr::case_when(type ~ "Commenter", .default = "Request")) |>
  ggraph::ggraph(layout = "fr") +
  ggraph::geom_edge_link(alpha = 0.1) +
  ggraph::geom_node_point(mapping = ggplot2::aes(color = Mode, size = Mode), alpha = 0.5) +
  ggplot2::scale_color_manual(values = c("Commenter" = "#3B5973", "Request" = "#D7836C")) +
  ggplot2::scale_size_manual(values = c("Commenter" = 5, "Request" = 2)) +
  ggplot2::labs(title = "Ground Truth Bipartite Network for Colorado") +
  ggraph::theme_graph()

coNetworkNeighbors <- coBipartiteNetwork |>
  tidygraph::as_tbl_graph() |>
  tidygraph::activate(nodes) |>
  dplyr::mutate(
    Neighbors = tidygraph::local_members(mindist = 1),
    NeighborCount = tidygraph::local_size(mindist = 1)
  ) |>
  dplyr::filter(!type) |>
  tibble::as_tibble()
