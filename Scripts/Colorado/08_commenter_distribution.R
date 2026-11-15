
# Script 08: Create Descriptive Figures from Colorado Web Comments

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(stringr)
library(tigris)
library(ggplot2)
library(scales)
library(tidygraph)
library(wru)
library(zipWRUext2)
library(humaniformat)
library(rurality)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
figurePath <- "./Figures/Colorado"
tablesPath <- "./Tables/Colorado"
coWebCommentsFilename <- "COWebComments.rds"
coZCTAsFilename <- "COZCTAs.rds"
coWebCommenterInfoFilename <- "COWebCommenterInfo.rds"
coWebCommentRequestsFilename <- "COWebCommentRequests.rds"
coWebCommentRequestCongruenceFilename <- "COWebCommentRequestCongruence.rds"
allGroundTruthLocationsFilename <- "./Validation/GroundTruth/AllGroundTruthLocations.rds"
allGroundTruthRequestsFilename <- "./Validation/GroundTruth/AllGroundTruthRequests.rds"
exampleCommentNetworkFilename <- "ExampleCommentNetwork.png"
coCommenterMapFilename <- "COCommenterMap.png"
zctaRacialSamplingFilename <- "ZCTARacialSampling.png"
commentDensityModelTableFilename <- "CommentDensityModelTable.rds"
requestSummaryTableFilename <- "RequestSummaryTable.rds"

# import colorado web comments ----
coWebComments <- readRDS(file = file.path(dataPath, coWebCommentsFilename))

# import colorado web commenter info ----
coWebCommenterInfo <- readRDS(file = file.path(dataPath, coWebCommenterInfoFilename))

# import colorado zcta data ----
coZCTAs <- readRDS(file = file.path(dataPath, coZCTAsFilename))

# import colorado web comment requests ----
coWebCommentRequests <- readRDS(file = file.path(dataPath, coWebCommentRequestsFilename))

# import colorado web comment request congruence ----
coWebCommentRequestCongruence <- readRDS(file = file.path(dataPath, coWebCommentRequestCongruenceFilename))

# import all ground truth locations ----
allGroundTruthLocations <- readRDS(file = file.path(allGroundTruthLocationsFilename))

# import all ground truth requests ----
allGroundTruthRequests <- readRDS(file = file.path(allGroundTruthRequestsFilename))


# example comment network ----

## hand code node centroids ----
nodeCentroids <- dplyr::tibble(
  name = c(
    "Manitou Springs (City)",
    "Old Colorado City (Neighborhood)",
    "Downtown Colorado Springs (City)",
    "Southeastern Colorado Springs (City)",
    "Tri-Lakes area (Region)",
    "Monument (Town)",
    "Palmer Lake (Town)",
    "Colorado Springs (City)",
    "State House District 17 (State House District)",
    "State House District 18 (State House District)"
  ),
  display = c(
    "Manitou Springs",
    "Old Colorado City",
    "Downtown\nColorado Springs",
    "Southeastern\nColorado Springs",
    "Tri-Lakes area",
    "Monument",
    "Palmer Lake",
    "Colorado Springs",
    "State House\nDistrict 17",
    "State House\nDistrict 18"
  ),
  x = c(1, 2, 2.5, 3.5, 2, 2, 1, 3, 4, 2),
  y = c(2, 2, 1.5, 1, 4, 3.5, 4, 2, 1, 1.5)
)

## create comment requests matrix ----
commentRequestsMatrix <- createRequestsMatrix(
  locationNodes = allGroundTruthLocations |>
    dplyr::filter(State == "Colorado", CommentID == 2242) |>
    dplyr::pull(FullLocationName),
  commentRequests = allGroundTruthRequests |>
    dplyr::filter(State == "Colorado", CommentID == 2242)
)

## format separations matrix ----
commentRequestsMatrix$Separations <- commentRequestsMatrix$Separations |>
  igraph::graph_from_adjacency_matrix(mode = "undirected") |>
  tidygraph::as_tbl_graph() |>
  tidygraph::activate(edges) |>
  tidygraph::mutate(EdgeType = "Separated") |>
  tidygraph::as_tibble()

## format groupings matrix ----
commentRequestsMatrix$Groupings <- commentRequestsMatrix$Groupings |>
  igraph::graph_from_adjacency_matrix(mode = "undirected") |>
  tidygraph::as_tbl_graph() |>
  tidygraph::left_join(y = nodeCentroids, by = c("name")) |>
  tidygraph::activate(edges) |>
  tidygraph::mutate(EdgeType = "Grouped") |>
  tidygraph::bind_edges(commentRequestsMatrix$Separations) |>
  igraph::as.igraph()

## create example comment network plot ----
exampleCommentNetwork <- commentRequestsMatrix$Groupings |>
  ggraph::ggraph(layout = "manual", x = x, y = y) +
  ggraph::geom_edge_link(mapping = ggplot2::aes(color = EdgeType), alpha = 0.5, linewidth = 1.75) +
  ggraph::geom_node_text(mapping = ggplot2::aes(label = display)) +
  ggraph::scale_edge_color_manual(
    values = c("Grouped" = "#BBBBBB", "Separated" = "#FF0000"),
    name = "Edge Type"
  ) +
  ggplot2::coord_cartesian(clip = "off") +
  ggplot2::labs(title = "Example Comment Location Network") +
  ggraph::theme_graph() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save example comment network ----
ggplot2::ggsave(
  filename = file.path(figurePath, exampleCommentNetworkFilename),
  plot = exampleCommentNetwork,
  width = 8, 
  height = 6, 
  units = "in", 
  dpi = 600
)


# colorado zip code modeling ----

## sort comment counts by zip code ----
coWebCommentCounts <- coWebCommenterInfo |>
  dplyr::group_by(ZIPCode) |>
  dplyr::summarise(Comments = dplyr::n()) |>
  dplyr::ungroup()

## add comment counts to zip code boundaries ----
coZCTAs <- coZCTAs |>
  dplyr::left_join(coWebCommentCounts, by = "ZIPCode") |>
  tidyr::replace_na(replace = list(Comments = 0)) |>
  dplyr::mutate(`Logged Comments` = log1p(Comments))


# colorado comment density map ----

## import new legislative district boundaries ----
legislativeBoundaries2022 <- tigris::congressional_districts(state = "CO", year = 2022)

## create colorado commenter map ----
coCommenterMap <- coZCTAs |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = Comments), color = NA) +
  ggplot2::geom_sf(data = legislativeBoundaries2022, fill = NA, color = "#333333") + 
  ggplot2::geom_sf_text(
    data = legislativeBoundaries2022,
    mapping = ggplot2::aes(label = CD118FP),
    size = 5,
    color = "#333333"
  ) +
  ggplot2::scale_fill_gradient(low = "#FFFFFF", high = "#405149", trans = "log1p") +
  ggplot2::labs(
    title = "Colorado Web Commenter ZIP Codes",
    fill = "COI Comments",
    x = "Longitude",
    y = "Latitude"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(0.1, "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save colorado commenter map ----
ggplot2::ggsave(
  filename = file.path(figurePath, coCommenterMapFilename),
  plot = coCommenterMap,
  width = 7, 
  height = 6, 
  units = "in", 
  dpi = 600
)


# spatial modeling by zcta ----

## create matrix of neighbor weights ----
neighborWeights <- spdep::nb2listw(
  neighbours = spdep::poly2nb(pl = coZCTAs, queen = TRUE),
  style = "W",
  zero.policy = TRUE
)

## fit full spatial error model ----
spatialErrorModel <- spatialreg::errorsarlm(
  formula = `Logged Comments` ~
    `Logged Population` +
    `Hearing Held` +
    `Proportion White` +
    `Proportion Over 65` +
    `RUCA Code Category`,
  data = coZCTAs,
  listw = neighborWeights,
  zero.policy = TRUE
)

## show spatial error model summary ----
summary(spatialErrorModel, Nagelkerke = TRUE)

## calculate marginal effect of logged population on comment density ----
spatialErrorModel$coefficients["`Logged Population`"]*
  (summary(coZCTAs$`Logged Population`)[5] - summary(coZCTAs$`Logged Population`)[2]) |>
  expm1()

## calculate combined effect of age, race, and hearing presence on comment density ----
(spatialErrorModel$coefficients["`Proportion Over 65`"]*(summary(coZCTAs$`Proportion Over 65`)[5] - summary(coZCTAs$`Proportion Over 65`)[2])) +
  (spatialErrorModel$coefficients["`Proportion White`"]*(summary(coZCTAs$`Proportion White`)[5] - summary(coZCTAs$`Proportion White`)[2])) +
  spatialErrorModel$coefficients["`Hearing Held`TRUE"] |>
  expm1()

## fit full spatial lag model ----
spatialLagModel <- spatialreg::lagsarlm(
  formula = `Logged Comments` ~
    `Logged Population` +
    `Hearing Held` +
    `Proportion White` +
    `Proportion Over 65` +
    `RUCA Code Category`,
  data = coZCTAs,
  listw = neighborWeights,
  zero.policy = TRUE
)

## show spatial error model summary ----
summary(spatialLagModel, Nagelkerke = TRUE)

## save model summary ----
modelsummary::modelsummary(
  models = list(
    `Spatial Error Model` = spatialErrorModel,
    `Spatial Lag Model` = spatialLagModel
  ),
  stars = TRUE,
  estimate = "{estimate}{stars} ({std.error})",
  statistic = NULL,
  coef_map = c(
    "`Logged Population`" = "Logged Population",
    "Logged Population" = "Logged Population",
    "`Hearing Held`TRUE" = "Hearing Held",
    "Hearing HeldTRUE" = "Hearing Held",
    "`Proportion White`" = "Proportion White",
    "Proportion White" = "Proportion White",
    "`Proportion Over 65`" = "Proportion Over 65",
    "Proportion Over 65" = "Proportion Over 65",
    "`RUCA Code Category`Micropolitan Area" = "Rurality: Micropolitan ZCTA",
    "RUCA Code CategoryMicropolitan Area" = "Rurality: Micropolitan ZCTA",
    "`RUCA Code Category`Small Town Area" = "Rurality: Small Town ZCTA",
    "RUCA Code CategorySmall Town Area" = "Rurality: Small Town ZCTA",
    "`RUCA Code Category`Rural Area" = "Rurality: Rural ZCTA",
    "RUCA Code CategoryRural Area" = "Rurality: Rural ZCTA",
    "lambda" = "lambda",
    "rho" = "rho"
  ),
  gof_function = calculateGOFMetrics,
  gof_map = c("Pseudo R²", "AIC", "BIC", "Log-Likelihood"),
  output = "data.frame"
) |>
  dplyr::select(-c(part, statistic)) |>
  dplyr::rename(Term = term) |>
  saveRDS(file = file.path(tablesPath, commentDensityModelTableFilename))

## check figure of spatial error residuals ----
coZCTAs |>
  tidyr::drop_na() |>
  dplyr::mutate(Residual = stats::residuals(spatialErrorModel)) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(mapping = ggplot2::aes(fill = Residual), color = NA) +
  ggplot2::scale_fill_gradient(low = "#FFFFFF", high = "#405149") +
  ggplot2::labs(
    title = "Residuals of Colorado Spatial Error Model of Comment Density",
    fill = "Residual",
    x = "Longitude",
    y = "Latitude"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(0.1, "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )


# zcta racial sampling figure ----

## set random seed ----
set.seed(seed = 1998)

## simulate 1000 draws from racial probability distributions ----
coWebCommenterRaceSimulations <- coWebCommenterInfo |>
  dplyr::select(-`Proportion Over 65`) |>
  dplyr::rowwise() |>
  dplyr::mutate(
    `Simulated Race` = list(
      dplyr::tibble(
        Type = rep(c("Surname Sampling", "Census Sampling"), each = 1000),
        Simulation = rep(1:1000, 2),
        `Simulated Race` = c(
          sample(
            x = c("White", "Black", "Hispanic", "Asian", "Other"),
            size = 1000,
            prob = dplyr::c_across(dplyr::starts_with("WRU")),
            replace = TRUE
          ),
          sample(
            x = c("White", "Black", "Hispanic", "Asian", "Other"),
            size = 1000,
            prob = dplyr::c_across(dplyr::starts_with("Proportion")),
            replace = TRUE
          )
        )
      )
    )
  ) |>
  dplyr::select(`Simulated Race`) |>
  tidyr::unnest(cols = "Simulated Race") |>
  dplyr::count(Type, Simulation, `Simulated Race`)

## create zcta racial sampling figure ----
zctaRacialSamplingFigure <- coWebCommenterRaceSimulations |>
  dplyr::mutate(
    `Simulated Race` = `Simulated Race` |>
      factor(levels = c("White", "Black", "Hispanic", "Asian", "Other")),
    n = n/nrow(coWebCommenterInfo)
  ) |>
  ggplot2::ggplot() +
  ggplot2::geom_density(
    mapping = ggplot2::aes(x = n, color = Type),
    alpha = 0.7,
    key_glyph = ggplot2::draw_key_path
  ) +
  ggplot2::scale_color_manual(
    values = c(
      "Surname Sampling" = "#405149",
      "Census Sampling" = "#C7A285"
    )
  ) +
  ggplot2::scale_x_continuous(
    trans = "logit",
    breaks = seq(0.1, 0.9, 0.1),
    labels = scales::label_percent(),
    limits = c(NA, 0.99)
  ) +
  ggplot2::facet_wrap(facets = ~`Simulated Race`, nrow = 5) +
  ggplot2::labs(
    title = "ZCTA Sampling of Colorado Commenter Race Estimates 
    Against Proportional Racial Sampling by ZCTA",
    x = "Commenter Proportion",
    y = "Density",
    color = "Simulated Sample"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = ggplot2::element_text(hjust = 0.5),
    legend.title.position = "top",
    legend.justification = "center",
    legend.key.width = ggplot2::unit(0.1, "npc"),
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save zcta racial sampling figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, zctaRacialSamplingFilename),
  plot = zctaRacialSamplingFigure,
  width = 8, 
  height = 8, 
  units = "in", 
  dpi = 600
)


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


# request congruence modeling ----

## request congruence scatterplot ----
coWebCommentRequestCongruence |>  
  ggplot2::ggplot(mapping = ggplot2::aes(x = Commenters, y = `Raw Congruence`)) +
  ggplot2::geom_point(
    mapping = ggplot2::aes(
      color = factor(Request),
      shape = factor(Request),
      size = `Total Population`
    ),
    alpha = 0.6
  ) +
  ggplot2::geom_hline(
    yintercept = qnorm(0.975),
    linetype = "dashed",
    color = "#FF0000"
  ) +
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dotted",
    color = "#000000"
  ) +
  ggplot2::geom_hline(
    yintercept = qnorm(0.025),
    linetype = "dashed",
    color = "#FF0000"
  ) +
  ggplot2::scale_color_manual(
    values = c(
      "kept whole" = "#bcc9d5",
      "grouped" = "#6e89a3",
      "separated" = "#384959"
    )
  ) +
  ggplot2::scale_size_continuous(range = c(0.5, 5)) +
  ggplot2::scale_x_log10() +
  ggplot2::labs(
    y = "Benchmarked Congruence Z-Scores",
    title = "Benchmarked Congruence by Request",
    color = "Request Type",
    shape = "Request Type"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )
