
# Script 09: Construct Network Models for Colorado Web Comment Requests

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(ggplot2)
library(alarmdata)
library(redist)
library(igraph)
library(signnet)
library(RSpectra)
library(spdep)
library(rgeoda)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
figurePath <- "./Figures/Colorado"
coWebCommentDataFilename <- "COWebComments.rds"
coWebCommenterInfoFilename <- "COWebCommenterInfo.rds"
coWebCommentRequestsFilename <- "COWebCommentRequests.rds"
coWebCommentRequestCongruenceFilename <- "COWebCommentRequestCongruence.rds"
weekConcentrationFigureFilename <- "WeekConcentrationFigure.png"
zctaConcentrationFigureFilename <- "ZCTAConcentrationFigure.png"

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
  .x = 1:101,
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

## add commenter count quintile memberships ----
concentrationSimulations[["Commenter Count Quintile"]] <- ggplot2::cut_number(
  x = concentrationSimulations$Commenters,
  n = 5
)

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


# clustering from a precinct by precinct network ----

## import colorado precincts data ----
coPrecincts <- alarmdata::alarm_census_vest(state = "CO", geometry = TRUE) |>
  sf::st_transform(crs = "NAD83") |>
  sf::st_make_valid()

## initialize precinct adjacency matrix ----
precinctByPrecinctMatrix <- matrix(
  data = 0,
  nrow = nrow(coPrecincts),
  ncol = nrow(coPrecincts),
  dimnames = list(coPrecincts[["GEOID20"]], coPrecincts[["GEOID20"]])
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
    if (request %in% c("grouped", "kept whole")) {
      precinctEdges <- precincts1$PrecinctID |> expand.grid(precincts2$PrecinctID) |> as.matrix()
      precinctEdges <- rbind(precinctEdges, precinctEdges[, c(2, 1)])
      precinctByPrecinctMatrix[precinctEdges] <<- precinctByPrecinctMatrix[precinctEdges] + commenters
    } else if (request == "separated") {
      precinctEdges <- precincts1$PrecinctID |> expand.grid(precincts2$PrecinctID) |> as.matrix()
      precinctEdges <- rbind(precinctEdges, precinctEdges[, c(2, 1)])
      precinctByPrecinctMatrix[precinctEdges] <<- precinctByPrecinctMatrix[precinctEdges] - commenters
    }
  }
)

## construct precinct graph ----
precinctGraph <- igraph::graph_from_adjacency_matrix(
  adjmatrix = precinctByPrecinctMatrix,
  mode = "undirected",
  weighted = TRUE
)

## deconstruct weights into signs and magnitudes ----
igraph::E(precinctGraph)$sign <- ifelse(test = igraph::E(precinctGraph)$weight > 0, yes = 1, no = -1)
igraph::E(precinctGraph)$weight <- abs(igraph::E(precinctGraph)$weight)

## construct a normalized and signed laplacian from the weighted precinct graph ----
laplacianMatrix <- precinctGraph |> signnet::laplacian_matrix_signed(norm = TRUE, sparse = TRUE)

## extract 8 smallest eigenvectors from laplacian matrix and normalize ----
eigenVectors <- laplacianMatrix |> RSpectra::eigs_sym(k = 8, which = "SM")
normalizedEigenVectors <- eigenVectors$vectors/sqrt(rowSums(eigenVectors$vectors^2) + 1e-12)

## assign skater clusters from normalized eigenvectors ----
skaterClusters <- rgeoda::skater(
  k = 8,
  w = coPrecincts |> rgeoda::queen_weights(),
  df = as.data.frame(normalizedEigenVectors),
  bound_variable = rep(1, nrow(coPrecincts)),
  min_bound = 350
)

## gather precinct shapefile into clusters ----
coPrecinctClusters <- coPrecincts |>
  dplyr::mutate(Cluster = skaterClusters$Clusters) |>
  dplyr::group_by(Cluster) |>
  summarise(`Total Population` = sum(pop, na.rm = TRUE), .groups = "drop")

## display map of colorado with assigned clusters ----
coPrecinctClusters |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(
    mapping = ggplot2::aes(fill = `Total Population`),
    color = "#000000",
  ) +
  ggplot2::scale_fill_gradient(low = "#bed6cf", high = "#2c3834") +
  ggplot2::labs(
    title = "Spatially Constrained Clustering on Signed Laplacian",
    fill = "Cluster Population"
  ) +
  ggplot2::theme_minimal()

## initialize map object ----
coRedistMap <- redist::redist_map(
  coPrecincts,
  ndists = 8,
  total_pop = pop,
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
  draws = "1", 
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
