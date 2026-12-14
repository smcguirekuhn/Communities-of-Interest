
# Script 10: Analyze Comment Request Congruence with Simulated and Enacted Plans

# reset global environment ----
rm(list = ls())

# import packages ----
library(purrr)
library(tidyr)
library(dplyr)
library(tigris)
library(ggplot2)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/Colorado/"
figurePath <- "./Figures/Colorado"
tablesPath <- "./Tables/Colorado"
coWebCommentRequestsFilename <- "COWebCommentRequests.rds"
coCongruenceMatrixFilename <- "COCongruenceMatrix.rds"
coWebCommentCongruenceFilename <- "COWebCommentCongruence.rds"
aggregateCongruenceFigureFilename <- "AggregateCongruenceFigure.png"
congruenceModelTableFilename <- "CongruenceModelTable.rds"

# import colorado web comment requests ----
coWebCommentRequests <- readRDS(file = file.path(dataPath, coWebCommentRequestsFilename))

# import colorado congruence matrix ----
coCongruenceMatrix <- readRDS(file = file.path(dataPath, coCongruenceMatrixFilename))

# import colorado web comment request congruence ----
coWebCommentCongruence <- readRDS(file = file.path(dataPath, coWebCommentCongruenceFilename))


# aggregate congruence figure ----

## create aggregate congruence figure ----
aggregateCongruenceFigure <- coCongruenceMatrix[, -1] |>
  colMeans(na.rm = TRUE) |>
  tibble::enframe(name = "Simulation", value = "Mean Congruence") |>
  ggplot2::ggplot(mapping = ggplot2::aes(x = `Mean Congruence`)) +
  ggplot2::geom_histogram(binwidth = 0.002, fill = "#AAAAAA") +
  ggplot2::geom_vline(xintercept = mean(coCongruenceMatrix[, 1], na.rm = TRUE), color = "#FF0000") +
  ggplot2::labs(
    title = "Aggregate Congruence by Colorado IRC\nCompared to Nonpartisan Simulations",
    x = "Mean Congruence",
    y = "Simulation Count"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )

## save aggregate congruence figure ----
ggplot2::ggsave(
  filename = file.path(figurePath, aggregateCongruenceFigureFilename),
  plot = aggregateCongruenceFigure,
  width = 8, 
  height = 6, 
  units = "in", 
  dpi = 600
)


# request congruence modeling ----

# ## define function to calculate jaccard similarity for pairs of precincts ----
# precinctPairsJaccard <- function(pairs1, pairs2) {
#   intersectPairs <- length(intersect(pairs1, pairs2))
#   unionPairs <- length(union(pairs1, pairs2))
#   if (unionPairs == 0) return(0)
#   return(intersectPairs/unionPairs)
# } |> Vectorize(SIMPLIFY = TRUE)
# 
# 
# precinctPairs <- purrr::pmap(
#   .progress = "Assigning Precinct Pairs",
#   .l = list(
#     coWebCommentCongruence$Precincts1[1:1000],
#     coWebCommentCongruence$Precincts2[1:1000],
#     coWebCommentCongruence$Request[1:1000]
#   ),
#   .f = \(precincts1, precincts2, request) {
#     
#     ### assign request precincts ----
#     precincts1 <- precincts1$PrecinctID[precincts1$Weight >= 0.5]
#     precincts2 <- precincts2$PrecinctID[precincts2$Weight >= 0.5]
#     
#     ### add weighted precinct edges to appropriate matrix ----
#     if (request == "kept whole") {
#       precincts <- c(precincts1, precincts2) |> unique()
#       precinctEdges <- expand.grid(precincts, precincts) |> as.matrix()
#       precinctEdges <- paste(
#         pmin(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         pmax(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         sep = "+"
#       ) |> unique()
#     } else if (request == "grouped") {
#       precincts <- c(precincts1, precincts2) |> unique()
#       precinctEdges <- expand.grid(precincts, precincts) |> as.matrix()
#       precinctEdges <- paste(
#         pmin(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         pmax(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         sep = "+"
#       ) |> unique()
#     } else if (request == "separated") {
#       if (length(precincts1) >= length(precincts2)) {
#         precincts1 <- precincts1[!precincts1 %in% precincts2]
#       } else {
#         precincts2 <- precincts2[!precincts2 %in% precincts1]
#       }
#       precinctEdges <- expand.grid(precincts1, precincts2) |> as.matrix()
#       precinctEdges <- paste(
#         pmin(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         pmax(as.character(precinctEdges[, 1]), as.character(precinctEdges[, 2])),
#         sep = "-"
#       ) |> unique()
#     }
#     
#     ### return precinct pairs ----
#     return(precinctEdges)
#   }
# )
# 
# # create similarity matrix based on precinct pairs ----
# precinctPairsSimilarity <- outer(
#   X = precinctPairs,
#   Y = precinctPairs,
#   FUN = precinctPairsJaccard
# )

## create logged commenter count and population variables ----
coWebCommentCongruence <- coWebCommentCongruence |>
  dplyr::mutate(
    `Logged Commenter Count` = log(Commenters),
    `Logged Population` = log(`Total Population`)
  )

## fit linear model on request level raw congruence ----
linearModel <- stats::lm(
  formula = `Raw Congruence` ~
    `Nonpartisan Congruence` +
    `Republican Advantage` +
    `Minority Advantage` +
    `Competition Advantage` +
    `Logged Commenter Count` +
    `Logged Population`,
  data = coWebCommentCongruence
)

stats::lm(
  formula = `Logged Commenter Count` ~
    `Nonpartisan Congruence` +
    `Republican Advantage` +
    `Minority Advantage` +
    `Competition Advantage` +
    `Logged Population`,
  data = coWebCommentCongruence
) |> summary()

## fit fractional logit model on request level raw congruence ----
fractionalLogitModel <- stats::glm(
  formula = `Raw Congruence` ~
    `Nonpartisan Congruence` +
    `Republican Advantage` +
    `Minority Advantage` +
    `Competition Advantage` +
    `Logged Commenter Count` +
    `Logged Population`,
  data = coWebCommentCongruence,
  family = stats::quasibinomial
)

## save model summary ----
modelsummary::modelsummary(
  models = list(
    `Standard OLS` = linearModel,
    `Fractional Logit` = fractionalLogitModel
  ),
  stars = TRUE,
  estimate = "{estimate}{stars} ({std.error})",
  statistic = NULL,
  output = "data.frame"
) |>
  dplyr::select(-c(part, statistic)) |>
  dplyr::rename(Term = term) |>
  saveRDS(file = file.path(tablesPath, congruenceModelTableFilename))


# benchmarked congruence figure ----

## remove infinite values ----
coWebCommentCongruence <- coWebCommentCongruence |>
  dplyr::filter(!is.infinite(`Benchmarked Congruence`), !is.infinite(`Raw Congruence`))

## request congruence scatterplot ----
coWebCommentCongruence |>  
  ggplot2::ggplot(
    mapping = ggplot2::aes(
      x = `Republican Advantage`,
      y = `Benchmarked Congruence`
    )
  ) +
  ggplot2::geom_point(
    mapping = ggplot2::aes(
      shape = factor(Request),
      size = Commenters
    ),
    color = "#132B43",
    alpha = 0.4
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
  ggplot2::scale_size_continuous(range = c(0.5, 5)) +
  ggplot2::ylim(c(-6, 4)) +
  ggplot2::labs(
    y = "Benchmarked Congruence Z-Scores",
    title = "Benchmarked Congruence by Request",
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
