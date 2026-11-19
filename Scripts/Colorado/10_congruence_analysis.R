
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
coWebCommentRequestCongruenceFilename <- "COWebCommentRequestCongruence.rds"

# import colorado web comment requests ----
coWebCommentRequests <- readRDS(file = file.path(dataPath, coWebCommentRequestsFilename))

# import colorado web comment request congruence ----
coWebCommentRequestCongruence <- readRDS(file = file.path(dataPath, coWebCommentRequestCongruenceFilename))


# request congruence modeling ----

## remove infinite values ----
coWebCommentRequestCongruence <- coWebCommentRequestCongruence |>
  dplyr::filter(!is.infinite(`Benchmarked Congruence`), !is.infinite(`Raw Congruence`))

## request congruence scatterplot ----
coWebCommentRequestCongruence |>  
  ggplot2::ggplot(mapping = ggplot2::aes(x = Commenters, y = `Benchmarked Congruence`)) +
  ggplot2::geom_point(
    mapping = ggplot2::aes(
      color = factor(Request),
      shape = factor(Request),
      size = `Total Population`
    ),
    alpha = 0.4,
    position = ggplot2::position_dodge(width = 0.1)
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
  ggplot2::ylim(c(-6, 4)) +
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
