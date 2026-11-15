
calculateGOFMetrics <- function(model) {
  
  ## create custom goodness of fit statistics ----
  if (class(model) == "lm") {
    gofOutput = tibble::tibble(
      "Pseudo R²" = round(summary(model)$r.squared, digits = 3),
      "AIC" = round(stats::AIC(model)),
      "BIC" = round(stats::BIC(model)),
      "Log-Likelihood" = round(as.numeric(stats::logLik(model)))
    ) |> as.data.frame()
  } else if (class(model) == "Sarlm") {
    gofOutput = tibble::tibble(
      "Pseudo R²" = round(summary(model, Nagelkerke = TRUE)$NK, digits = 3),
      "AIC" = round(stats::AIC(model)),
      "BIC" = round(stats::BIC(model)),
      "Log-Likelihood" = round(as.numeric(model$LL))
    ) |> as.data.frame()
  }
  
  ## convert goodness of fit statistics to characters to preserve rounding ----
  gofOutput <- gofOutput |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character))
  
  ## return goodness of fit statistics ----
  return(gofOutput)
}