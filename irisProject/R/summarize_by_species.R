# Define the function
summarize_by_species <- function(df = datasets::iris) {
  numeric_cols <- vapply(df, is.numeric, logical(1))
  num_df <- df[, numeric_cols, drop = FALSE]
  species <- df$Species

  agg_mean <- aggregate(num_df, by = list(Species = species), FUN = mean)
  agg_sd   <- aggregate(num_df, by = list(Species = species), FUN = sd)

  reshape_mean <- stats::reshape(
    agg_mean,
    idvar = "Species",
    varying = list(names(num_df)),
    v.names = "Mean",
    times = names(num_df),
    timevar = "Variable",
    direction = "long"
  )

  reshape_sd <- stats::reshape(
    agg_sd,
    idvar = "Species",
    varying = list(names(num_df)),
    v.names = "SD",
    times = names(num_df),
    timevar = "Variable",
    direction = "long"
  )

  merged <- merge(
    reshape_mean[, c("Species", "Variable", "Mean")],
    reshape_sd[, c("Species", "Variable", "SD")],
    by = c("Species", "Variable")
  )
  rownames(merged) <- NULL

  print(merged)
  invisible(merged)
}

#  Call the function
summarize_by_species()
