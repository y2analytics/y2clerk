# unwrap_conjoint(): convert a y2conjoint `conjoint_df` to a plain tibble.
# Its protected-column guards abort the select()/mutate() calls freqs() and
# multi_freqs() use internally. Matched by class only, so y2conjoint is not a
# dependency. All other inputs are returned unchanged.
unwrap_conjoint <- function(dataset) {
  if (inherits(dataset, "conjoint_df")) {
    return(tibble::as_tibble(dataset))
  }
  dataset
}
