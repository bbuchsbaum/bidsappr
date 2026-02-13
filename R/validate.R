#' Minimal BIDS validation
#'
#' Performs a lightweight check that the input dataset has the basic structure
#' expected of a BIDS dataset. This is not a full validator; it checks for
#' `dataset_description.json` and at least one `sub-*` directory.
#'
#' @param ctx A `bidsapp_ctx` object.
#' @return A list with `ok` (logical) and optionally `error` (character).
#' @noRd
validate_minimal_bids <- function(ctx) {
  dd <- file.path(ctx$bids_dir, "dataset_description.json")
  if (!file.exists(dd)) {
    return(list(ok = FALSE, error = "Missing dataset_description.json at BIDS root."))
  }

  subs <- ctx$subjects()
  if (!length(subs)) {
    return(list(ok = FALSE, error = "No sub-* directories found."))
  }

  list(ok = TRUE)
}
