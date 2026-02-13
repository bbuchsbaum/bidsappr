#' Create default metadata for a BIDS App
#' @param app_pkg Package name.
#' @return A list with `name` and `bids_version`.
#' @noRd
default_meta <- function(app_pkg) {
  list(
    name = app_pkg,
    bids_version = "1.10.0"
  )
}

#' Retrieve optional app_meta() from an app package
#' @param app_pkg Package name.
#' @return A list of metadata, or NULL.
#' @noRd
get_app_meta <- function(app_pkg) {
  ns <- tryCatch(asNamespace(app_pkg), error = function(e) NULL)
  if (is.null(ns)) return(NULL)
  if (exists("app_meta", ns, inherits = FALSE)) {
    fn <- get("app_meta", ns, inherits = FALSE)
    return(fn())
  }
  NULL
}

#' Retrieve app_meta from a directory-based app environment
#' @param env The environment containing app functions.
#' @return A list of metadata, or NULL.
#' @noRd
get_app_meta_env <- function(env) {
  if (exists("app_meta", env, inherits = FALSE)) {
    fn <- get("app_meta", env, inherits = FALSE)
    return(fn())
  }
  NULL
}

#' Merge app metadata over defaults
#' @param a Default metadata list.
#' @param b Override metadata list (or NULL).
#' @return Merged list.
#' @noRd
merge_meta <- function(a, b) {
  if (is.null(b)) return(a)
  modifyList(a, b)
}

#' Write dataset_description.json for derivatives
#'
#' Creates a BIDS-compliant `dataset_description.json` in the derivatives
#' output root directory.
#'
#' @param ctx A `bidsapp_ctx` object.
#' @param meta A list of metadata (from `default_meta()` merged with app overrides).
#' @return The path to the written file (invisibly).
#' @export
write_derivative_description <- function(ctx, meta) {
  desc_path <- file.path(ctx$out_root(), "dataset_description.json")

  generated_by_entry <- list(
    Name = ctx$app_name,
    Version = ctx$app_version
  )

  if (!is.null(meta$generated_by_extra)) {
    generated_by_entry <- modifyList(generated_by_entry, meta$generated_by_extra)
  }

  # CRITICAL: Use I() to force GeneratedBy to always be a JSON array,
  # even with a single element. Without this, auto_unbox would write it
  # as an object, which violates the BIDS spec.
  dd <- list(
    Name = meta$name %||% ctx$app_name,
    BIDSVersion = meta$bids_version %||% "1.10.0",
    DatasetType = "derivative",
    GeneratedBy = I(list(generated_by_entry))
  )

  if (!is.null(meta$how_to_acknowledge)) {
    dd$HowToAcknowledge <- meta$how_to_acknowledge
  }

  ctx$write_json(desc_path, dd, pretty = TRUE)
}
