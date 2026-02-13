#' Create a minimal BIDS dataset for testing
#' @param path Directory to create the BIDS dataset in.
#' @param subjects Character vector of subject IDs (without "sub-" prefix).
#' @param sessions Character vector of session IDs (without "ses-" prefix), or NULL.
#' @param with_func Logical; create functional data files.
#' @param with_anat Logical; create anatomical data files.
#' @return The path (invisibly).
#' @noRd
create_minimal_bids <- function(path, subjects = c("01", "02"),
                                sessions = NULL,
                                with_func = TRUE, with_anat = TRUE) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)

  # Write dataset_description.json
  dd <- list(
    Name = "Test Dataset",
    BIDSVersion = "1.10.0",
    DatasetType = "raw"
  )
  jsonlite::write_json(dd, file.path(path, "dataset_description.json"),
                       auto_unbox = TRUE, pretty = TRUE)

  for (sub in subjects) {
    sub_dir <- file.path(path, paste0("sub-", sub))

    if (is.null(sessions)) {
      # No sessions
      if (with_anat) {
        anat_dir <- file.path(sub_dir, "anat")
        dir.create(anat_dir, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(anat_dir, sprintf("sub-%s_T1w.nii.gz", sub)))
      }
      if (with_func) {
        func_dir <- file.path(sub_dir, "func")
        dir.create(func_dir, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(func_dir, sprintf("sub-%s_task-rest_bold.nii.gz", sub)))
      }
    } else {
      for (ses in sessions) {
        ses_dir <- file.path(sub_dir, paste0("ses-", ses))
        if (with_anat) {
          anat_dir <- file.path(ses_dir, "anat")
          dir.create(anat_dir, recursive = TRUE, showWarnings = FALSE)
          file.create(file.path(anat_dir, sprintf("sub-%s_ses-%s_T1w.nii.gz", sub, ses)))
        }
        if (with_func) {
          func_dir <- file.path(ses_dir, "func")
          dir.create(func_dir, recursive = TRUE, showWarnings = FALSE)
          file.create(file.path(func_dir, sprintf("sub-%s_ses-%s_task-rest_bold.nii.gz", sub, ses)))
        }
      }
    }
  }

  invisible(path)
}
