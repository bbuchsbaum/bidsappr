#' Parse base BIDS App arguments
#'
#' Extracts `bids_dir`, `output_dir`, and `analysis_level` from argv.
#' Supports both positional form and flag-form.
#'
#' @param argv Character vector of command-line arguments.
#' @return A list with `bids_dir`, `output_dir`, `analysis_level`, and `rest`,
#'   or NULL if arguments are malformed.
#' @noRd
parse_base_args <- function(argv) {
  # Positional form: bids_dir output_dir analysis_level [opts...]
  if (length(argv) >= 3 && !startsWith(argv[[1]], "-")) {
    return(list(
      bids_dir = argv[[1]],
      output_dir = argv[[2]],
      analysis_level = argv[[3]],
      rest = if (length(argv) > 3) argv[4:length(argv)] else character()
    ))
  }

  # Flag-form
  bids_dir <- take_flag(argv, c("--input-dataset", "--bids_dir", "--bids-dir"))
  output_dir <- take_flag(argv, c("--output-location", "--output_dir", "--output-dir"))
  analysis_level <- take_flag(argv, c("--analysis-level", "--analysis_level"))

  if (is.null(bids_dir) || is.null(output_dir) || is.null(analysis_level)) return(NULL)

  rest <- drop_consumed(argv, c(
    "--input-dataset", "--bids_dir", "--bids-dir",
    "--output-location", "--output_dir", "--output-dir",
    "--analysis-level", "--analysis_level"
  ))

  list(bids_dir = bids_dir, output_dir = output_dir,
       analysis_level = analysis_level, rest = rest)
}

#' Normalize analysis level string
#' @param x Analysis level string.
#' @return "participant", "group", or NA_character_.
#' @noRd
normalize_analysis_level <- function(x) {
  x <- tolower(x)
  if (x %in% c("participant", "subject")) return("participant")
  if (x %in% c("group")) return("group")
  NA_character_
}

#' Extract a flag value from argv
#' @param argv Character vector.
#' @param names Flag names to search for.
#' @return The flag value, or NULL if not found.
#' @noRd
take_flag <- function(argv, names) {
  for (nm in names) {
    # --flag=value form
    hit <- which(startsWith(argv, paste0(nm, "=")))
    if (length(hit)) return(sub(paste0("^", nm, "="), "", argv[[hit[[1]]]]))

    # --flag value form
    hit <- which(argv == nm)
    if (length(hit) && hit[[1]] < length(argv)) return(argv[[hit[[1]] + 1]])
  }
  NULL
}

#' Remove consumed flags from argv
#' @param argv Character vector.
#' @param names Flag names that were consumed.
#' @return Character vector with consumed flags removed.
#' @noRd
drop_consumed <- function(argv, names) {
  out <- character()
  i <- 1
  while (i <= length(argv)) {
    a <- argv[[i]]
    consumed <- FALSE
    for (nm in names) {
      if (a == nm) { consumed <- TRUE; i <- i + 2; break }
      if (startsWith(a, paste0(nm, "="))) { consumed <- TRUE; i <- i + 1; break }
    }
    if (!consumed) { out <- c(out, a); i <- i + 1 }
  }
  out
}
