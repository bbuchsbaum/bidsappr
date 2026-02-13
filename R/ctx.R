#' Create a BIDS App context object
#'
#' @param bids_dir Path to the input BIDS dataset.
#' @param output_dir Path to the output directory.
#' @param analysis_level Either "participant" or "group".
#' @param app_name Application name (usually the package name).
#' @param app_version Application version string.
#' @param participant_label Character vector of participant IDs to process, or NULL for all.
#' @param session_label Character vector of session IDs to process, or NULL for all.
#' @param n_cpus Number of CPUs available.
#' @param mem_mb Memory available in MB.
#' @param work_dir Working directory for temporary files.
#' @param verbose Logical; if TRUE, log INFO messages.
#' @return A `bidsapp_ctx` object (S3 list).
#' @export
ctx_new <- function(bids_dir, output_dir, analysis_level,
                    app_name, app_version,
                    participant_label = NULL, session_label = NULL,
                    n_cpus = 1, mem_mb = NA_integer_,
                    work_dir = tempdir(), verbose = TRUE) {

  bids_dir <- normalizePath(bids_dir, mustWork = TRUE)
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  deriv_root <- file.path(normalizePath(output_dir, mustWork = TRUE), app_name)
  dir.create(deriv_root, recursive = TRUE, showWarnings = FALSE)

  logf <- function(level, msg) {
    if (!isTRUE(verbose) && level == "INFO") return(invisible(NULL))
    cat(sprintf("[%s] %s\n", level, msg), file = stderr())
  }

  subjects_from_fs <- function() {
    dirs <- list.dirs(bids_dir, recursive = FALSE, full.names = FALSE)
    subs <- sub("^sub-", "", dirs[startsWith(dirs, "sub-")])
    subs <- subs[nzchar(subs)]
    sort(subs)
  }

  sessions_from_fs <- function() {
    sub_dirs <- list.dirs(bids_dir, recursive = FALSE, full.names = TRUE)
    sub_dirs <- sub_dirs[startsWith(basename(sub_dirs), "sub-")]
    ses <- character()
    for (sd in sub_dirs) {
      ses_dirs <- list.dirs(sd, recursive = FALSE, full.names = FALSE)
      ses <- c(ses, sub("^ses-", "", ses_dirs[startsWith(ses_dirs, "ses-")]))
    }
    sort(unique(ses[nzchar(ses)]))
  }

  apply_filter <- function(xs, filter) {
    if (is.null(filter) || length(filter) == 0) return(xs)
    filter <- sub("^sub-", "", filter)
    filter <- sub("^ses-", "", filter)
    intersect(xs, filter)
  }

  # Lightweight BIDS file querying using base R
  files_query <- function(suffix = NULL, datatype = NULL, extension = NULL,
                          subject = NULL, session = NULL, task = NULL, run = NULL) {
    subs <- if (!is.null(subject)) subject else apply_filter(subjects_from_fs(), participant_label)
    all_files <- character()
    for (sub in subs) {
      sub_dir <- file.path(bids_dir, paste0("sub-", sub))
      if (!dir.exists(sub_dir)) next
      fls <- list.files(sub_dir, recursive = TRUE, full.names = TRUE)
      all_files <- c(all_files, fls)
    }

    if (length(all_files) == 0) {
      return(data.frame(
        path = character(), subject = character(), session = character(),
        task = character(), run = character(), suffix = character(),
        extension = character(), datatype = character(),
        stringsAsFactors = FALSE
      ))
    }

    # Parse BIDS entities from filenames
    basenames <- basename(all_files)
    dirnames <- dirname(all_files)

    parse_entity <- function(x, key) {
      pattern <- paste0("(?:^|_)", key, "-([^_/.]+)")
      m <- regexpr(pattern, x, perl = TRUE)
      result <- rep(NA_character_, length(x))
      matched <- m > 0
      if (any(matched)) {
        result[matched] <- sub(paste0(".*", key, "-"), "", regmatches(x, m))
      }
      result
    }

    parse_suffix <- function(x) {
      # suffix is the last _-separated part before the extension
      base_no_ext <- sub("\\.[^.]+$", "", x)
      # Remove nested extensions like .nii.gz
      base_no_ext <- sub("\\.[^_]+$", "", base_no_ext)
      parts <- strsplit(base_no_ext, "_")
      vapply(parts, function(p) p[length(p)], character(1))
    }

    parse_extension <- function(x) {
      # Handle .nii.gz and similar
      vapply(x, function(fn) {
        m <- regmatches(fn, regexpr("\\.[^_]+$", fn))
        if (length(m) > 0) m else NA_character_
      }, character(1), USE.NAMES = FALSE)
    }

    parse_datatype <- function(paths) {
      # datatype is the directory name immediately containing the file (anat, func, etc)
      vapply(paths, function(p) {
        parts <- strsplit(dirname(p), .Platform$file.sep)[[1]]
        dt <- parts[length(parts)]
        if (startsWith(dt, "sub-") || startsWith(dt, "ses-")) NA_character_ else dt
      }, character(1), USE.NAMES = FALSE)
    }

    df <- data.frame(
      path = all_files,
      subject = parse_entity(basenames, "sub"),
      session = parse_entity(basenames, "ses"),
      task = parse_entity(basenames, "task"),
      run = parse_entity(basenames, "run"),
      suffix = parse_suffix(basenames),
      extension = parse_extension(basenames),
      datatype = parse_datatype(all_files),
      stringsAsFactors = FALSE
    )

    # Apply filters
    if (!is.null(suffix)) df <- df[!is.na(df$suffix) & df$suffix == suffix, ]
    if (!is.null(datatype)) df <- df[!is.na(df$datatype) & df$datatype == datatype, ]
    if (!is.null(extension)) df <- df[!is.na(df$extension) & df$extension == extension, ]
    if (!is.null(session)) df <- df[!is.na(df$session) & df$session == session, ]
    if (!is.null(task)) df <- df[!is.na(df$task) & df$task == task, ]
    if (!is.null(run)) df <- df[!is.na(df$run) & df$run == run, ]

    rownames(df) <- NULL
    df
  }

  # Collect derivative outputs
  collect_outputs <- function(suffix = NULL, desc = NULL, ext = NULL, datatype = NULL) {
    fls <- list.files(deriv_root, recursive = TRUE, full.names = TRUE)
    if (!is.null(suffix)) fls <- fls[grepl(paste0("_", suffix), basename(fls))]
    if (!is.null(desc)) fls <- fls[grepl(paste0("desc-", desc), basename(fls))]
    if (!is.null(ext)) fls <- fls[grepl(paste0(ext, "$"), basename(fls))]
    if (!is.null(datatype)) fls <- fls[grepl(paste0(.Platform$file.sep, datatype, .Platform$file.sep), fls)]

    if (length(fls) == 0) return(data.frame())

    # Read and rbind TSV files
    if (!is.null(ext) && ext == ".tsv") {
      dfs <- lapply(fls, function(f) {
        tryCatch(
          utils::read.table(f, header = TRUE, sep = "\t", stringsAsFactors = FALSE),
          error = function(e) NULL
        )
      })
      dfs <- dfs[!vapply(dfs, is.null, logical(1))]
      if (length(dfs) == 0) return(data.frame())
      return(do.call(rbind, dfs))
    }

    # For non-TSV, just return file paths
    data.frame(path = fls, stringsAsFactors = FALSE)
  }

  out_file <- function(sub = NULL, ses = NULL, datatype = NULL,
                       task = NULL, run = NULL, space = NULL, desc = NULL,
                       suffix, ext) {
    stopifnot(!missing(suffix), !missing(ext))

    parts <- c()
    if (!is.null(sub))   parts <- c(parts, paste0("sub-", sub))
    if (!is.null(ses))   parts <- c(parts, paste0("ses-", ses))
    if (!is.null(task))  parts <- c(parts, paste0("task-", task))
    if (!is.null(run))   parts <- c(parts, paste0("run-", run))
    if (!is.null(space)) parts <- c(parts, paste0("space-", space))
    if (!is.null(desc))  parts <- c(parts, paste0("desc-", desc))

    stem <- paste(c(parts, suffix), collapse = "_")

    d <- deriv_root
    if (!is.null(sub)) d <- file.path(d, paste0("sub-", sub))
    if (!is.null(ses)) d <- file.path(d, paste0("ses-", ses))
    if (!is.null(datatype)) d <- file.path(d, datatype)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)

    file.path(d, paste0(stem, ext))
  }

  write_json_file <- function(path, x, pretty = TRUE) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(x, path = path, pretty = pretty, auto_unbox = TRUE, null = "null")
    invisible(path)
  }

  write_tsv_file <- function(path, df) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    utils::write.table(df, file = path, sep = "\t", quote = FALSE, row.names = FALSE)
    invisible(path)
  }

  structure(list(
    bids_dir = bids_dir,
    output_dir = normalizePath(output_dir, mustWork = TRUE),
    deriv_root = deriv_root,
    analysis_level = analysis_level,
    app_name = app_name,
    app_version = app_version,
    n_cpus = n_cpus,
    mem_mb = mem_mb,
    work_dir = work_dir,

    subjects = function() apply_filter(subjects_from_fs(), participant_label),
    sessions = function() apply_filter(sessions_from_fs(), session_label),

    files = files_query,
    collect = collect_outputs,

    out_root = function() deriv_root,
    out_file = out_file,

    write_json = write_json_file,
    write_tsv = write_tsv_file,

    log_info = function(msg) logf("INFO", msg),
    log_warn = function(msg) logf("WARN", msg),
    log_error = function(msg) logf("ERROR", msg)
  ), class = "bidsapp_ctx")
}

#' Print method for bidsapp_ctx
#' @param x A `bidsapp_ctx` object.
#' @param ... Ignored.
#' @export
print.bidsapp_ctx <- function(x, ...) {
  cat(sprintf("<bidsapp_ctx>\n"))
  cat(sprintf("  App:            %s v%s\n", x$app_name, x$app_version))
  cat(sprintf("  BIDS dir:       %s\n", x$bids_dir))
  cat(sprintf("  Output dir:     %s\n", x$output_dir))
  cat(sprintf("  Derivatives:    %s\n", x$deriv_root))
  cat(sprintf("  Analysis level: %s\n", x$analysis_level))
  cat(sprintf("  CPUs: %d | Memory: %s MB\n", x$n_cpus,
              if (is.na(x$mem_mb)) "NA" else as.character(x$mem_mb)))
  subs <- x$subjects()
  cat(sprintf("  Subjects: %d", length(subs)))
  if (length(subs) > 0 && length(subs) <= 5) {
    cat(sprintf(" (%s)", paste(subs, collapse = ", ")))
  }
  cat("\n")
  invisible(x)
}
