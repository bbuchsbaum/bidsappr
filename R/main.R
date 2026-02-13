#' Run a BIDS App
#'
#' The main runtime engine for BIDS Apps built with bidsappr. Loads an app
#' (from an installed R package or a directory), derives CLI options from
#' function signatures, parses command-line arguments, builds a context object,
#' writes derivatives metadata, and dispatches to the appropriate analysis
#' function.
#'
#' @param app_pkg Name of an installed R package that exports `participant()`
#'   and optionally `group()`. Mutually exclusive with `app_dir`.
#' @param app_dir Path to a directory containing an `app.R` file that defines
#'   `participant()` and optionally `group()`. Mutually exclusive with
#'   `app_pkg`.
#' @param argv Character vector of command-line arguments. Defaults to
#'   [commandArgs()] with `trailingOnly = TRUE`.
#' @return An integer exit code: 0 for success, non-zero for errors.
#'   See [EXIT_SUCCESS] for the full set of exit codes.
#' @export
main <- function(app_pkg = NULL, app_dir = NULL,
                 argv = commandArgs(trailingOnly = TRUE)) {

  # -- Validate inputs -------------------------------------------------------
  if (is.null(app_pkg) && is.null(app_dir)) {
    return(bidsapp_exit(EXIT_USAGE_ERROR,
                        "Must specify either app_pkg or app_dir."))
  }
  if (!is.null(app_pkg) && !is.null(app_dir)) {
    return(bidsapp_exit(EXIT_USAGE_ERROR,
                        "Specify only one of app_pkg or app_dir."))
  }

  # -- Resolve app identity ---------------------------------------------------
  if (!is.null(app_pkg)) {
    app_name <- app_pkg
    app_ver <- tryCatch(
      as.character(utils::packageVersion(app_pkg)),
      error = function(e) "0.0.0"
    )
  } else {
    app_name <- basename(normalizePath(app_dir, mustWork = FALSE))
    app_ver <- "0.0.0"
  }

  # -- Fast path: --version (no app load needed) ------------------------------
  if ("--version" %in% argv) {
    cat(sprintf("%s %s\n", app_name, app_ver))
    return(EXIT_SUCCESS)
  }

  # -- Load app functions -----------------------------------------------------
  load_result <- tryCatch(
    if (!is.null(app_pkg)) load_app_pkg(app_pkg) else load_app_dir(app_dir),
    error = function(e) list(error = conditionMessage(e))
  )

  if (!is.null(load_result$error)) {
    if (any(argv %in% c("-h", "--help"))) {
      cat(help_text_basic(app_name), sep = "\n")
      return(EXIT_SUCCESS)
    }
    return(bidsapp_exit(EXIT_APP_ERROR, load_result$error))
  }

  participant_fun <- load_result$participant
  group_fun      <- load_result$group

  # -- Fast path: --help (needs app loaded for signature-derived options) -----
  if (any(argv %in% c("-h", "--help"))) {
    cat(help_text(app_name, app_ver, participant_fun, group_fun), sep = "\n")
    return(EXIT_SUCCESS)
  }

  # -- Parse base positional / flag-form args ---------------------------------
  base <- parse_base_args(argv)
  if (is.null(base)) {
    return(bidsapp_exit(EXIT_USAGE_ERROR, "Usage error. Run with --help."))
  }

  analysis_level <- normalize_analysis_level(base$analysis_level)
  if (is.na(analysis_level)) {
    return(bidsapp_exit(EXIT_USAGE_ERROR,
      sprintf("Unknown analysis level: %s", base$analysis_level)))
  }

  # -- Select dispatch function -----------------------------------------------
  if (analysis_level == "group") {
    if (is.null(group_fun)) {
      return(bidsapp_exit(EXIT_UNSUPPORTED_LEVEL,
        "Group-level analysis not supported by this app."))
    }
    dispatch_fun <- group_fun
  } else {
    dispatch_fun <- participant_fun
  }

  # -- Build combined option spec (global + function-derived) -----------------
  g_spec    <- global_arg_spec()
  user_spec <- fun_to_arg_spec(dispatch_fun)

  collision_err <- tryCatch(
    { check_param_collisions(g_spec, user_spec); NULL },
    error = function(e) conditionMessage(e)
  )
  if (!is.null(collision_err)) {
    return(bidsapp_exit(EXIT_USAGE_ERROR, collision_err))
  }

  spec <- c(g_spec, user_spec)

  # -- Parse remaining options ------------------------------------------------
  parsed <- parse_options(base$rest, spec)
  if (!parsed$ok) return(bidsapp_exit(EXIT_USAGE_ERROR, parsed$error))

  # -- Build context ----------------------------------------------------------
  ctx <- tryCatch(
    ctx_new(
      bids_dir         = base$bids_dir,
      output_dir       = base$output_dir,
      analysis_level   = analysis_level,
      app_name         = app_name,
      app_version      = app_ver,
      participant_label = parsed$globals$participant_label,
      session_label    = parsed$globals$session_label,
      n_cpus           = parsed$globals$n_cpus %||% 1L,
      mem_mb           = parsed$globals$mem_mb %||% NA_integer_,
      work_dir         = parsed$globals$work_dir %||% tempdir(),
      verbose          = parsed$globals$verbose %||% TRUE
    ),
    error = function(e) {
      structure(list(message = conditionMessage(e)), class = "ctx_error")
    }
  )

  if (inherits(ctx, "ctx_error")) {
    return(bidsapp_exit(EXIT_APP_ERROR,
      paste("Failed to create context:", ctx$message)))
  }

  # -- Write derivatives metadata ---------------------------------------------
  meta <- default_meta(app_name)
  app_meta_list <- if (!is.null(app_pkg)) {
    get_app_meta(app_pkg)
  } else {
    get_app_meta_env(load_result$env)
  }
  meta <- merge_meta(meta, app_meta_list)
  write_derivative_description(ctx, meta)

  # -- Validation (unless skipped) --------------------------------------------
  if (!isTRUE(parsed$globals$skip_bids_validator)) {
    v <- validate_minimal_bids(ctx)
    if (!v$ok) return(bidsapp_exit(EXIT_VALIDATION_ERROR, v$error))
  }

  # -- Dispatch ---------------------------------------------------------------
  tryCatch(
    {
      do.call(dispatch_fun, c(list(ctx = ctx), parsed$user_params))
      EXIT_SUCCESS
    },
    error = function(e) {
      cat(conditionMessage(e), "\n", file = stderr())
      EXIT_APP_ERROR
    }
  )
}


# -- App loading helpers -----------------------------------------------------

#' Load app functions from an installed R package
#' @param app_pkg Package name.
#' @return A list with `participant`, `group` (or NULL), and `env`.
#' @noRd
load_app_pkg <- function(app_pkg) {
  suppressPackageStartupMessages(
    library(app_pkg, character.only = TRUE)
  )

  ns <- asNamespace(app_pkg)

  participant <- if (exists("participant", ns, inherits = FALSE)) {
    get("participant", ns, inherits = FALSE)
  } else {
    stop(sprintf("Package '%s' does not define a participant() function.",
                 app_pkg))
  }

  group <- if (exists("group", ns, inherits = FALSE)) {
    get("group", ns, inherits = FALSE)
  } else {
    NULL
  }

  list(participant = participant, group = group, env = ns)
}

#' Load app functions from a directory containing app.R
#' @param app_dir Path to the app directory.
#' @return A list with `participant`, `group` (or NULL), and `env`.
#' @noRd
load_app_dir <- function(app_dir) {
  app_dir <- normalizePath(app_dir, mustWork = TRUE)
  app_file <- file.path(app_dir, "app.R")

  if (!file.exists(app_file)) {
    stop(sprintf("No app.R found in '%s'.", app_dir))
  }

  env <- new.env(parent = globalenv())
  source(app_file, local = env)

  if (!exists("participant", env, inherits = FALSE)) {
    stop(sprintf("app.R in '%s' does not define a participant() function.",
                 app_dir))
  }

  participant <- get("participant", env, inherits = FALSE)
  group <- if (exists("group", env, inherits = FALSE)) {
    get("group", env, inherits = FALSE)
  } else {
    NULL
  }

  list(participant = participant, group = group, env = env)
}


# -- Help text generation ----------------------------------------------------

#' Generate full help text for a loaded BIDS App
#' @noRd
help_text <- function(app_name, app_ver, participant_fun, group_fun) {
  lines <- c(
    sprintf("%s v%s", app_name, app_ver),
    "",
    "Usage:",
    sprintf("  %s <bids_dir> <output_dir> <analysis_level> [options]", app_name),
    "",
    "Positional arguments:",
    "  bids_dir              Path to the input BIDS dataset.",
    "  output_dir            Path to the output directory.",
    "  analysis_level        Level of analysis: 'participant' or 'group'.",
    "",
    "Standard BIDS App options:",
    "  --participant_label <labels>  Comma-separated participant labels.",
    "  --session_label <labels>      Comma-separated session labels.",
    "  --skip_bids_validator         Skip BIDS validation.",
    "  --n_cpus <int>                Number of CPUs (default: 1).",
    "  --mem_mb <int>                Memory in MB.",
    "  --work_dir <path>             Working directory for temp files.",
    "  --verbose / --no-verbose      Toggle verbose logging (default: on).",
    "  --version                     Show version and exit.",
    "  -h, --help                    Show this help and exit."
  )

  p_spec <- fun_to_arg_spec(participant_fun)
  if (length(p_spec) > 0) {
    lines <- c(lines, "", "Participant-level options:")
    lines <- c(lines, format_spec_help(p_spec))
  }

  if (!is.null(group_fun)) {
    g_spec <- fun_to_arg_spec(group_fun)
    if (length(g_spec) > 0) {
      lines <- c(lines, "", "Group-level options:")
      lines <- c(lines, format_spec_help(g_spec))
    }
  }

  paste(lines, collapse = "\n")
}

#' Generate basic help text when app loading fails
#' @noRd
help_text_basic <- function(app_name) {
  paste(c(
    app_name,
    "",
    "Usage:",
    sprintf("  %s <bids_dir> <output_dir> <analysis_level> [options]", app_name),
    "",
    "(Could not load app to show full options.)",
    "",
    "Standard options: --help, --version, --participant_label, --skip_bids_validator"
  ), collapse = "\n")
}

#' Format option specs as help text lines
#' @noRd
format_spec_help <- function(spec) {
  lines <- character()
  for (s in spec) {
    flag <- sprintf("  --%s", gsub("_", "-", s$cli))

    if (s$type == "bool") {
      desc <- sprintf("(default: %s)", if (isTRUE(s$default)) "on" else "off")
    } else if (s$type == "choice") {
      desc <- sprintf("{%s} (default: %s)",
                      paste(s$choices, collapse = ", "), s$default)
    } else if (isTRUE(s$required)) {
      desc <- "(required)"
    } else if (!is.null(s$default) && !anyNA(s$default)) {
      desc <- sprintf("(default: %s)", s$default)
    } else {
      desc <- ""
    }

    pad <- max(1, 32 - nchar(flag))
    lines <- c(lines, paste0(flag, strrep(" ", pad), desc))
  }
  lines
}
