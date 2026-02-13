#' Canonicalize a CLI key to snake_case
#' @param k A string (e.g., "smooth-fwhm").
#' @return snake_case version (e.g., "smooth_fwhm").
#' @noRd
canon_key <- function(k) gsub("-", "_", k)

#' Coerce a string value to the appropriate R type
#' @param type Type string: "bool", "int", "double", "string", "choice", "string_vec", "double_vec".
#' @param value String value to coerce.
#' @param choices Character vector of valid choices (for type "choice").
#' @return The coerced value.
#' @noRd
coerce_value <- function(type, value, choices = NULL) {
  if (type == "bool") {
    if (is.logical(value)) return(value)
    v <- tolower(as.character(value))
    if (v %in% c("true", "t", "1", "yes", "y")) return(TRUE)
    if (v %in% c("false", "f", "0", "no", "n")) return(FALSE)
    return(TRUE) # bare flag
  }

  if (type == "int") return(as.integer(value))
  if (type == "double") return(as.numeric(value))
  if (type == "string") return(as.character(value))

  if (type == "choice") {
    v <- as.character(value)
    if (!is.null(choices) && !(v %in% choices)) {
      stop(sprintf("Value '%s' not in choices: %s", v, paste(choices, collapse = ", ")))
    }
    return(v)
  }

  if (type %in% c("string_vec", "double_vec")) {
    parts <- unlist(strsplit(as.character(value), ","), use.names = FALSE)
    parts <- parts[parts != ""]
    if (type == "double_vec") return(as.numeric(parts))
    return(parts)
  }

  as.character(value)
}

#' Check for parameter name collisions between global and user specs
#' @param global_spec Global argument spec list.
#' @param user_spec User (function-derived) argument spec list.
#' @return NULL if no collisions; stops with error otherwise.
#' @noRd
check_param_collisions <- function(global_spec, user_spec) {
  global_names <- vapply(global_spec, `[[`, character(1), "name")
  user_names <- vapply(user_spec, `[[`, character(1), "name")
  collisions <- intersect(global_names, user_names)
  if (length(collisions) > 0) {
    stop(sprintf(
      "App parameter(s) collide with global arguments: %s",
      paste(collisions, collapse = ", ")
    ))
  }
  invisible(NULL)
}

#' Parse CLI options against a combined spec
#'
#' @param argv Character vector of remaining arguments (after base args extracted).
#' @param spec Combined list of option specs (global + function-derived).
#' @return A list with `ok` (logical), and either `globals` + `user_params`, or `error`.
#' @noRd
parse_options <- function(argv, spec) {
  # Index spec by canonical CLI name
  by_cli <- list()
  for (s in spec) {
    by_cli[[canon_key(s$cli)]] <- s
    by_cli[[canon_key(gsub("_", "-", s$cli))]] <- s
  }

  # Initialize with defaults
  out <- list()
  for (s in spec) out[[s$name]] <- s$default

  global_names <- c("participant_label", "session_label", "skip_bids_validator",
                    "n_cpus", "mem_mb", "work_dir", "verbose")

  i <- 1
  while (i <= length(argv)) {
    a <- argv[[i]]

    if (!startsWith(a, "-")) {
      return(list(ok = FALSE, error = paste("Unexpected positional arg:", a)))
    }

    # --no-flag
    if (startsWith(a, "--no-")) {
      key <- canon_key(sub("^--no-", "", a))
      s <- by_cli[[key]]
      if (is.null(s) || s$type != "bool") {
        return(list(ok = FALSE, error = paste("Unknown flag:", a)))
      }
      out[[s$name]] <- FALSE
      i <- i + 1
      next
    }

    # --key=value
    if (startsWith(a, "--") && grepl("=", a, fixed = TRUE)) {
      key <- canon_key(sub("^--", "", sub("=.*$", "", a)))
      val <- sub("^[^=]+=", "", a)
      s <- by_cli[[key]]
      if (is.null(s)) return(list(ok = FALSE, error = paste("Unknown option:", key)))
      out[[s$name]] <- tryCatch(
        coerce_value(s$type, val, s$choices %||% NULL),
        error = function(e) return(NULL)
      )
      if (is.null(out[[s$name]]) && !is.null(s$default)) {
        return(list(ok = FALSE, error = conditionMessage(
          tryCatch(coerce_value(s$type, val, s$choices %||% NULL), error = identity)
        )))
      }
      i <- i + 1
      next
    }

    # --key [value?]
    if (startsWith(a, "--")) {
      key <- canon_key(sub("^--", "", a))
      s <- by_cli[[key]]
      if (is.null(s)) return(list(ok = FALSE, error = paste("Unknown option:", a)))

      if (s$type == "bool") {
        out[[s$name]] <- TRUE
        i <- i + 1
        next
      }

      if (i == length(argv)) {
        return(list(ok = FALSE, error = paste("Missing value for:", a)))
      }
      val <- argv[[i + 1]]
      out[[s$name]] <- tryCatch(
        coerce_value(s$type, val, s$choices %||% NULL),
        error = function(e) {
          NULL
        }
      )
      if (is.null(out[[s$name]])) {
        err <- tryCatch(coerce_value(s$type, val, s$choices %||% NULL), error = identity)
        return(list(ok = FALSE, error = conditionMessage(err)))
      }
      i <- i + 2
      next
    }

    return(list(ok = FALSE, error = paste("Unknown argument:", a)))
  }

  # Check required parameters
  for (s in spec) {
    if (isTRUE(s$required) && is.null(out[[s$name]])) {
      return(list(ok = FALSE, error = sprintf("Required parameter missing: --%s", s$cli)))
    }
  }

  # Split globals vs user params
  globals <- out[names(out) %in% global_names]
  user_params <- out[!names(out) %in% global_names]

  list(ok = TRUE, globals = globals, user_params = user_params)
}
