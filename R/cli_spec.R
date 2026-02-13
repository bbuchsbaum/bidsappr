#' Check if a formal parameter name has no default value in a formals list
#' @param nm parameter name
#' @param fmls formals list
#' @noRd
is_missing_formal <- function(nm, fmls) {
  identical(fmls[[nm]], quote(expr=))
}

#' Safely evaluate a default expression
#' @description Allow only safe defaults: NULL, atomic, c("a","b"), c(1,2)
#' @noRd
safe_default <- function(expr) {
  if (is.null(expr)) return(NULL)
  if (is.atomic(expr)) return(expr)
  if (is.call(expr) && identical(expr[[1]], as.name("c"))) {
    vals <- lapply(as.list(expr)[-1], function(e) if (is.atomic(e)) e else NA)
    vals <- unlist(vals, use.names = FALSE)
    if (any(is.na(vals))) return(NULL)
    return(vals)
  }
  NULL
}

#' Infer CLI type from an R default value
#' @noRd
infer_type <- function(def) {
  if (is.logical(def) && length(def) == 1) return("bool")
  if (is.numeric(def) && length(def) == 1) return(if (is.integer(def)) "int" else "double")
  if (is.character(def) && length(def) == 1) return("string")
  if (is.character(def) && length(def) > 1) return("choice")
  if (is.numeric(def) && length(def) > 1) return("double_vec")
  "string"
}

#' Derive CLI option specs from function formals
#' @description Introspects a function's parameters (excluding ctx and ...) and
#'   generates a list of option spec lists for CLI parsing.
#' @param fun A function to introspect.
#' @return A list of option spec lists, each with name, cli, type, default, and
#'   optionally choices and required fields.
#' @noRd
fun_to_arg_spec <- function(fun) {
  fmls <- formals(fun)
  nms <- names(fmls)

  drop <- nms %in% c("ctx", "...")
  fmls <- fmls[!drop]
  nms <- names(fmls)

  out <- list()

  for (nm in nms) {
    required <- is_missing_formal(nm, fmls)

    if (required) {
      out[[length(out) + 1]] <- list(
        name = nm, cli = nm,
        type = "string",
        default = NULL,
        required = TRUE
      )
      next
    }

    expr <- fmls[[nm]]
    def <- safe_default(expr)

    if (is.null(def)) {
      out[[length(out) + 1]] <- list(
        name = nm, cli = nm, type = "string", default = NULL, required = FALSE
      )
      next
    }

    type <- infer_type(def)

    if (type == "choice") {
      out[[length(out) + 1]] <- list(
        name = nm, cli = nm,
        type = "choice",
        default = def[[1]],
        choices = def
      )
    } else {
      out[[length(out) + 1]] <- list(
        name = nm, cli = nm,
        type = type,
        default = def,
        required = FALSE
      )
    }
  }

  out
}

#' Return the standard global argument specs
#' @noRd
global_arg_spec <- function() {
  list(
    list(name = "participant_label", cli = "participant_label", type = "string_vec", default = NULL),
    list(name = "session_label", cli = "session_label", type = "string_vec", default = NULL),
    list(name = "skip_bids_validator", cli = "skip_bids_validator", type = "bool", default = FALSE),
    list(name = "n_cpus", cli = "n_cpus", type = "int", default = 1L),
    list(name = "mem_mb", cli = "mem_mb", type = "int", default = NA_integer_),
    list(name = "work_dir", cli = "work_dir", type = "string", default = tempdir()),
    list(name = "verbose", cli = "verbose", type = "bool", default = TRUE)
  )
}
