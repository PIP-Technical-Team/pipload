#' Load auxiliary data from PIP aux_data folder
#'
#' @param measure Character. Name of the measure to load, e.g., "cpi" or "ppp".
#'   An existing extension is preserved and must match a non-NULL `format`.
#' @param version Version selector. See [pip_read()] for semantics.
#' @param format Character. Format in which the artifact was saved (default "qs2").
#'   `NULL` reads the literal measure path without adding an extension or
#'   searching differently suffixed artifacts.
#' @param verbose Logical. Whether to print loading messages.
#' @param ppp_defaults Logical. If TRUE, filter PPP artifacts using their
#'   `ppp_default_by_year` flag, including explicitly suffixed PPP names.
#'   FALSE retains all rows.
#' @return data.table or object saved as artifact.
#' @export
load_aux_data <- function(
  measure,
  version = NULL,
  format = "qs2",
  verbose = getOption("pipload.verbose", TRUE),
  ppp_defaults = TRUE
) {
  # Defensive checks
  if (missing(measure)) {
    cli::cli_abort(
      "You must provide a measure name, e.g., {.val 'cpi'} or {.val 'ppp'}."
    )
  }

  # Ensure working release is loaded
  pipfun::get_wrk_release(verbose = FALSE)

  # Get PIP folder paths
  pip_folders <- pipfun::get_pip_folders("aux_data", verbose = FALSE)

  if (is.null(pip_folders)) {
    cli::cli_abort(
      "Auxiliary data folder not set in .pipenv. Run setup_working_release() first."
    )
  }

  # Construct full path to the measure artifact
  artifact_dir <- fs::path(pip_folders, measure)
  extension <- fs::path_ext(measure)
  has_extension <- !is.na(extension) && nzchar(extension)
  if (!is.null(format)) {
    if (has_extension && !identical(tolower(extension), tolower(format))) {
      cli::cli_abort("Mismatch between measure extension {.val {extension}} and requested format {.val {format}}.")
    }
    if (!has_extension) {
      artifact_dir <- fs::path_ext_set(artifact_dir, format)
    }
  }

  if (!fs::dir_exists(artifact_dir)) {
    cli::cli_abort("Artifact folder {.path {artifact_dir}} does not exist.")
  }

  if (verbose) {
    cli::cli_alert_info(
      "Loading auxiliary data {.field {measure}} from {.path {artifact_dir}}"
    )
  }

  # Look up alias for this directory
  alias_list <- stamp::st_alias_list()
  alias <- alias_list[alias_list$root == pip_folders, "alias"]

  if (length(alias) == 0) {
    cli::cli_abort(c(
      x = "Auxiliary data folder not initialized in stamp.",
      i = "Run {.code pipfun::setup_working_release()} first and make sure the aux_data folder is set."
    ))
  }

  # Read the artifact using pip_read
  dt <- pip_read(
    id = artifact_dir,
    alias = alias,
    format = format,
    version = version,
    verbose = verbose
  )

  # Optionally filter PPP default years
  logical_measure <- fs::path_ext_remove(fs::path_file(measure))
  if (logical_measure == "ppp" && isTRUE(ppp_defaults)) {
    if (!"ppp_default_by_year" %in% names(dt)) {
      cli::cli_abort("PPP defaults require a {.col ppp_default_by_year} flag.")
    }
    dt <- dt[which(dt[["ppp_default_by_year"]] %in% TRUE), , drop = FALSE]
  }

  dt
}
