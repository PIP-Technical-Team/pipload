#' Reopen a saved TEST release
#'
#' @param release Full TEST release ID in `YYYYMMDD_YYYY_XX_XX_TEST` form.
#' @param root Existing canonical absolute TEST root, with forward slashes.
#'   Must match the `pipload.test_release_root` option, even when supplied
#'   explicitly.
#' @return The saved list (`schema`, `release`, `members`) plus `values`, a
#'   list with the same names and order as `members`.
#' @details Reads `test-releases/<release>/members.rds` under `root`. Each
#'   member records a root-relative Stamp artifact path (with extension), an
#'   exact version ID, a saved byte checksum, and the names of its parents in
#'   the list. Missing versions are errors. The reader neither calculates nor
#'   writes files. Use only trusted records and stores prepared by the writer.
#' @examples
#' \dontrun{
#' # With the TEST root configured and this release already saved:
#' pip_read_test_release("20261201_2021_01_02_TEST")
#' }
#' @export
pip_read_test_release <- function(
  release,
  root = getOption("pipload.test_release_root")
) {
  if (!.pipload_snapshot_supported()) {
    cli::cli_abort("TEST release reads require Stamp with scoped snapshot checksum support.")
  }
  if (!.pipload_test_string(release) ||
      !grepl("^[0-9]{8}_[0-9]{4}_[0-9]{2}_[0-9]{2}_TEST\\z", release,
        perl = TRUE)) {
    cli::cli_abort("Supply a full TEST release ID: YYYYMMDD_YYYY_XX_XX_TEST.")
  }

  configured <- getOption("pipload.test_release_root")
  if (!.pipload_test_string(configured) || !.pipload_test_string(root) ||
      !identical(as.character(root), as.character(configured))) {
    cli::cli_abort(c(
      "TEST release {.val {release}} requires the configured TEST root.",
      i = "Set {.code options(pipload.test_release_root = path)}."
    ))
  }
  root <- as.character(root)
  if (!fs::is_absolute_path(root) || startsWith(root, "~") ||
      grepl("^(?:/+|[A-Za-z]:/?|//[^/]+/[^/]+/?)$", root, perl = TRUE) ||
      !.pipload_test_physical(root, directory = TRUE)) {
    cli::cli_abort(paste0(
      "TEST release {.val {release}} requires a canonical absolute TEST root ",
      "that is not a filesystem root."
    ))
  }

  record_path <- file.path(root, "test-releases", release, "members.rds")
  if (!.pipload_test_physical(record_path)) {
    cli::cli_abort("Missing or unsafe members.rds for TEST release {.val {release}}.")
  }
  record <- tryCatch(readRDS(record_path), error = function(error) {
    cli::cli_abort("Cannot read members.rds for TEST release {.val {release}}.",
      parent = error)
  })
  .pipload_validate_test_release(record, release)
  members <- record$members
  ids <- names(members)
  old_scope <- options(stamp.execution_input_root = root)
  on.exit(options(old_scope), add = TRUE)
  record$values <- lapply(ids, function(id) {
    path <- members[[id]]$path
    version <- members[[id]]$version_id
    snapshot <- file.path(root, path, "versions", version)
    if (!.pipload_test_physical(snapshot, directory = TRUE) ||
        !.pipload_test_physical(file.path(snapshot, "artifact"))) {
      cli::cli_abort(paste0(
        "Missing or unsafe version {.val {version}} of member {.val {id}} ",
        "in TEST release {.val {release}}."
      ))
    }
    for (name in c("sidecar.json", "sidecar.qs2")) {
      if (!.pipload_test_physical(file.path(snapshot, name), optional = TRUE)) {
        cli::cli_abort(paste0(
          "Unsafe sidecar for version {.val {version}} of member {.val {id}} ",
          "in TEST release {.val {release}}."
        ))
      }
    }
    tryCatch(
      stamp::st_load_version(path, version, verbose = FALSE,
        snapshot_file_hash = members[[id]]$file_hash, snapshot_root = root),
      error = function(error) {
        cli::cli_abort(paste0(
          "Cannot read version {.val {version}} of member {.val {id}} ",
          "in TEST release {.val {release}}."
        ), parent = error)
      }
    )
  })
  names(record$values) <- ids
  return(record)
}

.pipload_snapshot_supported <- function() {
  all(c("snapshot_file_hash", "snapshot_root") %in%
        names(formals(stamp::st_load_version)))
}

.pipload_validate_test_release <- function(record, release) {
  if (!.pipload_test_fields(record, c("schema", "release", "members")) ||
      !identical(record$schema, 1L) || !identical(record$release, release)) {
    cli::cli_abort("Invalid members.rds record for TEST release {.val {release}}.")
  }
  members <- record$members
  ids <- names(members)
  if (!is.list(members) || is.object(members) || !length(members) ||
      is.null(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids)) {
    cli::cli_abort("TEST release {.val {release}} needs unique named members.")
  }

  for (id in ids) {
    member <- members[[id]]
    if (!.pipload_test_fields(member, c("path", "version_id", "parents", "file_hash"))) {
      cli::cli_abort("Invalid member {.val {id}} in TEST release {.val {release}}.")
    }
    path <- member$path
    if (!.pipload_test_relative(path) || !fs::path_ext(path) %in% c("rds", "qs2")) {
      cli::cli_abort(paste0(
        "Member {.val {id}} in TEST release {.val {release}} needs a ",
        "root-relative artifact path with an rds or qs2 extension."
      ))
    }
    version <- member$version_id
    if (!.pipload_test_string(version) ||
        !grepl("^[0-9a-f]{16}(-[0-9]{10})?\\z", version, perl = TRUE)) {
      cli::cli_abort(paste0(
        "Member {.val {id}} in TEST release {.val {release}} needs an ",
        "exact version ID."
      ))
    }
    if (!.pipload_test_string(member$file_hash) ||
        !grepl("^[0-9a-f]{16}\\z", member$file_hash, perl = TRUE)) {
      cli::cli_abort("Invalid saved checksum for member {.val {id}} in TEST release {.val {release}}.")
    }
    parents <- member$parents
    if (!is.vector(parents, mode = "character") || anyNA(parents) ||
        anyDuplicated(parents) || id %in% parents) {
      cli::cli_abort("Invalid parents for member {.val {id}} in TEST release {.val {release}}.")
    }
    missing <- setdiff(parents, ids)
    if (length(missing)) {
      cli::cli_abort(paste0(
        "Unknown parent reference {.val {missing}} for member {.val {id}} ",
        "in TEST release {.val {release}} at version {.val {version}}."
      ))
    }
  }
  pending <- members
  ready <- character()
  while (length(pending)) {
    leaves <- vapply(pending, function(x) all(x$parents %in% ready), logical(1L))
    if (!any(leaves)) cli::cli_abort("Cyclic members in TEST release {.val {release}}.")
    ready <- c(ready, names(pending)[leaves])
    pending <- pending[!leaves]
  }

  return(invisible(TRUE))
}

.pipload_test_string <- function(value) {
  is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)
}

.pipload_test_fields <- function(value, fields) {
  is.list(value) && !is.object(value) && length(value) == length(fields) &&
    setequal(names(value), fields)
}

.pipload_test_relative <- function(path) {
  if (!.pipload_test_string(path) || startsWith(path, "~") ||
      grepl("[[:cntrl:]\\\\:<>\"|?*]|//|^/|/\\z", path, perl = TRUE)) {
    return(FALSE)
  }
  parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
  # Windows can trim terminal dots/spaces and map device names to non-files.
  devices <- "^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])(\\.|$)"
  return(!any(grepl("[. ]\\z", parts, perl = TRUE)) &&
    !any(grepl(devices, parts, ignore.case = TRUE)))
}

# Require the exact physical path, not a link to another member or store.
.pipload_test_physical <- function(path, directory = FALSE, optional = FALSE) {
  if (isTRUE(fs::is_link(path))) {
    return(FALSE)
  }
  if (optional && !file.exists(path)) {
    return(TRUE)
  }
  exists <- if (directory) dir.exists(path) else fs::is_file(path)
  if (!isTRUE(exists)) {
    return(FALSE)
  }
  resolved <- tryCatch(as.character(fs::path_real(path)), error = function(e) NA_character_)
  return(identical(resolved, path))
}
