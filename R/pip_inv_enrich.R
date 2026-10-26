# Valid metadata fields that can be requested for inventory enrichment.
# Scalars: single-value character fields.
# Vectors: named numeric vectors expanded into wide columns.
.PIP_META_VALID_FIELDS <- c(
  "gd_type", "reporting_level", "ppp_data_level", "cpi_data_level",
  "gdp_data_level", "pce_data_level", "pop_data_level", "aux_data_levels",
  "distribution_type",
  "cpi", "ppp", "pop", "gdp", "pce"
)

# Subset of valid fields that are named numeric vectors requiring expansion.
.PIP_META_VECTOR_FIELDS <- c("cpi", "ppp", "pop", "gdp", "pce")


#' Expand one metadata field value into a named list of inventory columns
#'
#' Internal helper. Converts a single field value from a metadata list into
#' a named list suitable for row-binding into the enrichment data.table.
#'
#' @param field_name Character scalar. One of `.PIP_META_VECTOR_FIELDS` or a
#'   scalar field name.
#' @param value The raw value from the metadata list.
#' @param surveyid_year Numeric scalar. Used for year-stripping of
#'   `pop`/`gdp`/`pce` element names.
#'
#' @return A named list: one element per output column.
#' @noRd
expand_meta_field <- function(field_name, value, surveyid_year) {
  # Scalar fields: single column.
  # Warn if the field unexpectedly holds more than one element — only the
  # first is used; the rest are silently dropped by the pipeline writer.
  if (!field_name %in% .PIP_META_VECTOR_FIELDS) {
    if (length(value) > 1L) {
      cli::cli_warn(
        c(
          "Field {.field {field_name}} has {length(value)} element{?s}; using first only.",
          "i" = "This may indicate an upstream pipeline issue."
        ),
        class = "pip_inv_enrich_scalar_truncated"
      )
    }
    return(setNames(list(value[[1L]]), field_name))
  }

  nm <- names(value)

  # ppp: element names already carry the ppp_ prefix (e.g. ppp_2011_02_02_national)
  if (field_name == "ppp") {
    return(setNames(as.list(value), nm))
  }

  # cpi: prefix element names with cpi_ (e.g. 2005_rural → cpi_2005_rural)
  if (field_name == "cpi") {
    return(setNames(as.list(value), paste0("cpi_", nm)))
  }

  # pop / gdp / pce: year-aware stripping.
  # Element names are like "2022_rural" or "2019_national".
  # Strip the leading YYYY_ only when it matches surveyid_year; otherwise keep
  # the full element name and add a <field>_year column with the mismatched year.
  yr_str <- as.character(surveyid_year)
  out <- list()
  mismatch_years <- character(length(value))
  mismatch_count <- 0L

  for (i in seq_along(value)) {
    elem_name <- nm[[i]]
    elem_year <- sub("^(\\d{4})_.*$", "\\1", elem_name)
    # If sub returned the string unchanged, the YYYY_ prefix is absent — skip.
    if (elem_year == elem_name) {
      cli::cli_warn(
        "Unexpected element name without YYYY_ prefix: {.val {elem_name}}. Skipping.",
        class = "pip_inv_enrich_bad_elem_name"
      )
      next
    }
    area_part <- sub("^\\d{4}_", "", elem_name)

    if (elem_year == yr_str) {
      # Year matches: strip year, prefix with field name
      col_nm <- paste0(field_name, "_", area_part)
    } else {
      # Year differs: keep full element name, prefix with field name
      col_nm <- paste0(field_name, "_", elem_name)
      mismatch_count <- mismatch_count + 1L
      mismatch_years[[mismatch_count]] <- elem_year
    }
    out[[col_nm]] <- value[[i]]
  }

  # Add <field>_year column when at least one element had a mismatched year
  if (mismatch_count > 0L) {
    out[[paste0(field_name, "_year")]] <- paste(
      unique(mismatch_years[seq_len(mismatch_count)]),
      collapse = ","
    )
  }

  return(out)
}


#' Enrich a PIP inventory with fields from per-survey metadata
#'
#' For each `pip_id` in `inv`, loads the corresponding metadata artifact
#' through public stamp catalog and exact-version APIs and expands the requested
#' fields as new columns. Reads artifact payloads, not stamp sidecars. Only fields
#' in the whitelist are accepted; see `fields` below.
#'
#' This function is called automatically by [load_pip_release_inventory()] and
#' [load_pip_master_inventory()] when their `fields` argument is non-empty.
#' By default no enrichment is performed.
#'
#' @param inv A `data.table` containing the PIP inventory. Must have `pip_id`
#'   and `path_metadata` columns. The `path_metadata` column is present in
#'   inventories loaded via [load_pip_release_inventory()] or
#'   [load_pip_master_inventory()]. If it is absent, the function aborts with
#'   an informative error.
#'
#'   If a `version_id_metadata` column is present, the exact versioned artifact
#'   is read through [stamp::st_load_version()]. Rows where
#'   `version_id_metadata` is `NA` have no saved metadata and receive `NA` for
#'   all requested fields.
#'
#' @param fields Character vector of metadata field names to add as columns.
#'   Fields already present as columns in `inv` are skipped with an
#'   informational message (no overwrite). Must be a subset of the following
#'   valid fields:
#'
#'   **Scalar fields** (add one column each):
#'   `"gd_type"`, `"reporting_level"`, `"ppp_data_level"`, `"cpi_data_level"`,
#'   `"gdp_data_level"`, `"pce_data_level"`, `"pop_data_level"`,
#'   `"aux_data_levels"`, `"distribution_type"`
#'
#'   **Vector fields** (expand into multiple wide columns):
#'   - `"cpi"`: columns named `cpi_<YYYY>_<area>` (e.g. `cpi_2005_rural`)
#'   - `"ppp"`: columns use existing names as-is (e.g. `ppp_2011_02_02_national`)
#'   - `"pop"`, `"gdp"`, `"pce"`: columns named `<field>_<area>` when the
#'     embedded year matches `surveyid_year` (e.g. `pop_rural`); when the year
#'     differs, the full element name is kept (`pop_2019_national`) and a
#'     `<field>_year` column is added.
#'
#' @return A `data.table` identical to the input `inv` with the requested
#'   columns appended. The number of rows is unchanged. Vector fields may add many columns (up to one per
#'   unique area and year combination across all surveys); surveys lacking a
#'   particular element receive `NA`.
#'
#' @note
#' When `version_id_metadata` is `NA` for a survey, it means no metadata
#' artifact was saved for it during the pipeline run. This is unexpected and
#' should be investigated; check the pipeline output for that `pip_id` to
#' understand why it was not produced.
#'
#' @details
#' **Pinned reads**: [stamp::st_versions()] checks catalog membership before
#' [stamp::st_load_version()] reads the exact payload, using the longest matching
#' registered alias root. No latest fallback or private storage paths are used.
#' Malformed pins and clean catalog absence warn and yield NA without a payload
#' read. A catalog error/warning or invalid/duplicate matching row is unknown,
#' not clean absence. Failed exact loads are catalog-present but unreadable.
#' If no row is readable and any row is unreadable or unknown, aborts with
#' `pip_inv_enrich_layout_error`; otherwise readable rows are enriched and
#' failures yield NA. Thus a catalogued but physically missing payload can
#' trigger the aggregate error. An empty catalog cannot certify absence of
#' orphaned physical files. Legacy payload recovery remains stamp-owned and
#' does not certify sidecar or execution proof.
#'
#' **No overwrite**: fields found as existing columns in `inv` are skipped
#' with an informational message. To force refresh, remove the columns first.
#'
#' @seealso [load_pip_release_inventory()], [load_pip_master_inventory()]
#' @family inventory
#' @export
#'
#' @examples
#' \dontrun{
#' inv <- load_pip_master_inventory(fields = "reporting_level")
#'
#' # Enrich after loading with a vector field:
#' raw_inv <- load_pip_master_inventory()
#' enriched <- pip_inv_enrich(raw_inv, fields = c("reporting_level", "cpi"))
#' # Results in columns: reporting_level, cpi_2005_rural, cpi_2011_urban, ...
#' }
pip_inv_enrich <- function(inv, fields = character(0)) {
  if (length(fields) == 0L) {
    return(inv)
  }

  # Validate fields against whitelist
  invalid <- setdiff(fields, .PIP_META_VALID_FIELDS)
  if (length(invalid) > 0L) {
    valid_fields <- .PIP_META_VALID_FIELDS
    cli::cli_abort(
      c(
        "Invalid {cli::qty(length(invalid))} field{?s} in {.arg fields}: {.val {invalid}}.",
        "i" = "Valid fields are: {.val {valid_fields}}"
      ),
      class = c("pip_inv_enrich_invalid_field", "piperr")
    )
  }

  # Require path_metadata column
  if (!"path_metadata" %in% names(inv)) {
    cli::cli_abort(
      c(
        "{.arg inv} must have a {.col path_metadata} column.",
        "i" = "Run {.code pipfun::setup_working_release()} and reload the inventory."
      ),
      class = c("pip_inv_enrich_no_path_metadata", "piperr")
    )
  }

  # Skip fields already present as columns in inv
  already_present <- intersect(fields, names(inv))
  if (length(already_present) > 0L) {
    cli::cli_inform(
      c(
        "i" = "Skipping {length(already_present)} field{?s} already present in {.arg inv}: {.val {already_present}}."
      ),
      class = "pip_inv_enrich_skip_existing"
    )
    fields <- setdiff(fields, already_present)
    if (length(fields) == 0L) {
      return(inv)
    }
  }

  if (nrow(inv) == 0L) {
    return(inv)
  }
  has_version_col <- "version_id_metadata" %in% names(inv)
  if (!has_version_col) {
    cli::cli_warn(
      c(
        "Inventory lacks {.col version_id_metadata}; all enrichment fields will be NA.",
        "i" = "Reload via {.code load_pip_release_inventory()} or {.code load_pip_master_inventory()}."
      ),
      class = c("pip_inv_enrich_no_version_col", "pipwrn")
    )
  }

  aliases <- NULL
  alias_roots <- NULL
  unreadable_or_unknown <- logical(nrow(inv))
  metas <- lapply(seq_len(nrow(inv)), function(i) {
    if (!has_version_col) {
      return(NULL)
    }
    pin <- inv$version_id_metadata[i]
    if (is.character(pin) && length(pin) == 1L && is.na(pin)) {
      return(NULL)
    }
    if (!.pipload_exact_pin(pin)) {
      cli::cli_warn(
        "Invalid exact metadata version ID in inventory row {i}; not reading metadata.",
        class = c("pip_inv_enrich_read_error", "pipwrn")
      )
      return(NULL)
    }
    unreadable_or_unknown[[i]] <<- TRUE
    p <- inv$path_metadata[i]
    tryCatch({
      if (!is.character(p) || length(p) != 1L || is.na(p) ||
          !nzchar(trimws(p))) {
        cli::cli_abort("Metadata path must be a nonempty character scalar.")
      }
      alias <- NULL
      if (fs::is_absolute_path(p)) {
        if (is.null(aliases)) {
          aliases <<- stamp::st_alias_list()
          alias_roots <<- sub("/+$", "", as.character(fs::path_norm(aliases$root)))
          if (.Platform$OS.type == "windows") alias_roots <<- tolower(alias_roots)
        }
        path_key <- as.character(fs::path_norm(p))
        if (.Platform$OS.type == "windows") path_key <- tolower(path_key)
        candidates <- which(!is.na(alias_roots) &
          (path_key == alias_roots | startsWith(path_key, paste0(alias_roots, "/"))))
        if (length(candidates)) {
          candidates <- candidates[nchar(alias_roots[candidates]) ==
            max(nchar(alias_roots[candidates]))]
          if (length(unique(aliases$stamp_path[candidates])) != 1L) {
            cli::cli_abort("Metadata path has ambiguous registered catalog roots.")
          }
          alias <- sort(aliases$alias[candidates])[[1L]]
        }
      }
      versions <- tryCatch(stamp::st_versions(p, alias = alias),
        warning = function(w) cli::cli_abort(conditionMessage(w)))
      if (!is.data.frame(versions)) {
        cli::cli_abort("Metadata catalog lookup did not return a table.")
      }
      if (nrow(versions) == 0L) {
        matches <- integer()
      } else {
        required <- c("artifact_id", "version_id", "content_hash", "code_hash",
          "created_at", "size_bytes", "sidecar_format")
        if (!all(required %in% names(versions)) ||
            !is.character(versions$version_id) || anyNA(versions$version_id)) {
          cli::cli_abort("Metadata catalog version records are invalid.")
        }
        matches <- which(versions$version_id == pin)
      }
      if (!length(matches)) {
        unreadable_or_unknown[[i]] <<- FALSE
        cli::cli_warn(
          "No catalog entry for exact metadata version {.val {pin}} in {.path {p}}.",
          class = c("pip_inv_enrich_read_error", "pipwrn")
        )
        return(NULL)
      }
      if (length(matches) != 1L) {
        cli::cli_abort("Metadata catalog contains duplicate matching version records.")
      }
      record <- as.list(versions[matches, ])
      if (!is.character(record$artifact_id) || is.na(record$artifact_id) ||
          !nzchar(record$artifact_id) || !is.character(record$content_hash) ||
          is.na(record$content_hash) || !nzchar(trimws(record$content_hash)) ||
          !is.character(record$code_hash) || !is.character(record$created_at) ||
          is.na(record$created_at) || !nzchar(record$created_at) ||
          !is.numeric(record$size_bytes) || !is.finite(record$size_bytes) ||
          record$size_bytes < 0 || !is.character(record$sidecar_format) ||
          is.na(record$sidecar_format) ||
          !record$sidecar_format %in% c("json", "qs2", "both", "none")) {
        cli::cli_abort("Matching metadata catalog record is invalid.")
      }
      meta <- stamp::st_load_version(p, version_id = pin, alias = alias,
        verbose = FALSE)
      if (!is.list(meta)) cli::cli_abort("Metadata payload must be a list.")
      unreadable_or_unknown[[i]] <<- FALSE
      return(meta)
    }, error = function(e) {
      cli::cli_warn(
        c(
          "!" = "Could not read metadata: {.path {p}}",
          "i" = "{conditionMessage(e)}"
        ),
        class = c("pip_inv_enrich_read_error", "pipwrn")
      )
      NULL
    })
  })

  if (any(unreadable_or_unknown) &&
      !any(vapply(metas, Negate(is.null), logical(1L)))) {
    cli::cli_abort(
      c("x" = "No metadata payload is readable; at least one catalog lookup or exact read failed.",
        "i" = "Check the producer catalog, exact pins and metadata artifacts."),
      class = c("pip_inv_enrich_layout_error", "piperr")
    )
  }

  # For each row, expand requested fields into named list of columns
  field_rows <- lapply(seq_len(nrow(inv)), \(i) {
    meta <- metas[[i]]
    row <- list(.row_id = i, pip_id = inv$pip_id[[i]])

    if (is.null(meta)) {
      # No metadata available: NA for scalar fields only.
      # Vector fields are intentionally omitted so rbindlist(fill=TRUE) fills
      # those rows with NA rather than creating a spurious raw-field-name column
      # that conflicts with the expanded wide columns (e.g. "cpi" vs "cpi_2005_rural").
      for (field in fields) {
        if (!field %in% .PIP_META_VECTOR_FIELDS) {
          row[[field]] <- NA_character_
        }
      }
      return(row)
    }

    yr <- meta$surveyid_year

    # Collect all field expansions then combine once to avoid O(n²) list copies.
    extra <- lapply(fields, \(field) {
      val <- meta[[field]]
      if (is.null(val)) {
        # Field absent from this survey's metadata.
        # For scalar fields: emit a named NA so the column appears in every row.
        # For vector fields: omit entirely — rbindlist(fill=TRUE) will fill the
        # expanded wide columns (cpi_YYYY_area etc.) with NA automatically.
        # Emitting list(cpi = NA) here would create a spurious raw 'cpi' column
        # that conflicts with the expanded columns from other rows.
        if (field %in% .PIP_META_VECTOR_FIELDS) {
          return(list())
        }
        setNames(list(NA_character_), field)
      } else {
        expand_meta_field(field, val, yr)
      }
    })
    return(c(row, do.call(c, extra)))
  })

  field_dt <- data.table::rbindlist(field_rows, fill = TRUE)

  # Warn about pip_ids where no metadata could be loaded (all new cols are NA)
  enriched_cols <- setdiff(names(field_dt), c("pip_id", ".row_id"))
  if (length(enriched_cols) > 0L) {
    failed <- field_dt[
      rowSums(!is.na(field_dt[, enriched_cols, with = FALSE])) == 0L,
      pip_id
    ]
    if (length(failed) > 0L) {
      cli::cli_warn(
        c(
          "{length(failed)} pip_id{?s} returned NA for all enrichment fields.",
          "i" = "IDs: {.val {utils::head(failed, 5L)}}",
          "i" = paste0(
            "A missing {.col version_id_metadata} means no metadata was saved ",
            "for this survey. Check the pipeline output to investigate."
          )
        ),
        class = c("pip_inv_enrich_missing_meta", "pipwrn")
      )
    }
  }

  # field_rows has exactly the input row order; no key or temporary input
  # column is needed, even when pip_id repeats or the caller owns .row_id.
  result <- data.table::copy(inv)
  for (column in setdiff(enriched_cols, names(inv))) {
    data.table::set(result, j = column, value = field_dt[[column]])
  }
  return(result)
}
