library(testthat)
library(stamp)
library(data.table)
library(withr)
library(fs)

# These fixtures are preserved: stamp has no public alias-removal API.
m2_stores <- Sys.getenv("PIPLOAD_TEST_STORE_ROOT",
  unset = file.path(tempdir(), "pipload-m2-stores"))

m2_guard <- function(path, root = m2_stores) {
  stopifnot(length(path) == 1L, !is.na(path), fs::is_absolute_path(path))
  parts <- strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1L]]
  stopifnot(!any(parts %in% c(".", "..")))
  cursor <- path
  repeat {
    target <- Sys.readlink(cursor)
    if (isTRUE(fs::is_link(cursor)) ||
        (length(target) == 1L && !is.na(target) && nzchar(target))) {
      stop("Linked or junction fixture ancestry is forbidden")
    }
    parent <- dirname(cursor)
    if (identical(parent, cursor)) break
    cursor <- parent
  }
  resolved <- as.character(fs::path_real(path))
  approved <- as.character(fs::path_real(root))
  if (.Platform$OS.type == "windows") {
    stopifnot(startsWith(tolower(resolved), paste0(tolower(approved), "/")))
  } else {
    stopifnot(startsWith(resolved, paste0(approved, "/")))
  }
  return(resolved)
}

if (!dir.exists(m2_stores)) {
  if (!identical(m2_stores, file.path(tempdir(), "pipload-m2-stores"))) {
    stop("PIPLOAD_TEST_STORE_ROOT must name an existing isolated directory")
  }
  m2_guard(tempdir(), dirname(tempdir()))
  stopifnot(dir.create(m2_stores))
}
m2_guard(m2_stores, dirname(m2_stores))

m2_fixture <- function(envir = parent.frame(), meta_format = "both") {
  old <- stamp::st_opts(.get = TRUE)
  withr::defer(do.call(stamp::st_opts, old), envir = envir)
  stamp::st_opts(versioning = "content", retain_versions = Inf,
    default_format = "qs2", meta_format = meta_format,
    warn_missing_pk_on_load = FALSE, require_pk_on_load = FALSE)
  # Check the existing parent before creating a uniquely owned child.
  m2_guard(m2_stores, dirname(m2_stores))
  root <- tempfile(paste0("phase1-", Sys.getpid(), "-"), tmpdir = m2_stores)
  stopifnot(!file.exists(root), dir.create(root))
  root <- m2_guard(root)
  alias <- paste0("pipload-m2-", basename(root))
  stamp::st_init(root = root, alias = alias, verbose = FALSE)
  return(list(root = root, alias = alias))
}

m2_schema <- function() {
  list(unit = list(type = "character", shape = "scalar", required = TRUE,
    nullable = FALSE, allow_na = FALSE))
}

m2_request <- function(path, format, parents = list(), unit = "fixture") {
  descriptor <- list(hash = strrep("a", 64L), algorithm = "sha256",
    schema = "1")
  list(schema = 1L, path = path, root = !length(parents), parents = parents,
    required_components = c("calculation", "helper"),
    components = list(calculation = descriptor, helper = descriptor),
    semantic_schema = m2_schema(), semantic = list(unit = unit),
    format = format)
}

m2_decode <- function(text) {
  stopifnot(is.character(text), length(text) == 1L, !is.na(text),
    nzchar(text), nchar(text) %% 2L == 0L, grepl("^[0-9a-f]+$", text))
  starts <- seq.int(1L, nchar(text), by = 2L)
  unserialize(as.raw(strtoi(substring(text, starts, starts + 1L), 16L)))
}

m2_capture <- function(saved, path, fixture) {
  stopifnot(is.character(saved$version_id), length(saved$version_id) == 1L,
    !is.na(saved$version_id), nzchar(saved$version_id))
  info <- stamp::st_info(path, alias = fixture$alias)
  stopifnot(identical(info$catalog$latest_version_id, saved$version_id))
  directory <- m2_guard(info$snapshot_dir, fixture$root)
  return(list(directory = directory, pin = saved$version_id))
}

m2_expect_table <- function(actual, expected) {
  expect_true(is.data.frame(actual))
  expect_identical(names(actual), names(expected))
  expect_identical(nrow(actual), nrow(expected))
  for (name in names(expected)) expect_identical(actual[[name]], expected[[name]])
}

test_that("metadata-only is appended without changing existing formals", {
  expected <- formals(function(id, format = "qs2", version = NULL,
    alias = NULL, verbose = getOption("pipload.verbose"),
    metadata_only = FALSE) NULL)
  expect_identical(formals(pip_read), expected)
  expected_write <- formals(function(x, id, format = "qs2", metadata = list(),
    code = NULL, alias = NULL, pk = NULL,
    verbose = getOption("pipload.verbose"), ...) NULL)
  expect_identical(formals(pip_write), expected_write)
})

test_that("pip_write forwards modern root and child proof and real save results", {
  fixture <- m2_fixture()
  payload <- data.frame(id = 1:2, value = c(10L, 20L))
  for (format in c("fst", "qs2")) {
    path <- paste0("root.", format)
    request <- m2_request(path, format)
    args <- list(x = payload, id = path, format = format,
      metadata = list(unit = "fixture"), alias = fixture$alias, pk = "id",
      verbose = FALSE, request = request, semantic_schema = m2_schema(),
      parents = list())
    first <- withVisible(do.call(pip_write, args))
    captured <- m2_capture(first$value, path, fixture)
    expect_false(first$visible)
    expect_named(first$value, c("path", "metadata", "version_id"))
    metadata <- stamp::st_read_sidecar(path, fixture$alias, captured$pin)
    expect_identical(first$value$metadata$execution, metadata$execution)
    expect_identical(metadata$attrs$stamp,
      list(protocol = "stamp-sidecar-v1", semantic = TRUE,
        execution = TRUE, sidecars = "both"))
    expect_identical(as.character(metadata$pk$keys), "id")
    proof <- m2_decode(metadata$execution$request)
    expect_identical(proof$schema, 1L)
    expect_identical(proof$path, first$value$path)
    expect_true(proof$root)
    expect_identical(proof$parents, list())
    expect_identical(proof$components, request$components)
    expect_identical(proof$semantic_schema, request$semantic_schema)
    expect_identical(proof$semantic, request$semantic)
    expect_identical(proof$format, format)
    m2_expect_table(pip_read(path, format, captured$pin, fixture$alias,
      verbose = FALSE), payload)

    repeated <- withVisible(do.call(pip_write, args))
    m2_capture(repeated$value, path, fixture)
    producer_args <- args
    names(producer_args)[names(producer_args) == "id"] <- "file"
    producer <- withVisible(do.call(stamp::st_save, producer_args))
    expect_false(repeated$visible)
    expect_identical(repeated, producer)
    expect_true(repeated$value$skipped)
    expect_identical(repeated$value$version_id, captured$pin)
    expect_identical(stamp::st_execution_info(path,
      alias = fixture$alias)$state, "absent")

    child_path <- paste0("child.", format)
    parents <- list(list(path = path, version_id = captured$pin))
    child_request <- m2_request(child_path, format, parents)
    child <- withVisible(pip_write(payload, child_path, format = format,
      alias = fixture$alias, pk = "id", verbose = FALSE,
      metadata = list(unit = "fixture"), parents = parents,
      request = child_request, semantic_schema = m2_schema()))
    m2_capture(child$value, child_path, fixture)
    expect_false(child$visible)
    child_metadata <- stamp::st_read_sidecar(child_path, fixture$alias,
      child$value$version_id)
    child_proof <- m2_decode(child_metadata$execution$request)
    expect_false(child_proof$root)
    expect_identical(child_proof$components, child_request$components)
    expect_identical(child_proof$parents,
      list(list(path = first$value$path, version_id = captured$pin)))
    m2_expect_table(pip_read(child_path, format, child$value$version_id,
      fixture$alias, verbose = FALSE), payload)

    bad <- request
    bad$components$helper <- NULL
    expect_error(pip_write(payload, path,
      format = format, alias = fixture$alias, verbose = FALSE,
      pk = "id", metadata = list(unit = "fixture"), request = bad,
      semantic_schema = m2_schema()))
    bad <- request
    bad$components$helper$hash <- "not-a-fingerprint"
    expect_error(pip_write(payload, path, format = format,
      alias = fixture$alias, verbose = FALSE, pk = "id",
      metadata = list(unit = "fixture"), request = bad))
    expect_error(pip_write(payload, path, format = format,
      alias = fixture$alias, verbose = FALSE, pk = "id",
      metadata = list(unit = 1L), request = request))
    expect_error(pip_write(payload, child_path, format = format,
      alias = fixture$alias, verbose = FALSE, pk = "id",
      metadata = list(unit = "fixture"), request = child_request,
      parents = list(list(path = path, version_id = "unknown-pin"))))
    expect_identical(stamp::st_read_sidecar(path, fixture$alias,
      captured$pin), metadata)
  }
})

test_that("public rebuild receipts retain unchanged output and effective parents", {
  fixture <- m2_fixture()
  root <- m2_request(file.path(fixture$root, "receipt-root.qs2"), "qs2")
  child <- m2_request(file.path(fixture$root, "receipt-child.qs2"), "qs2",
    list(list(path = root$path, version_id = NULL)))
  root_value <- 1L
  calls <- character()
  builder <- function(path, parents) {
    calls <<- c(calls, basename(path))
    list(x = if (basename(path) == "receipt-root.qs2") root_value else 9L,
      metadata = list(unit = "fixture"))
  }
  plan <- function() stamp::st_plan_rebuild(root$path,
    include_targets = TRUE, requests = list(root, child))
  initial <- stamp::st_rebuild(plan(), rebuild_fun = builder)
  expect_identical(initial$status, c("built", "built"))
  for (i in seq_len(nrow(initial))) {
    receipt <- stamp::st_execution_info(initial$path[[i]],
      initial$receipt_id[[i]], fixture$alias)
    expect_identical(receipt$state, "success")
    expect_identical(receipt$receipt_id, initial$receipt_id[[i]])
    expect_identical(receipt$version_id, initial$version_id[[i]])
  }
  original <- stamp::st_read_sidecar(child$path, fixture$alias,
    initial$version_id[[2L]])
  child$parents[[1L]]$version_id <- initial$version_id[[1L]]
  root$components$calculation$hash <- strrep("b", 64L)
  root_value <- 2L
  calls <- character()
  changed <- stamp::st_rebuild(plan(), rebuild_fun = builder)
  expect_identical(calls, c("receipt-root.qs2", "receipt-child.qs2"))
  expect_identical(changed$status, c("built", "unchanged"))
  expect_false(identical(changed$version_id[[1L]], initial$version_id[[1L]]))
  expect_identical(changed$version_id[[2L]], initial$version_id[[2L]])
  info <- stamp::st_execution_info(child$path,
    changed$receipt_id[[2L]], fixture$alias)
  expect_identical(info$state, "success")
  expect_identical(info$receipt_id, changed$receipt_id[[2L]])
  expect_identical(info$receipt$outcome, "success_unchanged")
  expect_identical(info$receipt$output$version_id, initial$version_id[[2L]])
  expect_identical(info$receipt$request$parents[[1L]]$version_id,
    changed$version_id[[1L]])
  expect_identical(stamp::st_read_sidecar(child$path, fixture$alias,
    initial$version_id[[2L]]), original)
  expect_error(stamp::st_execution_info(child$path,
    "deliberately-unknown-receipt", fixture$alias))
  child$parents[[1L]]$version_id <- changed$version_id[[1L]]
  calls <- character()
  repeated <- stamp::st_rebuild(plan(), rebuild_fun = builder)
  expect_identical(repeated$status, c("skipped", "skipped"))
  expect_identical(repeated$receipt_id, changed$receipt_id)
  expect_identical(calls, character())
})

test_that("fst and qs2 historical data and metadata use the same explicit pin", {
  fixture <- m2_fixture()
  for (format in c("fst", "qs2")) {
    path <- paste0("history.", format)
    old_data <- data.frame(id = 1:2, value = c(10L, 20L))
    old <- pip_write(old_data, path, format = format, alias = fixture$alias,
      pk = "id", verbose = FALSE, metadata = list(unit = "old"),
      request = m2_request(path, format, unit = "old"),
      semantic_schema = m2_schema())
    m2_capture(old, path, fixture)
    old_metadata <- stamp::st_read_sidecar(path, fixture$alias, old$version_id)
    new_data <- data.frame(id = 1:2, value = c(30L, 40L))
    new <- pip_write(new_data, path, format = format, alias = fixture$alias,
      pk = "id", verbose = FALSE, metadata = list(unit = "new"),
      request = m2_request(path, format, unit = "new"),
      semantic_schema = m2_schema())
    m2_capture(new, path, fixture)
    new_metadata <- stamp::st_read_sidecar(path, fixture$alias, new$version_id)
    expect_false(identical(old$version_id, new$version_id))
    expect_identical(old_metadata$unit, "old")
    expect_identical(new_metadata$unit, "new")
    expect_identical(old_metadata$attrs$stamp$protocol, "stamp-sidecar-v1")
    expect_true(old_metadata$attrs$stamp$semantic)
    expect_true(old_metadata$attrs$stamp$execution)
    m2_expect_table(pip_read(path, format, old$version_id, fixture$alias,
      FALSE), old_data)
    m2_expect_table(pip_read(path, format, new$version_id, fixture$alias,
      FALSE), new_data)
    expect_identical(pip_read(path, format, old$version_id, fixture$alias,
      FALSE, metadata_only = TRUE), old_metadata)
    expect_identical(pip_read(path, format, new$version_id, fixture$alias,
      FALSE, metadata_only = TRUE), new_metadata)
    expect_error(pip_read(path, format, "unavailable-explicit-pin",
      fixture$alias, FALSE, metadata_only = TRUE))
    expect_error(pip_read(path, format, "unavailable-explicit-pin",
      fixture$alias, FALSE))
    expect_identical(stamp::st_read_sidecar(path, fixture$alias), new_metadata)
  }
})

test_that("metadata-only validates pins before resolution and never reads payloads", {
  fixture <- m2_fixture()
  format <- gsub("[^a-z0-9]", "", tolower(basename(fixture$root)))
  reads <- 0L
  fail_read <- FALSE
  stamp::st_register_format(format,
    read = function(path, ...) {
      reads <<- reads + 1L
      if (fail_read) stop("Artifact reader must not run")
      readRDS(path)
    },
    write = function(x, path, ...) saveRDS(x, path), extensions = format)
  path <- paste0("counted.", format)
  saved <- pip_write(1:3, path, format = format, alias = fixture$alias,
    verbose = FALSE, metadata = list(unit = "fixture"),
    request = m2_request(path, format), semantic_schema = m2_schema())
  m2_capture(saved, path, fixture)
  expect_identical(pip_read(path, format = NULL, version = saved$version_id,
    alias = fixture$alias, verbose = FALSE), 1:3)
  expect_identical(reads, 1L)
  reads <- 0L
  fail_read <- TRUE
  metadata <- stamp::st_read_sidecar(path, fixture$alias, saved$version_id)
  expect_identical(pip_read(path, format = NULL, version = saved$version_id,
    alias = fixture$alias, verbose = FALSE, metadata_only = TRUE), metadata)
  expect_error(pip_read(path, format = "qs2", version = saved$version_id,
    alias = fixture$alias, verbose = FALSE, metadata_only = TRUE),
    "Mismatch")
  expect_error(pip_read(path, format = NULL, version = "unavailable-pin",
    alias = fixture$alias, verbose = FALSE, metadata_only = TRUE))
  expect_identical(reads, 0L)

  invalid <- list(NULL, NA_character_, NA, character(), "", c("a", "b"),
    0, -1, 1, TRUE, FALSE, "available", "latest", "current", "select",
    "pick", "choose", "-1", "0", "+1")
  for (pin in invalid) {
    error <- tryCatch(pip_read(path, format = NULL, version = pin,
      alias = fixture$alias, verbose = FALSE, metadata_only = TRUE),
      error = identity)
    expect_s3_class(error, "error")
    expect_match(conditionMessage(error),
      "[Ee]xact|[Nn]onempty|[Ss]calar|[Cc]haracter|[Ss]elector")
    # An unresolved alias must not replace the pin-validation error.
    unresolved <- tryCatch(pip_read(path, format = NULL, version = pin,
      alias = paste0(fixture$alias, "-not-registered"), verbose = FALSE,
      metadata_only = TRUE), error = identity)
    expect_s3_class(unresolved, "error")
    expect_identical(conditionMessage(unresolved), conditionMessage(error))
    expect_identical(reads, 0L)
  }
})

# Only captured sidecar members can be faulted, with byte-for-byte restoration.
m2_fault_sidecar <- function(captured, fixture, member, fault,
                             envir = parent.frame()) {
  stopifnot(member %in% c("sidecar.json", "sidecar.qs2"),
    fault %in% c("missing", "corrupt"))
  directory <- m2_guard(captured$directory, fixture$root)
  path <- m2_guard(file.path(directory, member), directory)
  original <- readBin(path, "raw", n = file.info(path)$size)
  withr::defer({
    m2_guard(directory, fixture$root)
    if (file.exists(path)) m2_guard(path, directory)
    writeBin(original, path)
    stopifnot(identical(readBin(path, "raw", n = file.info(path)$size),
      original))
  }, envir = envir)
  if (fault == "missing") {
    stopifnot(file.remove(path))
  } else {
    writeBin(charToRaw("deliberately corrupt fixture sidecar"), path)
  }
  invisible(NULL)
}

for (sidecar_format in c("json", "qs2", "both")) {
  for (fault in c("missing", "corrupt")) {
    # Legacy both-mode permits a diagnostic fallback to the surviving copy;
    # modern both-mode instead requires each declared sidecar.
    for (modern in if (sidecar_format == "both") TRUE else c(TRUE, FALSE)) {
      local({
        mode <- sidecar_format
        damage <- fault
        is_modern <- modern
        test_that(paste("strict historic sidecars reject", damage, mode,
          "with modern =", is_modern, "without current fallback"), {
          fixture <- m2_fixture(meta_format = mode)
          path <- "fault.qs2"
          args <- list(id = path, alias = fixture$alias, verbose = FALSE)
          if (is_modern) {
            args$request <- m2_request(path, "qs2", unit = "old")
            args$semantic_schema <- m2_schema()
          }
          old <- do.call(pip_write, c(list(x = 1:3,
            metadata = list(unit = "old")), args))
          captured <- m2_capture(old, path, fixture)
          original <- stamp::st_read_sidecar(path, fixture$alias, old$version_id)
          if (is_modern) args$request <- m2_request(path, "qs2", unit = "new")
          new <- do.call(pip_write, c(list(x = 4:6,
            metadata = list(unit = "new")), args))
          current <- m2_capture(new, path, fixture)
          current_metadata <- stamp::st_read_sidecar(path, fixture$alias,
            new$version_id)
          # Both-mode faults must exercise each required member independently.
          members <- if (mode == "both") c("json", "qs2") else mode
          for (extension in members) {
            (function() {
              hashes <- tools::md5sum(c(file.path(captured$directory,
                "artifact"), list.files(current$directory, full.names = TRUE)))
              m2_fault_sidecar(captured, fixture,
                paste0("sidecar.", extension), damage, envir = environment())
              expect_error(stamp::st_read_sidecar(path, fixture$alias,
                old$version_id))
              expect_error(pip_read(path, version = old$version_id,
                alias = fixture$alias, verbose = FALSE, metadata_only = TRUE))
              # Legacy payload recovery is not modern semantic proof.
              if (!is_modern) {
                expect_identical(pip_read(path, version = old$version_id,
                  alias = fixture$alias, verbose = FALSE), 1:3)
              }
              expect_identical(stamp::st_read_sidecar(path, fixture$alias),
                current_metadata)
              expect_identical(pip_read(path, version = new$version_id,
                alias = fixture$alias, verbose = FALSE), 4:6)
              expect_identical(tools::md5sum(names(hashes)), hashes)
            })()
            expect_identical(stamp::st_read_sidecar(path, fixture$alias,
              old$version_id), original)
          }
        })
      })
    }
  }
}

# Phase 2 loader fixtures use real stamp storage; only PIP discovery is replaced.
m2_loader_plumbing <- function(fixture, envir = parent.frame()) {
  testthat::local_mocked_bindings(
    get_wrk_release = function(...) list(release = "fixture"),
    get_pip_folders = function(folder, ...) {
      stopifnot(folder %in% c("aux_data", "pip_data", "pip_metadata"))
      fixture$root
    },
    .package = "pipfun", .env = envir)
}

m2_loader_save <- function(fixture, path, payload, format) {
  saved <- stamp::st_save(payload, path, format = format,
    alias = fixture$alias, pk = "id", verbose = FALSE)
  m2_capture(saved, path, fixture)
  return(saved)
}

# Entry instrumentation retains the actual public readers and their bodies.
m2_reader_counts <- function(envir = parent.frame()) {
  counts <- new.env(parent = emptyenv())
  instrument <- function(name) {
    force(name)
    counts[[name]] <- 0L
    stopifnot(!inherits(getExportedValue("stamp", name), "functionWithTrace"))
    suppressMessages(trace(name, where = asNamespace("stamp"), print = FALSE,
      tracer = function() counts[[name]] <- counts[[name]] + 1L))
    withr::defer(suppressMessages(untrace(name,
      where = asNamespace("stamp"))), envir = envir)
  }
  instrument("st_load")
  instrument("st_load_version")
  return(counts)
}

test_that("aux loaders forward fst and qs2 exact historical pins", {
  fixture <- m2_fixture()
  m2_loader_plumbing(fixture)
  old_pins <- list()
  for (format in c("fst", "qs2")) {
    path <- paste0("prices.", format)
    old_data <- data.frame(id = 1:2,
      value = if (format == "fst") c(11L, 12L) else c(91L, 92L))
    old <- m2_loader_save(fixture, path, old_data, format)
    old_pins[[format]] <- old$version_id
    new_data <- data.frame(id = 1:2,
      value = if (format == "fst") c(501L, 502L) else c(901L, 902L))
    new <- m2_loader_save(fixture, path, new_data, format)
    expect_false(identical(old$version_id, new$version_id))
    m2_expect_table(load_aux_data("prices", format = format,
      version = old$version_id, verbose = FALSE), old_data)
    m2_expect_table(load_aux_data(path, format = format,
      version = old$version_id, verbose = FALSE), old_data)
    m2_expect_table(load_aux_data(path, format = NULL,
      version = old$version_id, verbose = FALSE), old_data)
    expect_error(load_aux_data("prices", format = format,
      version = "unavailable-explicit-pin", verbose = FALSE))
  }
  m2_expect_table(load_aux_data("prices.fst", format = NULL,
    version = old_pins$fst, verbose = FALSE),
    data.frame(id = 1:2, value = c(11L, 12L)))
  # The default remains qs2 even when a same-base fst sibling exists.
  m2_expect_table(load_aux_data("prices", verbose = FALSE), new_data)
  m2_expect_table(load_aux_data("prices", version = old_pins$qs2,
    verbose = FALSE), data.frame(id = 1:2, value = c(91L, 92L)))
})

test_that("aux format NULL loads literal extensionless and sibling identities", {
  fixture <- m2_fixture()
  m2_loader_plumbing(fixture)
  literal <- data.frame(id = 1L, value = 17L)
  sibling <- data.frame(id = 1L, value = 99L)
  old <- m2_loader_save(fixture, "literal", literal, "fst")
  m2_loader_save(fixture, "literal.qs2", sibling, "qs2")
  m2_expect_table(load_aux_data("literal", format = NULL,
    version = old$version_id, verbose = FALSE), literal)
  m2_expect_table(load_aux_data("literal.qs2", format = NULL,
    verbose = FALSE), sibling)
  m2_loader_save(fixture, "only-sibling.qs2", sibling, "qs2")
  expect_error(load_aux_data("only-sibling", format = NULL, verbose = FALSE))
})

test_that("aux extension conflicts fail before public artifact readers", {
  fixture <- m2_fixture()
  m2_loader_plumbing(fixture)
  fst_data <- data.frame(id = 1L, value = 17L)
  qs2_data <- data.frame(id = 1L, value = 99L)
  m2_loader_save(fixture, "conflict.fst", fst_data, "fst")
  m2_loader_save(fixture, "conflict.qs2", qs2_data, "qs2")
  counts <- m2_reader_counts()
  expect_error(load_aux_data("conflict.fst", format = "qs2",
    verbose = FALSE), "[Mm]ismatch|[Cc]onflict")
  expect_identical(counts$st_load, 0L)
  expect_identical(counts$st_load_version, 0L)
  expect_error(load_aux_data("conflict.qs2", format = "fst",
    verbose = FALSE), "[Mm]ismatch|[Cc]onflict")
  expect_identical(counts$st_load, 0L)
  expect_identical(counts$st_load_version, 0L)
})

for (id_source in c("direct", "inventory")) {
  local({
    source <- id_source
    test_that(paste("PIP", source,
      "IDs preserve formats, literal identities and historical pins"), {
      fixture <- m2_fixture()
      m2_loader_plumbing(fixture)
      inventory_id <- NULL
      testthat::local_mocked_bindings(
        find_pip_data = function(...) data.table(pip_id = inventory_id),
        .package = "pipload")
      load_id <- function(id, ...) {
        if (source == "direct") return(load_pip_data(id_name = id, ...))
        inventory_id <<- id
        load_pip_data(country_code = "LCA", ...)
      }
      stem <- "LCA_2015_SLCHBS_INC_GPWG"
      old_pins <- list()
      for (format in c("fst", "qs2")) {
        path <- paste0(stem, ".", format)
        old_data <- data.frame(id = 1:2,
          value = if (format == "fst") c(21L, 22L) else c(81L, 82L))
        old <- m2_loader_save(fixture, path, old_data, format)
        old_pins[[format]] <- old$version_id
        new_data <- data.frame(id = 1:2,
          value = if (format == "fst") c(121L, 122L) else c(181L, 182L))
        new <- m2_loader_save(fixture, path, new_data, format)
        expect_false(identical(old$version_id, new$version_id))
        m2_expect_table(load_id(path, format = format,
          version = old$version_id, verbose = FALSE), old_data)
        m2_expect_table(load_id(stem, format = format,
          version = old$version_id, verbose = FALSE), old_data)
        m2_expect_table(load_id(path, format = NULL,
          version = old$version_id, verbose = FALSE), old_data)
        expect_error(load_id(path, format = format,
          version = "unavailable-explicit-pin", verbose = FALSE))
      }
      m2_expect_table(load_id(paste0(stem, ".fst"), format = NULL,
        version = old_pins$fst, verbose = FALSE),
        data.frame(id = 1:2, value = c(21L, 22L)))
      m2_expect_table(load_id(stem, verbose = FALSE), new_data)
      m2_expect_table(load_id(stem, version = old_pins$qs2,
        verbose = FALSE), data.frame(id = 1:2, value = c(81L, 82L)))

      # A literal extensionless artifact is not its qs2 sibling.
      literal <- data.frame(id = 1L, value = 7L)
      pin <- m2_loader_save(fixture, stem, literal, "fst")
      m2_expect_table(load_id(stem, format = NULL,
        version = pin$version_id, verbose = FALSE), literal)
      only_sibling <- "LCA_2016_SLCHBS_INC_GPWG"
      m2_loader_save(fixture, paste0(only_sibling, ".qs2"), literal, "qs2")
      expect_error(load_id(only_sibling, format = NULL, verbose = FALSE))
    })

    test_that(paste("PIP", source,
      "extension conflicts fail before readers without switching siblings"), {
      fixture <- m2_fixture()
      m2_loader_plumbing(fixture)
      stem <- "LCA_2015_SLCHBS_INC_GPWG"
      m2_loader_save(fixture, paste0(stem, ".fst"),
        data.frame(id = 1L, value = 17L), "fst")
      m2_loader_save(fixture, paste0(stem, ".qs2"),
        data.frame(id = 1L, value = 99L), "qs2")
      inventory_id <- NULL
      testthat::local_mocked_bindings(
        find_pip_data = function(...) data.table(pip_id = inventory_id),
        .package = "pipload")
      load_id <- function(id, ...) {
        if (source == "direct") return(load_pip_data(id_name = id, ...))
        inventory_id <<- id
        load_pip_data(country_code = "LCA", ...)
      }
      counts <- m2_reader_counts()
      expect_error(load_id(paste0(stem, ".fst"), format = "qs2",
        verbose = FALSE), "[Mm]ismatch|[Cc]onflict")
      expect_identical(counts$st_load, 0L)
      expect_identical(counts$st_load_version, 0L)
      expect_error(load_id(paste0(stem, ".qs2"), format = "fst",
        verbose = FALSE), "[Mm]ismatch|[Cc]onflict")
      expect_identical(counts$st_load, 0L)
      expect_identical(counts$st_load_version, 0L)
    })
  })
}

# Enrichment consumes metadata artifact payloads, not stamp sidecars.
m2_meta_save <- function(fixture, payload, path = "metadata.qs2",
                         format = "qs2") {
  saved <- stamp::st_save(payload, path, format = format,
    alias = fixture$alias, verbose = FALSE,
    metadata = list(reporting_level = "sidecar-not-payload"))
  captured <- m2_capture(saved, path, fixture)
  row <- data.table(pip_id = "LCA_2015_SLCHBS_INC_GPWG",
    path_metadata = as.character(saved$path),
    version_id_metadata = saved$version_id)
  return(list(saved = saved, captured = captured, row = row))
}

m2_enrich_counts <- function(envir = parent.frame()) {
  counts <- new.env(parent = emptyenv())
  instrument <- function(name) {
    force(name)
    counts[[name]] <- 0L
    stopifnot(!inherits(getExportedValue("stamp", name), "functionWithTrace"))
    suppressMessages(trace(name, where = asNamespace("stamp"), print = FALSE,
      tracer = function() counts[[name]] <- counts[[name]] + 1L))
    withr::defer(suppressMessages(untrace(name,
      where = asNamespace("stamp"))), envir = envir)
  }
  for (name in c("st_versions", "st_load_version", "st_load")) instrument(name)
  return(counts)
}

# Capture only the three approved consumer diagnostics, never producer warnings.
m2_enrich_capture <- function(inv, fields = "reporting_level") {
  warnings <- list()
  value <- tryCatch(withCallingHandlers(
    pip_inv_enrich(copy(inv), fields = fields),
    warning = function(w) {
      if (inherits(w, c("pip_inv_enrich_read_error",
          "pip_inv_enrich_missing_meta", "pip_inv_enrich_no_version_col"))) {
        warnings[[length(warnings) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    }), error = identity)
  return(list(value = value, warnings = warnings))
}

m2_expect_enrich_warnings <- function(result, read = 0L, missing = 0L,
                                      no_version = 0L) {
  classes <- c("pip_inv_enrich_read_error", "pip_inv_enrich_missing_meta",
    "pip_inv_enrich_no_version_col")
  actual <- vapply(classes, function(class) {
    sum(vapply(result$warnings, inherits, logical(1L), what = class))
  }, integer(1L))
  expect_identical(unname(actual), as.integer(c(read, missing, no_version)))
}

m2_catalog_fault <- function(fixture, pin, fault, envir = parent.frame()) {
  stopifnot(fault %in% c("error", "warning", "duplicate", "invalid",
    "hash_na", "hash_empty", "hash_blank"))
  path <- m2_guard(file.path(fixture$root, ".stamp", "catalog.qs2"),
    fixture$root)
  original <- readBin(path, "raw", n = file.info(path)$size)
  withr::defer({
    m2_guard(path, fixture$root)
    writeBin(original, path)
    stopifnot(identical(readBin(path, "raw", n = file.info(path)$size),
      original))
  }, envir = envir)
  catalog <- qs2::qs_read(m2_guard(path, fixture$root))
  selected <- which(catalog$versions$version_id == pin)
  stopifnot(length(selected) == 1L)
  if (fault == "error") {
    writeBin(charToRaw("deliberately unreadable fixture catalog"),
      m2_guard(path, fixture$root))
  } else {
    if (fault == "warning") catalog$versions[selected, created_at := NA_character_]
    if (fault == "invalid") catalog$versions[selected, sidecar_format := "invalid"]
    if (fault == "hash_na") catalog$versions[selected, content_hash := NA_character_]
    if (fault == "hash_empty") catalog$versions[selected, content_hash := ""]
    if (fault == "hash_blank") catalog$versions[selected, content_hash := " "]
    if (fault == "duplicate") {
      catalog$versions <- rbindlist(list(catalog$versions,
        catalog$versions[selected]))
    }
    qs2::qs_save(catalog, m2_guard(path, fixture$root))
  }
  invisible(NULL)
}

m2_payload_fault <- function(captured, fixture, fault,
                             envir = parent.frame()) {
  stopifnot(fault %in% c("missing", "corrupt"))
  directory <- m2_guard(captured$directory, fixture$root)
  path <- m2_guard(file.path(directory, "artifact"), directory)
  original <- readBin(path, "raw", n = file.info(path)$size)
  withr::defer({
    m2_guard(directory, fixture$root)
    if (file.exists(path)) m2_guard(path, directory)
    writeBin(original, path)
    stopifnot(identical(readBin(path, "raw", n = file.info(path)$size),
      original))
  }, envir = envir)
  if (fault == "missing") {
    stopifnot(file.remove(m2_guard(path, directory)))
  } else {
    writeBin(charToRaw("deliberately corrupt fixture payload"),
      m2_guard(path, directory))
  }
  invisible(NULL)
}

test_that("enrichment reads historical qs2 and rds payloads through public APIs", {
  fixture <- m2_fixture()
  for (format in c("qs2", "rds")) {
    path <- paste0("metadata.", format)
    old_payload <- list(surveyid_year = 2015L, reporting_level = "old",
      gd_type = "micro", cpi = c(`2015_national` = 1.25),
      pop = c(`2015_national` = 100))
    old <- m2_meta_save(fixture, old_payload, path, format)
    newer <- m2_meta_save(fixture,
      list(surveyid_year = 2015L, reporting_level = "latest-wrong",
        gd_type = "latest-wrong", cpi = c(`2015_national` = 999)), path, format)
    expect_false(identical(old$saved$version_id, newer$saved$version_id))
    inv <- rbindlist(list(old$row, old$row))
    inv[, `:=`(row_marker = c("first", "second"),
      gd_type = c("keep-first", "keep-second"), .row_id = c(71L, 72L))]
    before <- copy(inv)
    (function() {
      counts <- m2_enrich_counts()
      result <- m2_enrich_capture(inv,
        fields = c("reporting_level", "gd_type", "cpi", "pop"))
      m2_expect_enrich_warnings(result)
      expect_s3_class(result$value, "data.table")
      expect_identical(nrow(result$value), 2L)
      expect_identical(result$value$pip_id, inv$pip_id)
      expect_identical(result$value$row_marker, c("first", "second"))
      expect_identical(result$value$gd_type, c("keep-first", "keep-second"))
      expect_identical(result$value$.row_id, c(71L, 72L))
      expect_identical(result$value$reporting_level, rep("old", 2L))
      expect_identical(result$value$cpi_2015_national, rep(1.25, 2L))
      expect_identical(result$value$pop_national, rep(100, 2L))
      expect_gte(counts$st_versions, 1L)
      expect_gte(counts$st_load_version, 1L)
      expect_identical(counts$st_load, 0L)
    })()
    expect_identical(inv, before)
    expect_identical(stamp::st_load_version(path, old$saved$version_id,
      alias = fixture$alias, verbose = FALSE), old_payload)
  }
})

test_that("enrichment resolves the longest registered owning root", {
  outer <- m2_fixture()
  inner_root <- file.path(outer$root, "nested")
  m2_guard(outer$root)
  stopifnot(dir.create(inner_root))
  inner <- list(root = m2_guard(inner_root, outer$root),
    alias = paste0(outer$alias, "-nested"))
  stamp::st_init(inner$root, alias = inner$alias, verbose = FALSE)
  wrong <- m2_meta_save(outer, list(reporting_level = "outer-wrong"))
  right <- m2_meta_save(inner, list(reporting_level = "nested-right"))
  expect_false(identical(wrong$saved$path, right$saved$path))
  counts <- m2_enrich_counts()
  result <- m2_enrich_capture(right$row)
  m2_expect_enrich_warnings(result)
  expect_identical(result$value$reporting_level, "nested-right")
  expect_gte(counts$st_versions, 1L)
  expect_identical(counts$st_load_version, 1L)
  expect_identical(counts$st_load, 0L)
})

test_that("clean absent pins never load or aggregate-abort beside unsaved rows", {
  fixture <- m2_fixture()
  saved <- m2_meta_save(fixture, list(reporting_level = "current-not-requested"))
  inv <- rbindlist(rep(list(saved$row), 3L))
  inv[, version_id_metadata := c("unavailable-pin", NA_character_, "")]
  counts <- m2_enrich_counts()
  result <- m2_enrich_capture(inv)
  m2_expect_enrich_warnings(result, read = 2L, missing = 1L)
  expect_s3_class(result$value, "data.table")
  expect_identical(nrow(result$value), 3L)
  expect_true(all(is.na(result$value$reporting_level)))
  expect_identical(counts$st_versions, 1L)
  expect_identical(counts$st_load_version, 0L)
  expect_identical(counts$st_load, 0L)
})

test_that("missing version columns and unsaved character NA make no IO calls", {
  fixture <- m2_fixture()
  saved <- m2_meta_save(fixture, list(reporting_level = "not-requested"))
  inv <- copy(saved$row)
  inv[, version_id_metadata := NULL]
  counts <- m2_enrich_counts()
  absent <- m2_enrich_capture(inv)
  m2_expect_enrich_warnings(absent, missing = 1L, no_version = 1L)
  expect_true(is.na(absent$value$reporting_level))
  inv[, version_id_metadata := NA_character_]
  unsaved <- m2_enrich_capture(inv)
  m2_expect_enrich_warnings(unsaved, missing = 1L)
  expect_true(is.na(unsaved$value$reporting_level))
  expect_identical(counts$st_versions, 0L)
  expect_identical(counts$st_load_version, 0L)
  expect_identical(counts$st_load, 0L)
})

test_that("malformed metadata pins reject before querying a corrupt catalog", {
  fixture <- m2_fixture()
  saved <- m2_meta_save(fixture, list(reporting_level = "never-read"))
  m2_catalog_fault(fixture, saved$saved$version_id, "error")
  counts <- m2_enrich_counts()
  invalid <- list(0, -1, 1, 0L, -1L, 1L, NA_real_, TRUE, FALSE, NA, "", " ",
    "available", "latest", "current", "select", "pick", "choose",
    "-1", "0", "+1", list(saved$saved$version_id),
    list(c(saved$saved$version_id, "another-pin")), list(character()),
    list(NULL), list(list(saved$saved$version_id)))
  for (column in invalid) {
    inv <- copy(saved$row)
    inv[["version_id_metadata"]] <- column
    result <- m2_enrich_capture(inv)
    m2_expect_enrich_warnings(result, read = 1L, missing = 1L)
    expect_s3_class(result$value, "data.table")
    expect_true(is.na(result$value$reporting_level))
    expect_identical(counts$st_versions, 0L)
    expect_identical(counts$st_load_version, 0L)
    expect_identical(counts$st_load, 0L)
  }
})

for (catalog_fault in c("error", "warning", "duplicate", "invalid",
                       "hash_na", "hash_empty", "hash_blank")) {
  local({
    fault <- catalog_fault
    test_that(paste("catalog", fault,
      "is unknown without a payload read, not clean absence"), {
      bad_fixture <- m2_fixture()
      bad <- m2_meta_save(bad_fixture, list(reporting_level = "must-not-load"))
      good_fixture <- m2_fixture()
      good <- m2_meta_save(good_fixture, list(reporting_level = "good"))
      original_hash <- tools::md5sum(file.path(bad$captured$directory,
        "artifact"))
      m2_catalog_fault(bad_fixture, bad$saved$version_id, fault)
      counts <- m2_enrich_counts()
      failed <- m2_enrich_capture(bad$row)
      m2_expect_enrich_warnings(failed, read = 1L)
      expect_s3_class(failed$value, "pip_inv_enrich_layout_error")
      expect_gte(counts$st_versions, 1L)
      expect_identical(counts$st_load_version, 0L)
      expect_identical(counts$st_load, 0L)

      mixed <- m2_enrich_capture(rbindlist(list(good$row, bad$row)))
      m2_expect_enrich_warnings(mixed, read = 1L, missing = 1L)
      expect_s3_class(mixed$value, "data.table")
      expect_identical(nrow(mixed$value), 2L)
      expect_identical(mixed$value$reporting_level, c("good", NA_character_))
      expect_identical(counts$st_load_version, 1L)
      expect_identical(counts$st_load, 0L)
      expect_identical(tools::md5sum(names(original_hash)), original_hash)
    })
  })
}

for (payload_fault in c("missing", "corrupt")) {
  local({
    fault <- payload_fault
    test_that(paste("catalogued", fault,
      "payloads aggregate-abort only when no row is readable"), {
      fixture <- m2_fixture()
      old <- m2_meta_save(fixture, list(reporting_level = "historic"))
      current <- m2_meta_save(fixture, list(reporting_level = "latest-wrong"))
      good <- m2_meta_save(fixture, list(reporting_level = "good"), "good.qs2")
      current_hash <- tools::md5sum(list.files(current$captured$directory,
        full.names = TRUE))
      m2_payload_fault(old$captured, fixture, fault)
      counts <- m2_enrich_counts()
      failed <- m2_enrich_capture(old$row)
      m2_expect_enrich_warnings(failed, read = 1L)
      expect_s3_class(failed$value, "pip_inv_enrich_layout_error")
      expect_identical(counts$st_load_version, 1L)
      absent <- copy(old$row)
      absent[, version_id_metadata := "unavailable-pin"]
      all_failed <- m2_enrich_capture(rbindlist(list(old$row, absent)))
      m2_expect_enrich_warnings(all_failed, read = 2L)
      expect_s3_class(all_failed$value, "pip_inv_enrich_layout_error")

      inv <- rbindlist(list(good$row, old$row, good$row, absent))
      inv[, row_marker := seq_len(.N)]
      mixed <- m2_enrich_capture(inv, c("reporting_level", "cpi"))
      m2_expect_enrich_warnings(mixed, read = 2L, missing = 1L)
      expect_s3_class(mixed$value, "data.table")
      expect_identical(nrow(mixed$value), 4L)
      expect_identical(mixed$value$row_marker, 1:4)
      expect_identical(mixed$value$pip_id, inv$pip_id)
      expect_identical(mixed$value$reporting_level,
        c("good", NA_character_, "good", NA_character_))
      expect_false("cpi" %in% names(mixed$value))
      expect_identical(counts$st_load, 0L)
      expect_identical(tools::md5sum(names(current_hash)), current_hash)
    })
  })
}

for (sidecar_format in c("json", "qs2", "both")) {
  for (sidecar_fault in c("missing", "corrupt")) {
    local({
      mode <- sidecar_format
      fault <- sidecar_fault
      test_that(paste("legacy metadata payload recovery survives", fault,
        mode, "sidecars without certifying strict metadata"), {
        fixture <- m2_fixture(meta_format = mode)
        payload <- list(reporting_level = "legacy-payload", surveyid_year = 2015L)
        old <- m2_meta_save(fixture, payload)
        current <- m2_meta_save(fixture, list(reporting_level = "latest-wrong"))
        hashes <- tools::md5sum(c(file.path(old$captured$directory, "artifact"),
          list.files(current$captured$directory, full.names = TRUE)))
        members <- if (mode == "both") c("json", "qs2") else mode
        for (member in members) {
          m2_fault_sidecar(old$captured, fixture,
            paste0("sidecar.", member), fault)
        }
        counts <- m2_enrich_counts()
        result <- m2_enrich_capture(old$row)
        m2_expect_enrich_warnings(result)
        expect_identical(result$value$reporting_level, "legacy-payload")
        expect_gte(counts$st_versions, 1L)
        expect_identical(counts$st_load_version, 1L)
        expect_identical(counts$st_load, 0L)
        expect_error(pip_read(old$saved$path, version = old$saved$version_id,
          alias = fixture$alias, verbose = FALSE, metadata_only = TRUE))
        expect_identical(tools::md5sum(names(hashes)), hashes)
      })
    })
  }
}

test_that("empty enrichment preserves inventory columns without querying stores", {
  fixture <- m2_fixture()
  saved <- m2_meta_save(fixture, list(reporting_level = "not-requested"))
  inv <- saved$row[0L]
  inv[, .row_id := integer()]
  counts <- m2_enrich_counts()
  result <- m2_enrich_capture(inv)
  m2_expect_enrich_warnings(result)
  expect_s3_class(result$value, "data.table")
  expect_identical(nrow(result$value), 0L)
  expect_identical(result$value[, names(inv), with = FALSE], inv)
  expect_identical(counts$st_versions, 0L)
  expect_identical(counts$st_load_version, 0L)
  expect_identical(counts$st_load, 0L)
})

test_that("PPP defaults are identical for literal and explicitly suffixed names", {
  fixture <- m2_fixture()
  m2_loader_plumbing(fixture)
  payload <- data.table(id = 1:5,
    ppp_year = c(2011L, 2017L, 2021L, 2024L, 2027L), value = 1:5,
    ppp_default_by_year = c(TRUE, FALSE, TRUE, FALSE, NA))
  expected <- payload[ppp_default_by_year %in% TRUE]
  for (format in c("qs2", "fst")) {
    path <- paste0("ppp.", format)
    saved <- m2_loader_save(fixture, path, payload, format)
    m2_expect_table(load_aux_data("ppp", format = format,
      version = saved$version_id, verbose = FALSE), expected)
    m2_expect_table(load_aux_data(path, format = format,
      version = saved$version_id, verbose = FALSE), expected)
    m2_expect_table(load_aux_data(path, format = NULL,
      version = saved$version_id, verbose = FALSE), expected)
    m2_expect_table(load_aux_data(path, format = NULL,
      version = saved$version_id, ppp_defaults = FALSE, verbose = FALSE), payload)
    m2_expect_table(load_aux_data("ppp", format = format,
      version = saved$version_id, ppp_defaults = FALSE, verbose = FALSE), payload)
  }
  literal <- m2_loader_save(fixture, "ppp", payload, "fst")
  m2_expect_table(load_aux_data("ppp", format = NULL,
    version = literal$version_id, verbose = FALSE), expected)
  m2_expect_table(load_aux_data("ppp", format = NULL,
    version = literal$version_id, ppp_defaults = FALSE, verbose = FALSE), payload)
})

test_that("legacy missing code hashes do not invalidate a readable content pin", {
  fixture <- m2_fixture()
  stamp::st_opts(code_hash = FALSE)
  saved <- m2_meta_save(fixture, list(reporting_level = "legacy-code-hash"))
  versions <- stamp::st_versions(saved$saved$path, alias = fixture$alias)
  expect_true(is.na(versions$code_hash[[1L]]))
  result <- m2_enrich_capture(saved$row)
  m2_expect_enrich_warnings(result)
  expect_identical(result$value$reporting_level, "legacy-code-hash")
})
