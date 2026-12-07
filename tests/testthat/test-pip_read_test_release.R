test_release_fixture <- function(envir = parent.frame()) {
  root <- as.character(fs::path_real(withr::local_tempdir(.local_envir = envir)))
  withr::local_options(list(pipload.test_release_root = root), .local_envir = envir)
  opts <- stamp::st_opts(.get = TRUE)
  withr::defer(suppressMessages(do.call(stamp::st_opts, opts)), envir = envir)
  suppressMessages(stamp::st_opts(versioning = "content", retain_versions = Inf,
                                   store_file_hash = TRUE))
  capture_alias <- paste0("capture-", basename(root))
  stamp::st_init(root, alias = capture_alias, verbose = FALSE)
  dir.create(file.path(root, "inputs"))
  alias <- paste0("producer-", basename(root))
  stamp::st_init(file.path(root, "inputs"), alias = alias, verbose = FALSE)
  old <- stamp::st_save(1L, "value.rds", alias = alias, verbose = FALSE)
  new <- stamp::st_save(2L, "value.rds", alias = alias, verbose = FALSE)
  result <- stamp::st_save(list(mean = 1), "outputs/result.rds",
    alias = capture_alias, verbose = FALSE, metadata = list(unit = "test"),
    semantic_schema = list(unit = list(type = "character", shape = "scalar",
      required = TRUE, nullable = FALSE, allow_na = FALSE)))
  checksum <- function(path, owner, version) {
    stamp::st_read_sidecar(path, alias = owner, version_id = version)$file_hash
  }

  first <- list(schema = 1L, release = "20261201_2021_01_02_TEST", members = list(
    input = list(path = "inputs/value.rds", version_id = old$version_id,
      parents = character(), file_hash = checksum("value.rds", alias, old$version_id)),
    result = list(path = "outputs/result.rds", version_id = result$version_id,
      parents = "input", file_hash = checksum("outputs/result.rds", capture_alias,
                                              result$version_id))
  ))
  second <- first
  second$release <- "20261202_2021_01_02_TEST"
  second$members <- list(input = first$members$input)
  second$members$input$version_id <- new$version_id
  second$members$input$file_hash <- checksum("value.rds", alias, new$version_id)
  for (record in list(first, second)) {
    folder <- file.path(root, "test-releases", record$release)
    dir.create(folder, recursive = TRUE)
    saveRDS(record, file.path(folder, "members.rds"))
  }
  return(list(root = root, first = first, second = second))
}

test_release_files <- function(root) {
  entries <- list.files(root, all.files = TRUE, recursive = TRUE,
    include.dirs = TRUE, no.. = TRUE)
  paths <- file.path(root, entries)
  return(list(entries = entries, mtime = file.info(paths)$mtime,
    hashes = tools::md5sum(paths[!dir.exists(paths)])))
}

test_that("distinct TEST releases reopen exactly their saved members", {
  fixture <- test_release_fixture()
  before <- test_release_files(fixture$root)
  aliases <- stamp::st_alias_list()
  withr::local_options(list(stamp.execution_input_root = "unchanged-test-scope"))

  expect_identical(pipload::pip_read_test_release(fixture$second$release),
    c(fixture$second, list(values = list(input = 2L))))
  expect_identical(pipload::pip_read_test_release(fixture$first$release),
    c(fixture$first, list(values = list(input = 1L, result = list(mean = 1)))))
  expect_identical(stamp::st_alias_list(), aliases)
  expect_identical(getOption("stamp.execution_input_root"), "unchanged-test-scope")
  expect_identical(test_release_files(fixture$root), before)
})

test_that("a missing version fails even when a newer version exists", {
  fixture <- test_release_fixture()
  release <- fixture$first$release
  version <- fixture$first$members$input$version_id
  unlink(file.path(fixture$root, "inputs/value.rds/versions", version),
    recursive = TRUE)
  before <- test_release_files(fixture$root)

  expect_error(pipload::pip_read_test_release(release), class = "rlang_error")
  err <- rlang::catch_cnd(pipload::pip_read_test_release(release))
  for (text in c(release, "input", version)) {
    expect_match(conditionMessage(err), text, fixed = TRUE)
  }
  expect_identical(pipload::pip_read_test_release(fixture$second$release)$values,
    list(input = 2L))
  expect_identical(test_release_files(fixture$root), before)
})

test_that("unknown and out-of-scope release names do not fall back", {
  fixture <- test_release_fixture()
  unknown <- "20261203_2021_01_02_TEST"
  before <- test_release_files(fixture$root)

  expect_error(pipload::pip_read_test_release(unknown), unknown)
  for (invalid in c("20261201_TEST", "20261201_2021_01_02_PROD")) {
    expect_error(pipload::pip_read_test_release(invalid), "YYYYMMDD_YYYY")
  }
  expect_identical(test_release_files(fixture$root), before)
})

test_that("the reader does not need or initialize missing Stamp directories", {
  fixture <- test_release_fixture()
  root <- fixture$root
  release <- fixture$first$release
  logs <- file.path(root, ".stamp", "logs")
  unlink(logs, recursive = TRUE)
  before <- test_release_files(root)

  expect_identical(pipload::pip_read_test_release(release)$values,
                   list(input = 1L, result = list(mean = 1)))
  expect_false(dir.exists(logs))
  expect_identical(test_release_files(root), before)
})

test_that("a checksum mismatch stops an exact read and leaves session state intact", {
  fixture <- test_release_fixture()
  record <- fixture$first
  record$members$input$file_hash <- record$members$result$file_hash
  saveRDS(record, file.path(fixture$root, "test-releases", record$release, "members.rds"))
  before <- test_release_files(fixture$root)
  aliases <- stamp::st_alias_list()
  withr::local_options(list(stamp.execution_input_root = "unchanged-test-scope"))
  error <- rlang::catch_cnd(pipload::pip_read_test_release(record$release))
  expect_match(conditionMessage(error), record$members$input$version_id, fixed = TRUE)
  expect_match(conditionMessage(error$parent), "hash mismatch", fixed = TRUE)
  expect_identical(stamp::st_alias_list(), aliases)
  expect_identical(getOption("stamp.execution_input_root"), "unchanged-test-scope")
  expect_identical(test_release_files(fixture$root), before)
})

test_that("an explicit root must match the configured TEST root", {
  fixture <- test_release_fixture()
  release <- fixture$first$release
  expect_error(pipload::pip_read_test_release(release, root = dirname(fixture$root)),
    "configured TEST root")
  withr::local_options(list(pipload.test_release_root = NULL))
  expect_error(pipload::pip_read_test_release(release, root = fixture$root),
    "pipload.test_release_root")
})

test_that("an older Stamp stops before resolving the TEST store", {
  testthat::local_mocked_bindings(st_load_version = function(path, version_id) NULL,
                                  .package = "stamp")
  expect_error(pipload::pip_read_test_release("20261201_2021_01_02_TEST",
    root = stop("Store accessed before capability check")), "scoped snapshot checksum")
})

test_that("member paths, version IDs and recorded parents are checked", {
  fixture <- test_release_fixture()
  release <- fixture$first$release
  record_path <- file.path(fixture$root, "test-releases", release, "members.rds")

  record <- fixture$first
  record$members$input$path <- "inputs/value"
  saveRDS(record, record_path)
  expect_error(pipload::pip_read_test_release(release), "artifact path")

  record <- fixture$first
  record$members$input$version_id <- "latest"
  saveRDS(record, record_path)
  expect_error(pipload::pip_read_test_release(release), "exact version ID")

  record <- fixture$first
  record$members$result$parents <- "not-recorded"
  saveRDS(record, record_path)
  expect_error(pipload::pip_read_test_release(release), "not-recorded")
})
