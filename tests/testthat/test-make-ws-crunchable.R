test_that("make_ws_crunchable writes into a caller-specified path", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    jws <- rjd3workspace::jws_new()
    jsap <- rjd3workspace::jws_sap_new(jws, "sap1")
    rjd3workspace::add_sa_item(
        jsap = jsap,
        name = "series_3",
        x = rjd3toolkit::ABS[, 1L],
        spec = rjd3x13::x13_spec("RSA3")
    )

    # A non-existent, nested target directory is created and the data files
    # are written under a random sub-directory of it.
    target <- file.path(
        tempfile(pattern = "crunch"),
        "level2",
        "level3"
    )
    res <- make_ws_crunchable(jws, verbose = FALSE, path = target)

    testthat::expect_true(dir.exists(target))
    subdirs <- list.dirs(target, recursive = FALSE)
    testthat::expect_length(subdirs, 1L)
    testthat::expect_true(grepl("^ws-data-dir-", basename(subdirs)))
    csvs <- list.files(subdirs, pattern = "\\.csv$")
    testthat::expect_length(csvs, 1L)
    # The workspace is returned unchanged in type.
    testthat::expect_true("jobjRef" %in% class(res))
})

test_that("make_ws_crunchable defaults to tempdir and rejects bad path", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    jws <- rjd3workspace::jws_new()
    jsap <- rjd3workspace::jws_sap_new(jws, "sap1")
    rjd3workspace::add_sa_item(
        jsap = jsap,
        name = "series_3",
        x = rjd3toolkit::ABS[, 1L],
        spec = rjd3x13::x13_spec("RSA3")
    )

    # Default path still works.
    testthat::expect_true(
        "jobjRef" %in% class(make_ws_crunchable(jws, verbose = FALSE))
    )

    # Positional `verbose` is preserved (backward compatibility).
    testthat::expect_true(
        "jobjRef" %in% class(make_ws_crunchable(jws, FALSE))
    )

    # A non-character path is rejected.
    testthat::expect_error(
        make_ws_crunchable(jws, path = 42L),
        regexp = "path"
    )
})
