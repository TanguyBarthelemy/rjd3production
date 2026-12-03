test_that("create_insee_regressors_sets names the _LY sets consistently", {
    sets <- create_insee_regressors_sets(start = c(2000L, 1L), length = 24L)

    # No doubled prefix: REG1_LY must not keep the "REG1_" prefix on the
    # trading-day column, mirroring REG2_LY/REG3_LY/etc.
    testthat::expect_false("REG1_week" %in% colnames(sets$REG1_LY))
    testthat::expect_equal(colnames(sets$REG1_LY), c("LY", "week"))
    testthat::expect_equal(colnames(sets$REG2_LY), c("LY", "week", "Saturday"))
})

test_that("assign_td warns when input series are not found in the workspace", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    s <- ts(
        matrix(rnorm(120L) + 100, ncol = 1L),
        start = c(2015L, 1L),
        frequency = 12L
    )
    colnames(s) <- "SER_A"
    jws <- create_ws_from_data(s, context = create_insee_context(s = s))

    td_bad <- data.frame(
        series = "WRONG_NAME",
        regs = "REG1",
        stringsAsFactors = FALSE
    )

    testthat::expect_warning(
        assign_td(jws, td_bad, spec_type = "Estimation", verbose = FALSE),
        regexp = "not found in the workspace"
    )
})

test_that("remove_non_significant_outliers returns invisibly and prints nothing", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    s <- ts(
        matrix(rnorm(120L) + 100, ncol = 1L),
        start = c(2015L, 1L),
        frequency = 12L
    )
    colnames(s) <- "SER_A"
    spec <- rjd3x13::x13_spec("RSA3") |>
        rjd3toolkit::add_outlier(type = "AO", date = "2020-01-01")
    jws <- create_ws_from_data(s, spec = spec)
    path_ws <- tempfile(pattern = "ws", fileext = ".xml")
    rjd3workspace::save_workspace(jws, file = path_ws)

    out <- capture.output(
        res <- remove_non_significant_outliers(
            path_ws,
            threshold = 0.99,
            spec_type = c("Reference", "Estimation"),
            verbose = FALSE
        )
    )
    testthat::expect_null(res)
    # No debug print() of the series name / outlier table.
    testthat::expect_length(out, 0L)
})
