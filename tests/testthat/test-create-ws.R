test_that("create_ws_from_data keeps the column name of a 1-column mts", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    x <- ts(
        matrix(rnorm(48L) + 100, ncol = 1L),
        start = c(2015L, 1L),
        frequency = 12L
    )
    colnames(x) <- "MY_SERIES"

    jws <- create_ws_from_data(x)
    sai_names <- rjd3workspace::sap_sai_names(rjd3workspace::jws_sap(jws, 1L))

    testthat::expect_equal(sai_names, "MY_SERIES")
})

test_that("create_ws_from_data uses name_series for a true univariate ts", {
    testthat::skip_if_not(
        condition = rjd3jars::check_java_version(silent = TRUE),
        message = "Java version is not sufficient."
    )
    x <- ts(rnorm(48L) + 100, start = c(2015L, 1L), frequency = 12L)

    jws <- create_ws_from_data(x, name_series = "UNIV")
    sai_names <- rjd3workspace::sap_sai_names(rjd3workspace::jws_sap(jws, 1L))

    testthat::expect_equal(sai_names, "UNIV")
})
