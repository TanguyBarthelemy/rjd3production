test_that("create_insee_regressors spans the series when s is provided", {
    s <- ts(
        matrix(rnorm(424L * 2L) + 100, ncol = 2L),
        start = c(1982L, 4L),
        frequency = 12L
    )
    regs <- create_insee_regressors(s = s)

    testthat::expect_equal(length(time(regs)), 424L)
    testthat::expect_equal(as.numeric(head(time(regs), 1L)), 1982.25)
})

test_that("create_insee_regressors uses the documented fallbacks without s", {
    regs <- create_insee_regressors()

    testthat::expect_equal(length(time(regs)), 492L)
    testthat::expect_equal(as.numeric(head(time(regs), 1L)), 1990)
})

test_that("create_insee_regressors respects explicit start/length without s", {
    regs <- create_insee_regressors(start = c(2000L, 1L), length = 24L)

    testthat::expect_equal(length(time(regs)), 24L)
    testthat::expect_equal(as.numeric(head(time(regs), 1L)), 2000)
})
