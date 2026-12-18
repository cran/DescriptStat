r <- SP500_Stocks_Returns[1:600, 1:5]
p <- SP500_Stocks_Prices[1:600, 1:5]

test_that("DescriptStat returns one row per asset with tests", {
  tab <- DescriptStat(r, view = FALSE)
  expect_s3_class(tab, "DescriptStat")
  expect_equal(nrow(tab), 4)
  expect_true(all(c("Asset", "Mean", "Kurtosis", "JB", "LB", "ADF") %in%
                    names(tab)))
  expect_true(all(grepl("\\*", tab$JB)))
  expect_equal(names(attr(tab, "pvalues")), c("Asset", "JB", "LB", "ADF"))
})

test_that("prices are detected and tests dropped with a warning", {
  expect_warning(tab <- DescriptStat(p, view = FALSE), "non-stationary")
  expect_false(any(c("JB", "LB", "ADF") %in% names(tab)))
})

test_that("decision columns follow signif", {
  tab <- DescriptStat(r, decision = TRUE, view = FALSE)
  expect_true(all(c("Normal", "Autocorrelated", "Stationary") %in% names(tab)))
  expect_true(all(tab$Stationary == "Yes"))
})

test_that("missing values and spreadsheet errors are handled", {
  r2 <- r
  r2$SPX <- as.character(r2$SPX)
  r2$SPX[1:5] <- "#N/A"
  tab <- DescriptStat(r2, stats = "all", view = FALSE)
  expect_equal(tab$NAs[tab$Asset == "SPX"], 5)
})

test_that("files are written only on request", {
  f <- tempfile(fileext = ".csv")
  DescriptStat(r, view = FALSE, file = f)
  expect_true(file.exists(f))
})
