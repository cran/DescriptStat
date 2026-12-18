r <- SP500_Stocks_Returns[1:800, 1:5]
p <- SP500_Stocks_Prices[1:800, 1:5]
ev <- list(start = c("2013-06-01", "2014-01-01"),
           end = c("2013-08-01", "2014-03-01"))

test_that("LinePlot builds overlay, single-series and separate layouts", {
  expect_s3_class(LinePlot(r, p), "ggplot")
  expect_s3_class(LinePlot(X = r), "ggplot")
  expect_s3_class(LinePlot(Y = p, ncol = 2), "ggplot")
  expect_s3_class(LinePlot(r, p, overlay = FALSE, vars = c("SPX", "AAPL")),
                  "ggplot")
  expect_s3_class(LinePlot(r, p, eventdates = ev,
                           eventnames = c("A", "B")), "ggplot")
})

test_that("LinePlot checks its inputs", {
  expect_error(LinePlot(), "Supply")
  expect_error(LinePlot(r, p, vars = "XYZ"), "not found")
  expect_error(LinePlot(r, p, eventdates = ev, eventnames = "A"),
               "does not match")
})

test_that("LinePlot saves to file", {
  f <- tempfile(fileext = ".png")
  LinePlot(r, p, vars = "SPX", file = f, width = 5, height = 3, dpi = 72)
  expect_true(file.exists(f))
})

test_that("CorrelationPlot handles every cell type and method", {
  for (m in c("pearson", "spearman", "kendall")) {
    expect_s3_class(CorrelationPlot(r[1:300, ], method = m), "ggplot")
  }
  g <- CorrelationPlot(r, lowertriang = "scatter2", uppertriang = "scatter1",
                       maindiag = "number", signif = TRUE, keypos = "top")
  expect_s3_class(g, "ggplot")
  expect_equal(dim(attr(g, "cor")), c(4, 4))
  expect_error(CorrelationPlot(r, colorcomb = c("blue", "red")), "three")
})
