## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.align = "center",
                      dpi = 96)

## -----------------------------------------------------------------------------
library(DescriptStat)
dim(SP500_Stocks_Returns)
head(SP500_Stocks_Returns[, 1:6], 3)

## ----eval = FALSE-------------------------------------------------------------
#  getwd()
#  returns <- ReadData("SP500_Stocks_Returns.csv")
#  prices  <- ReadData("SP500_Stocks_Prices.csv")

## -----------------------------------------------------------------------------
tab <- DescriptStat(SP500_Stocks_Returns[, 1:9], view = FALSE)
tab

## -----------------------------------------------------------------------------
DescriptStat(SP500_Stocks_Returns[, 1:5], signif = 0.01, decision = TRUE,
             view = FALSE)

## ----eval = FALSE-------------------------------------------------------------
#  DescriptStat(SP500_Stocks_Returns, file = "Table1.html")   # formatted
#  DescriptStat(SP500_Stocks_Returns, file = "Table1.csv")    # opens in Excel

## -----------------------------------------------------------------------------
DescriptStat(SP500_Stocks_Prices[, 1:4], view = FALSE)

## ----fig.width = 7.5, fig.height = 4.6----------------------------------------
events <- list(start = c("2015-06-12", "2018-10-01", "2020-01-02",
                         "2022-02-24"),
               end   = c("2016-02-28", "2018-12-24", "2020-06-30",
                         "2022-05-24"))
LinePlot(SP500_Stocks_Returns, SP500_Stocks_Prices,
         vars = c("SPX", "AAPL", "JPM", "BA"),
         eventdates = events,
         eventnames = c("Chinese Stock Market Crash",
                        "Global Stock Market Sell-off",
                        "COVID-19 Pandemic", "Russian Invasion of Ukraine"),
         keytitle = "Crises")

## ----eval = FALSE-------------------------------------------------------------
#  LinePlot(SP500_Stocks_Returns, SP500_Stocks_Prices, ncol = 2,
#           eventdates = events, eventnames = c("China", "Sell-off",
#                                               "COVID-19", "Ukraine"),
#           file = "LinePlot.pdf")

## ----fig.width = 6, fig.height = 6.2------------------------------------------
CorrelationPlot(SP500_Stocks_Returns[, 1:12])

## ----fig.width = 6, fig.height = 6.2------------------------------------------
CorrelationPlot(SP500_Stocks_Returns[, 1:7], method = "pearson",
                lowertriang = "scatter2", signif = TRUE, keypos = "bottom")

