#' S&P 500 index and stock prices, 2013-2026
#'
#' Daily closing prices of the S&P 500 index (SPX) and 30 large S&P 500
#' stocks from technology, industrials and banking, 3 January 2013 to
#' 30 October 2026.
#'
#' @format A data frame with 3,478 rows and 32 columns:
#' \describe{
#'   \item{Date}{Trading date (class \code{Date}).}
#'   \item{SPX}{S&P 500 index level.}
#'   \item{AAPL, MSFT, NVDA, ORCL, CSCO, ADBE, INTC, QCOM}{Technology stocks.}
#'   \item{CAT, HON, GE, UNP, LMT, RTX, DE, UPS, MMM, BA, ETN, EMR}{Industrial
#'     stocks.}
#'   \item{JPM, BAC, WFC, C, USB, PNC, TFC, FITB, MTB, KEY}{Bank stocks.}
#' }
#' @source \url{https://github.com/Ntare2013/SP500_Stocks_Prices_Returns}
#'   (file \code{SP500_Stocks_Prices.csv}).
#' @seealso \code{\link{SP500_Stocks_Returns}}
#' @examples
#' head(SP500_Stocks_Prices[, 1:6])
"SP500_Stocks_Prices"

#' S&P 500 index and stock log returns, 2013-2026
#'
#' Daily log returns of the S&P 500 index (SPX) and the same 30 stocks as
#' \code{\link{SP500_Stocks_Prices}}, 3 January 2013 to 30 October 2026.
#'
#' @format A data frame with 3,478 rows and 32 columns: \code{Date} (class
#'   \code{Date}) followed by the log returns of SPX, AAPL, MSFT, NVDA, ORCL,
#'   CSCO, ADBE, INTC, QCOM, CAT, HON, GE, UNP, LMT, RTX, DE, UPS, MMM, BA,
#'   ETN, EMR, JPM, BAC, WFC, C, USB, PNC, TFC, FITB, MTB and KEY.
#' @source \url{https://github.com/Ntare2013/SP500_Stocks_Prices_Returns}
#'   (file \code{SP500_Stocks_Returns.csv}).
#' @seealso \code{\link{SP500_Stocks_Prices}}
#' @examples
#' summary(SP500_Stocks_Returns$SPX)
"SP500_Stocks_Returns"
