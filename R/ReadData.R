#' Read a prices or returns CSV file ready for DescriptStat functions
#'
#' @description
#' Reads a CSV file whose first column is \code{Date} and whose other columns
#' are prices or log returns, and returns a clean data frame: the \code{Date}
#' column is parsed (formats such as \code{2013-01-03}, \code{03/01/2013},
#' \code{01/03/2013}), all other columns are converted to numbers, and
#' spreadsheet error codes such as \code{"#N/A"}, \code{"#DIV/0!"} and
#' \code{"#NUM!"} become \code{NA}. Files are read from the working directory
#' (see \code{getwd()}) unless a full path is given.
#'
#' @param file Name of (or full path to) the CSV file.
#' @param ... Further arguments passed to \code{utils::read.csv()}.
#'
#' @return A data frame with a \code{Date} column of class \code{Date}
#'   followed by numeric columns, sorted by date.
#'
#' @seealso \code{\link{DescriptStat}}, \code{\link{LinePlot}},
#'   \code{\link{CorrelationPlot}}
#'
#' @examples
#' # Write the bundled data to a temporary CSV file, then read it back
#' f <- file.path(tempdir(), "SP500_Stocks_Returns.csv")
#' utils::write.csv(SP500_Stocks_Returns, f, row.names = FALSE)
#' returns <- ReadData(f)
#' str(returns[, 1:4])
#'
#' \dontrun{
#' # Your own files in the working directory
#' getwd()
#' prices  <- ReadData("SP500_Stocks_Prices.csv")
#' returns <- ReadData("SP500_Stocks_Returns.csv")
#' }
#' @export
ReadData <- function(file, ...) {
  if (!file.exists(file)) {
    stop("Cannot find '", file, "' in the working directory: ", getwd(),
         "\nSet the working directory to the folder containing the file ",
         "(Session > Set Working Directory in RStudio, or setwd()), ",
         "or give the full path.", call. = FALSE)
  }
  raw <- utils::read.csv(file, stringsAsFactors = FALSE, check.names = FALSE,
                         na.strings = .na_strings, ...)
  prep <- .prepare_data(raw, basename(file))
  out <- data.frame(Date = prep$date, prep$data, check.names = FALSE)
  rownames(out) <- NULL
  out
}
