#' Descriptive statistics and diagnostic tests in one table
#'
#' @description
#' Computes, for every variable in a data frame of log returns, the usual
#' descriptive statistics (from \code{fBasics::basicStats()}) together with the
#' Jarque-Bera (JB) normality test, the Ljung-Box (LB) autocorrelation test and
#' the Augmented Dickey-Fuller (ADF) stationarity test, and returns them as one
#' publication-ready table. Significance stars are attached to the test
#' statistics automatically, so the researcher no longer has to inspect each
#' p-value by hand.
#'
#' @param X A data frame of log returns (or prices) whose first column is
#'   \code{Date}; every other column is one variable (asset). Character
#'   columns, spreadsheet error codes such as \code{"#N/A"} and non-finite
#'   values are converted to \code{NA} and excluded variable by variable.
#' @param signif The level of significance used to state the conclusion of
#'   the ADF, LB and JB tests (default \code{0.05}). It is used for the
#'   \code{decision} columns, the console summary and the table notes.
#' @param stats Character vector of the descriptive statistics to report, in
#'   the order wanted. Any row name of \code{fBasics::basicStats()} may be
#'   used: \code{"nobs"}, \code{"NAs"}, \code{"Minimum"}, \code{"Maximum"},
#'   \code{"1. Quartile"}, \code{"3. Quartile"}, \code{"Mean"},
#'   \code{"Median"}, \code{"Sum"}, \code{"SE Mean"}, \code{"LCL Mean"},
#'   \code{"UCL Mean"}, \code{"Variance"}, \code{"Stdev"}, \code{"Skewness"},
#'   \code{"Kurtosis"}. Use \code{"all"} for every statistic. The default
#'   reproduces the classic table: Mean, Median, Sum, Variance, Stdev,
#'   Skewness and Kurtosis (excess kurtosis).
#' @param tests Which diagnostic tests to report; any of \code{"JB"},
#'   \code{"LB"} and \code{"ADF"} (default: all three).
#' @param lags Number of lags for the Ljung-Box test (default \code{10}).
#' @param adf.k Lag order of the ADF test. \code{NULL} (default) uses the
#'   \code{tseries::adf.test()} default, \code{trunc((n - 1)^(1/3))}.
#' @param stars Three p-value cut-offs for the significance stars ***, ** and
#'   * (default \code{c(0.01, 0.05, 0.10)}).
#' @param decision Logical. If \code{TRUE}, adds the columns \code{Normal},
#'   \code{Autocorrelated} and \code{Stationary} ("Yes"/"No") giving each
#'   test's conclusion at level \code{signif}. Default \code{FALSE}.
#' @param datatype One of \code{"auto"} (default), \code{"returns"} or
#'   \code{"prices"}. With \code{"auto"} the function detects price data
#'   (strictly positive, trending levels). For prices the JB, LB and ADF tests
#'   are left out and a warning is given, because these tests assume
#'   stationary returns.
#' @param digits Number of decimal places shown (default \code{4}).
#' @param main Title (caption) of the table. Defaults to
#'   "Descriptive Statistics and Diagnostic Tests for" followed by the name of
#'   \code{X}.
#' @param firstcol Heading of the first column (default \code{"Asset"}).
#' @param footnote Logical; add the explanatory notes below the HTML table
#'   (default \code{TRUE}).
#' @param view Logical. If \code{TRUE} (default in interactive sessions) the
#'   formatted HTML table is shown in the RStudio Viewer.
#' @param file Optional file name. A name ending in \code{.html} saves the
#'   formatted table; a name ending in \code{.csv} saves the table as CSV
#'   (opens in Excel). Nothing is written unless \code{file} is given.
#'
#' @return An object of class \code{c("DescriptStat", "data.frame")}: one row
#'   per variable, holding the requested statistics (numeric) and the test
#'   statistics with stars (character). Extra information is stored as
#'   attributes: \code{pvalues} (numeric p-values), \code{missing} (a
#'   missing-value report), \code{kable} (the formatted
#'   \code{kableExtra} table), \code{signif} and \code{datatype}. Use
#'   \code{as.data.frame()} to drop the class.
#'
#' @details
#' \strong{Tests.} JB uses \code{tseries::jarque.bera.test()} (H0: normality);
#' LB uses \code{stats::Box.test(type = "Ljung-Box")} (H0: no autocorrelation
#' up to \code{lags}); ADF uses \code{tseries::adf.test(alternative =
#' "stationary")} (H0: unit root). Because \code{adf.test()} interpolates its
#' p-value from the Dickey-Fuller tables and truncates it at 0.01, a reported
#' p-value of 0.01 means p <= 0.01 and is given three stars.
#'
#' \strong{Missing data.} Missing and non-finite observations are removed
#' separately for each variable before any statistic or test is computed; a
#' report is kept in \code{attr(result, "missing")}.
#'
#' @references
#' Jarque, C.M. and Bera, A.K. (1987) 'A test for normality of observations and
#' regression residuals', \emph{International Statistical Review}, 55(2),
#' pp. 163-172.
#'
#' Ljung, G.M. and Box, G.E.P. (1978) 'On a measure of lack of fit in time
#' series models', \emph{Biometrika}, 65(2), pp. 297-303.
#'
#' Said, S.E. and Dickey, D.A. (1984) 'Testing for unit roots in
#' autoregressive-moving average models of unknown order', \emph{Biometrika},
#' 71(3), pp. 599-607.
#'
#' Wuertz, D., Setz, T. and Chalabi, Y. (2022) \emph{fBasics: Rmetrics -
#' Markets and Basic Statistics}. R package.
#'
#' Trapletti, A. and Hornik, K. (2024) \emph{tseries: Time Series Analysis and
#' Computational Finance}. R package version 0.10-56.
#'
#' @seealso \code{\link{LinePlot}}, \code{\link{CorrelationPlot}},
#'   \code{\link{ReadData}}
#'
#' @examples
#' # Five stocks keep the example fast
#' tab <- DescriptStat(SP500_Stocks_Returns[, 1:6], view = FALSE)
#' tab
#'
#' # Every basicStats() statistic, test conclusions at the 1% level
#' DescriptStat(SP500_Stocks_Returns[, 1:4], signif = 0.01,
#'              stats = "all", decision = TRUE, view = FALSE)
#'
#' # Prices are detected: tests are dropped with a warning
#' DescriptStat(SP500_Stocks_Prices[, 1:4], view = FALSE)
#'
#' \donttest{
#' # Full table, shown in the Viewer and saved as HTML in a temporary folder
#' out <- file.path(tempdir(), "Table1.html")
#' DescriptStat(SP500_Stocks_Returns, file = out)
#' }
#' @export
DescriptStat <- function(X,
                         signif = 0.05,
                         stats = c("Mean", "Median", "Sum", "Variance",
                                   "Stdev", "Skewness", "Kurtosis"),
                         tests = c("JB", "LB", "ADF"),
                         lags = 10,
                         adf.k = NULL,
                         stars = c(0.01, 0.05, 0.10),
                         decision = FALSE,
                         datatype = c("auto", "returns", "prices"),
                         digits = 4,
                         main = NULL,
                         firstcol = "Asset",
                         footnote = TRUE,
                         view = interactive(),
                         file = NULL) {

  xname <- .data_name(substitute(X))
  datatype <- match.arg(datatype)
  if (!is.numeric(signif) || length(signif) != 1 || signif <= 0 || signif >= 1) {
    stop("'signif' must be a single number between 0 and 1, e.g. 0.05.",
         call. = FALSE)
  }
  if (length(stars) != 3 || any(stars <= 0 | stars >= 1)) {
    stop("'stars' must be three p-value cut-offs, e.g. c(0.01, 0.05, 0.10).",
         call. = FALSE)
  }
  stars <- sort(stars)
  tests <- if (length(tests) == 0) character(0) else
    match.arg(toupper(tests), c("JB", "LB", "ADF"), several.ok = TRUE)

  prep <- .prepare_data(X, "X")
  dat <- prep$data
  assets <- names(dat)

  # ---- Returns or prices? ---------------------------------------------------
  is_prices <- switch(datatype,
                      prices = TRUE,
                      returns = FALSE,
                      auto = .looks_like_prices(dat))
  if (is_prices) {
    warning("Prices data is generally non-stationary. You need stationary ",
            "returns data to obtain LB, ADF and JB statistics, as assumed by ",
            "these tests", call. = FALSE)
    tests <- character(0)
  }

  # ---- Missing-data audit ---------------------------------------------------
  missing_report <- data.frame(
    Variable = assets,
    Observations = nrow(dat),
    Valid = vapply(dat, function(x) sum(is.finite(x)), integer(1)),
    Missing = vapply(dat, function(x) sum(!is.finite(x)), integer(1)),
    row.names = NULL, stringsAsFactors = FALSE
  )

  # ---- Descriptive statistics (fBasics::basicStats per variable) -----------
  all_stats <- c("nobs", "NAs", "Minimum", "Maximum", "1. Quartile",
                 "3. Quartile", "Mean", "Median", "Sum", "SE Mean",
                 "LCL Mean", "UCL Mean", "Variance", "Stdev", "Skewness",
                 "Kurtosis")
  if (identical(stats, "all")) stats <- all_stats
  bad <- setdiff(stats, all_stats)
  if (length(bad)) {
    stop("Unknown statistic(s): ", paste(bad, collapse = ", "),
         ". Choose from: ", paste(all_stats, collapse = ", "), call. = FALSE)
  }

  BS <- matrix(NA_real_, nrow = length(assets), ncol = length(stats),
               dimnames = list(assets, stats))
  for (a in assets) {
    x_all <- dat[[a]]
    x <- x_all[is.finite(x_all)]
    if (length(x) < 2) {
      warning("Fewer than two valid observations for ", a,
              "; its statistics are NA.", call. = FALSE)
      next
    }
    bs <- tryCatch(fBasics::basicStats(x), error = function(e) {
      warning("basicStats failed for ", a, ": ", conditionMessage(e),
              call. = FALSE)
      NULL
    })
    if (is.null(bs)) next
    vals <- stats::setNames(as.numeric(bs[, 1]), rownames(bs))
    vals["NAs"] <- sum(!is.finite(x_all))
    vals["nobs"] <- length(x_all)
    BS[a, ] <- vals[stats]
  }

  table <- data.frame(Asset = assets, BS, check.names = FALSE,
                      row.names = NULL, stringsAsFactors = FALSE)

  # ---- Diagnostic tests -----------------------------------------------------
  run_test <- function(x, test) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (length(unique(x)) < 2) return(c(stat = NA_real_, p = NA_real_))
    res <- tryCatch({
      tt <- switch(
        test,
        JB = if (n >= 3) tseries::jarque.bera.test(x),
        LB = if (n > lags) stats::Box.test(x, lag = lags, type = "Ljung-Box"),
        ADF = if (n >= 20) {
          if (is.null(adf.k)) {
            suppressWarnings(tseries::adf.test(x, alternative = "stationary"))
          } else {
            suppressWarnings(tseries::adf.test(x, alternative = "stationary",
                                               k = adf.k))
          }
        }
      )
      if (is.null(tt)) c(stat = NA_real_, p = NA_real_) else
        c(stat = unname(as.numeric(tt$statistic)),
          p = as.numeric(tt$p.value))
    }, error = function(e) {
      warning(test, " test failed: ", conditionMessage(e), call. = FALSE)
      c(stat = NA_real_, p = NA_real_)
    })
    res
  }

  pvalues <- data.frame(Asset = assets, row.names = NULL,
                        stringsAsFactors = FALSE)
  for (tt in tests) {
    res <- t(vapply(assets, function(a) run_test(dat[[a]], tt),
                    c(stat = 0, p = 0)))
    p <- res[, "p"]
    p_star <- p
    # adf.test truncates its p-value at 0.01 (= "p <= 0.01"): give it ***.
    if (tt == "ADF") p_star[!is.na(p) & p <= 0.01] <- stars[1] / 2
    table[[tt]] <- ifelse(is.na(res[, "stat"]), NA_character_,
                          paste0(formatC(res[, "stat"], format = "f",
                                         digits = digits),
                                 .stars(p_star, stars)))
    pvalues[[tt]] <- unname(p)
  }

  if (decision && length(tests)) {
    lab <- c(JB = "Normal", LB = "Autocorrelated", ADF = "Stationary")
    for (tt in tests) {
      p <- pvalues[[tt]]
      rej <- !is.na(p) & p < signif
      if (tt == "ADF") rej <- !is.na(p) & p <= max(signif, 0.01)
      ans <- switch(tt,
                    JB = ifelse(rej, "No", "Yes"),
                    LB = ifelse(rej, "Yes", "No"),
                    ADF = ifelse(rej, "Yes", "No"))
      ans[is.na(p)] <- NA_character_
      table[[lab[[tt]]]] <- ans
    }
  }
  names(table)[1] <- firstcol

  # ---- Formatted kableExtra table --------------------------------------------
  if (is.null(main)) {
    main <- paste("Descriptive Statistics and Diagnostic Tests for", xname)
  }
  notes <- c(
    if (length(tests))
      sprintf("***, ** and * denote p-values below %s, %s and %s, respectively.",
              format(stars[1], nsmall = 2), format(stars[2], nsmall = 2),
              format(stars[3], nsmall = 2)),
    if ("JB" %in% tests) "JB denotes the Jarque-Bera normality test.",
    if ("LB" %in% tests)
      sprintf("LB denotes the Ljung-Box test with %d lags.", as.integer(lags)),
    if ("ADF" %in% tests)
      "ADF denotes the Augmented Dickey-Fuller test (p-values <= 0.01 shown as ***).",
    if (decision && length(tests))
      sprintf("Test conclusions are stated at the %s%% level of significance.",
              format(100 * signif)),
    if (is_prices)
      "Prices data: JB, LB and ADF tests are omitted because they require stationary returns.",
    if ("Kurtosis" %in% stats) "Kurtosis is excess kurtosis.",
    "Date is excluded from all calculations.",
    "Missing and non-finite observations are excluded from each statistic/test.",
    "Descriptive statistics are calculated using fBasics::basicStats()."
  )
  kab <- knitr::kable(table, format = "html", digits = digits,
                      caption = main, align = "c", row.names = FALSE,
                      escape = TRUE)
  kab <- kableExtra::kable_styling(
    kab, bootstrap_options = c("striped", "hover", "condensed", "responsive"),
    full_width = TRUE, position = "center")
  if (footnote) {
    kab <- kableExtra::footnote(kab, general = paste(notes, collapse = " "),
                                general_title = "Notes: ")
  }

  # ---- Optional export -------------------------------------------------------
  if (!is.null(file)) {
    ext <- tolower(tools::file_ext(file))
    if (ext == "csv") {
      utils::write.csv(table, file, row.names = FALSE, na = "")
    } else if (ext %in% c("html", "htm")) {
      kableExtra::save_kable(kab, file = file, self_contained = TRUE)
    } else {
      stop("'file' must end in .html or .csv.", call. = FALSE)
    }
    message("Table saved to: ", normalizePath(file, mustWork = FALSE))
  }
  if (isTRUE(view)) print(kab)

  structure(table,
            class = c("DescriptStat", "data.frame"),
            pvalues = pvalues,
            missing = missing_report,
            kable = kab,
            signif = signif,
            stars = stars,
            tests = tests,
            datatype = if (is_prices) "prices" else "returns",
            digits = digits,
            notes = notes,
            main = main)
}

#' @export
print.DescriptStat <- function(x, ...) {
  cat(attr(x, "main"), "\n\n", sep = "")
  df <- as.data.frame(x)
  num <- vapply(df, is.numeric, logical(1))
  d <- attr(x, "digits")
  df[num] <- lapply(df[num], function(v)
    ifelse(is.na(v), NA_character_,
           formatC(v, format = "f",
                   digits = if (all(v == round(v), na.rm = TRUE)) 0 else d)))
  print(df, row.names = FALSE, ...)
  tests <- attr(x, "tests")
  pv <- attr(x, "pvalues")
  s <- attr(x, "signif")
  if (length(tests)) {
    cat("\nAt the ", format(100 * s), "% level of significance:\n", sep = "")
    n <- nrow(pv)
    if ("JB" %in% tests)
      cat(sprintf("  JB : normality rejected for %d of %d variables\n",
                  sum(pv$JB < s, na.rm = TRUE), n))
    if ("LB" %in% tests)
      cat(sprintf("  LB : autocorrelation detected for %d of %d variables\n",
                  sum(pv$LB < s, na.rm = TRUE), n))
    if ("ADF" %in% tests)
      cat(sprintf("  ADF: stationarity supported for %d of %d variables\n",
                  sum(pv$ADF <= max(s, 0.01), na.rm = TRUE), n))
  }
  cat("\nNotes:", paste(attr(x, "notes"), collapse = " "), "\n")
  invisible(x)
}

#' @export
as.data.frame.DescriptStat <- function(x, ...) {
  attributes(x)[c("pvalues", "missing", "kable", "signif", "stars", "tests",
                  "datatype", "digits", "notes", "main")] <- NULL
  class(x) <- "data.frame"
  x
}
