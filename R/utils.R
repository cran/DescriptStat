# Internal helpers shared by DescriptStat(), LinePlot() and CorrelationPlot().

.na_strings <- c("", "NA", "N/A", "NaN", "NULL", "#N/A", "#NUM!", "#DIV/0!")

# Convert any vector (character, factor, numeric) to a numeric vector with
# non-finite values set to NA.
.to_numeric <- function(x) {
  if (!is.numeric(x)) {
    x <- trimws(as.character(x))
    x[x %in% .na_strings] <- NA_character_
    x <- suppressWarnings(as.numeric(x))
  }
  x <- as.numeric(x)
  x[!is.finite(x)] <- NA_real_
  x
}

# Parse a Date column that may arrive as Date, POSIXct, character or factor.
.to_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x <- trimws(as.character(x))
  formats <- c("%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y", "%m/%d/%Y",
               "%d-%m-%Y", "%d.%m.%Y", "%Y%m%d")
  best <- NULL
  best_ok <- -1
  for (f in formats) {
    d <- as.Date(x, format = f)
    ok <- sum(!is.na(d))
    if (ok > best_ok) {
      best <- d
      best_ok <- ok
    }
    if (ok == sum(!is.na(x))) break
  }
  best
}

# Validate a user data frame whose first column (or a column called "Date")
# holds dates and whose remaining columns are numeric series.
# Returns list(date = Date vector, data = numeric data.frame).
.prepare_data <- function(X, arg = "X") {
  if (is.null(X)) return(NULL)
  if (is.matrix(X)) X <- as.data.frame(X, stringsAsFactors = FALSE)
  if (!is.data.frame(X)) {
    stop("'", arg, "' must be a data frame whose first column is 'Date'.",
         call. = FALSE)
  }
  X <- as.data.frame(X, stringsAsFactors = FALSE)
  if (ncol(X) < 2) {
    stop("'", arg, "' must contain a 'Date' column and at least one ",
         "numeric variable.", call. = FALSE)
  }
  date_col <- if ("Date" %in% names(X)) "Date" else names(X)[1]
  if (date_col != "Date") {
    warning("No column named 'Date' in '", arg, "'; the first column ('",
            date_col, "') is used as the date.", call. = FALSE)
  }
  dates <- .to_date(X[[date_col]])
  if (all(is.na(dates))) {
    stop("The date column of '", arg, "' could not be read as dates. ",
         "Use a format such as YYYY-MM-DD.", call. = FALSE)
  }
  vars <- setdiff(names(X), date_col)
  num <- as.data.frame(lapply(X[vars], .to_numeric), check.names = FALSE)
  names(num) <- vars
  keep <- !is.na(dates)
  if (any(!keep)) {
    warning(sum(!keep), " row(s) of '", arg, "' with unreadable dates were ",
            "dropped.", call. = FALSE)
  }
  ord <- order(dates[keep])
  list(date = dates[keep][ord],
       data = num[keep, , drop = FALSE][ord, , drop = FALSE])
}

# Guess whether a numeric data frame holds price levels rather than returns.
# Prices are (almost) always strictly positive and are far from zero relative
# to their own variability; log returns fluctuate around zero.
.looks_like_prices <- function(df) {
  flags <- vapply(df, function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3) return(NA)
    all(x > 0) && stats::median(abs(x)) > 2 * stats::sd(diff(x))
  }, logical(1))
  isTRUE(mean(flags, na.rm = TRUE) > 0.5)
}

# Human-readable period such as "2013 - 2026".
.period <- function(dates, sep = " - ") {
  y1 <- format(min(dates, na.rm = TRUE), "%Y")
  y2 <- format(max(dates, na.rm = TRUE), "%Y")
  if (y1 == y2) return(y1)
  paste0(format(min(dates, na.rm = TRUE), "%Y"), sep,
         format(max(dates, na.rm = TRUE), "%Y"))
}

# Clean object name for default titles ("SP500_Stocks_Returns").
.data_name <- function(expr) {
  nm <- paste(deparse(expr, width.cutoff = 500L), collapse = "")
  nm <- sub("\\[.*$", "", nm)
  nm <- sub("^.*\\$", "", nm)
  nm <- gsub("[`\"]", "", nm)
  if (nchar(nm) > 60 || grepl("[(\\[]", nm)) nm <- "the data"
  nm
}

# Significance stars: *** p < 0.01, ** p < 0.05, * p < 0.10 (default levels).
.stars <- function(p, levels = c(0.01, 0.05, 0.10)) {
  levels <- sort(levels)
  out <- rep("", length(p))
  ok <- !is.na(p)
  out[ok & p < levels[3]] <- "*"
  out[ok & p < levels[2]] <- "**"
  out[ok & p < levels[1]] <- "***"
  out
}

# Built-in palette of clearly distinct event colours (colour-blind aware
# Okabe-Ito colours first, then a qualitative HCL palette for long lists).
.event_palette <- function(n) {
  base <- c("#E69F00", "#56B4E9", "#009E73", "#CC79A7", "#D55E00",
            "#0072B2", "#F0E442", "#999999")
  if (n <= length(base)) return(base[seq_len(n)])
  c(base, grDevices::hcl.colors(n - length(base), palette = "Dark 3"))
}
