#' Correlation heatmap with colours, numbers or scatter plots
#'
#' @description
#' Draws a correlation matrix of log returns as a heatmap. The user chooses
#' what appears on the main diagonal, in the lower triangle and in the upper
#' triangle: coloured tiles, correlation numbers (optionally with
#' significance stars), scatter plots, or scatter plots with a loess fit. A
#' footnote explaining the chosen correlation measure is added below the
#' plot.
#'
#' @param X A data frame of log returns with \code{Date} as the first column.
#' @param method Correlation measure: \code{"spearman"} (default),
#'   \code{"pearson"} or \code{"kendall"}.
#' @param main Title of the plot. Default: e.g. "Spearman Correlation Matrix
#'   for 2013 - 2026 period", followed by the data name.
#' @param maindiag What the main diagonal shows: \code{"color"} (default) or
#'   \code{"number"} (shows 1), or \code{"blank"}.
#' @param lowertriang What the lower triangle shows: \code{"color"}
#'   (default), \code{"number"}, \code{"scatter1"} (scatter only),
#'   \code{"scatter2"} (scatter and loess fit) or \code{"blank"}.
#' @param uppertriang What the upper triangle shows: \code{"number"}
#'   (default) or any option listed for \code{lowertriang}.
#' @param key Logical; show the colour key (default \code{TRUE}).
#' @param keypos Position of the key: \code{"right"} (default) or
#'   \code{"left"} give a vertical key; \code{"top"} or \code{"bottom"} give
#'   a horizontal key.
#' @param colorcomb Three diverging colours for -1, 0 and +1; the middle one
#'   should be neutral. Default \code{c("blue", "white", "red")}.
#' @param signif Significance stars on the correlation numbers. \code{NULL}
#'   or \code{FALSE} (default): none. \code{TRUE}: ***, ** and * for
#'   correlations significant at the 1\%, 5\% and 10\% levels (from
#'   \code{stats::cor.test()}). A single number such as \code{0.05} adds one
#'   * to correlations significant at that level.
#' @param digits Decimal places of the correlation numbers (default \code{2}).
#' @param textsize Size of the correlation numbers. Default: scaled to the
#'   number of variables.
#' @param labelsize Size of the variable names on the axes. Default: scaled
#'   to the number of variables.
#' @param pointsize,pointcol,pointalpha Size, colour and transparency of the
#'   points in scatter cells (defaults \code{0.05}, \code{"gray30"},
#'   \code{0.4}).
#' @param fitcol Colour of the loess line in \code{"scatter2"} cells (default
#'   \code{"red"}).
#' @param gridcol Colour of the dotted cell borders (default \code{"grey55"};
#'   \code{NA} for none).
#' @param footnote Logical; add the note describing the correlation measure
#'   (default \code{TRUE}).
#' @param file Optional output file (\code{.pdf}, \code{.png}, \code{.jpg},
#'   \code{.tiff}, \code{.svg}). Nothing is written unless \code{file} is
#'   given.
#' @param width,height Size of the saved file in inches (defaults
#'   \code{5.24} and \code{5.6}, the size of a journal page figure).
#' @param dpi Resolution of bitmap files (default \code{300}).
#'
#' @return A \code{ggplot} object (invisibly when \code{file} is given), with
#'   the correlation matrix in \code{attr(, "cor")} and, when \code{signif} is
#'   used, the p-values in \code{attr(, "pvalues")}.
#'
#' @details
#' Correlations use pairwise complete observations. In scatter cells each
#' pair of series is rescaled to its own cell (axis limits are the 0.5\% and
#' 99.5\% quantiles, so that a few extreme returns do not flatten the cloud),
#' and the loess fit is \code{stats::loess.smooth()}.
#'
#' @seealso \code{\link{DescriptStat}}, \code{\link{LinePlot}}
#'
#' @examples
#' r <- SP500_Stocks_Returns[, 1:9]
#'
#' # Default: colours below, numbers above (Spearman)
#' CorrelationPlot(r)
#'
#' # Pearson, stars on the numbers, horizontal key at the bottom
#' CorrelationPlot(r, method = "pearson", signif = TRUE, keypos = "bottom")
#'
#' # Scatter plots with loess fits below, colours above, numbers on diagonal
#' CorrelationPlot(SP500_Stocks_Returns[, 1:5], lowertriang = "scatter2",
#'                 uppertriang = "color", maindiag = "number")
#'
#' # Custom colours and no key
#' CorrelationPlot(r, colorcomb = c("darkgreen", "white", "darkorange"),
#'                 key = FALSE)
#'
#' \donttest{
#' out <- file.path(tempdir(), "Correlation_plot.pdf")
#' CorrelationPlot(SP500_Stocks_Returns, file = out)
#' }
#' @export
CorrelationPlot <- function(X,
                            method = c("spearman", "pearson", "kendall"),
                            main = NULL,
                            maindiag = c("color", "number", "blank"),
                            lowertriang = c("color", "number", "scatter1",
                                            "scatter2", "blank"),
                            uppertriang = c("number", "color", "scatter1",
                                            "scatter2", "blank"),
                            key = TRUE,
                            keypos = c("right", "left", "top", "bottom"),
                            colorcomb = c("blue", "white", "red"),
                            signif = NULL,
                            digits = 2,
                            textsize = NULL,
                            labelsize = NULL,
                            pointsize = 0.05, pointcol = "gray30",
                            pointalpha = 0.4,
                            fitcol = "red",
                            gridcol = "grey55",
                            footnote = TRUE,
                            file = NULL, width = 5.24, height = 5.6,
                            dpi = 300) {

  xname <- .data_name(substitute(X))
  method <- match.arg(tolower(method), c("spearman", "pearson", "kendall"))
  fix <- function(x) sub("colour", "color", tolower(x))
  maindiag <- match.arg(fix(maindiag), c("color", "number", "blank"))
  lowertriang <- match.arg(fix(lowertriang),
                           c("color", "number", "scatter1", "scatter2", "blank"))
  uppertriang <- match.arg(fix(uppertriang),
                           c("number", "color", "scatter1", "scatter2", "blank"))
  keypos <- match.arg(keypos)
  if (length(colorcomb) != 3) {
    stop("'colorcomb' needs three colours: negative, zero (neutral), positive.",
         call. = FALSE)
  }

  prep <- .prepare_data(X, "X")
  R <- prep$data
  ok <- vapply(R, function(x) sum(is.finite(x)) > 2 &&
                 stats::sd(x, na.rm = TRUE) > 0, logical(1))
  if (any(!ok)) {
    warning("Dropped constant or empty variable(s): ",
            paste(names(R)[!ok], collapse = ", "), call. = FALSE)
    R <- R[ok]
  }
  if (ncol(R) < 2) stop("At least two usable variables are needed.",
                        call. = FALSE)
  vars <- names(R)
  n <- length(vars)
  method_lab <- paste0(toupper(substring(method, 1, 1)), substring(method, 2))

  # ---- Correlations and p-values ---------------------------------------------------
  cm <- stats::cor(R, method = method, use = "pairwise.complete.obs")
  use_stars <- !is.null(signif) && !isFALSE(signif)
  pm <- NULL
  if (use_stars) {
    pm <- matrix(NA_real_, n, n, dimnames = list(vars, vars))
    for (i in seq_len(n - 1)) for (j in (i + 1):n) {
      p <- suppressWarnings(tryCatch(
        stats::cor.test(R[[i]], R[[j]], method = method,
                        exact = FALSE)$p.value,
        error = function(e) NA_real_))
      pm[i, j] <- pm[j, i] <- p
    }
  }
  star_fun <- function(p) {
    if (!use_stars) return(rep("", length(p)))
    if (isTRUE(signif)) return(.stars(p))
    ifelse(!is.na(p) & p < as.numeric(signif), "*", "")
  }

  # ---- Cell table (numeric positions: column j on x, row i from the top) ----------
  cells <- expand.grid(i = seq_len(n), j = seq_len(n))
  cells$x <- cells$j
  cells$y <- n + 1 - cells$i
  cells$corr <- cm[cbind(cells$i, cells$j)]
  cells$part <- ifelse(cells$i == cells$j, "diag",
                       ifelse(cells$i > cells$j, "lower", "upper"))
  cells$show <- c(diag = maindiag, lower = lowertriang,
                  upper = uppertriang)[cells$part]
  fmt <- function(v) sub("^(-?)0\\.", "\\10.",
                         formatC(v, format = "f", digits = digits))
  cells$label <- fmt(cells$corr)
  cells$label[cells$part == "diag"] <- "1"
  if (use_stars) {
    off <- cells$part != "diag"
    cells$label[off] <- paste0(cells$label[off],
                               star_fun(pm[cbind(cells$i, cells$j)][off]))
  }

  if (is.null(textsize)) textsize <- max(0.9, min(2.6, 36 / n))
  if (is.null(labelsize)) labelsize <- max(3.5, min(7, 140 / n))

  g <- ggplot2::ggplot()

  # Coloured cells
  col_cells <- cells[cells$show == "color", ]
  if (nrow(col_cells)) {
    g <- g + ggplot2::geom_tile(data = col_cells,
                                ggplot2::aes(x = .data$x, y = .data$y,
                                             fill = .data$corr),
                                width = 1, height = 1)
  }

  # Scatter cells
  sc_cells <- cells[cells$show %in% c("scatter1", "scatter2"), ]
  if (nrow(sc_cells)) {
    lims <- lapply(R, function(v) {
      q <- stats::quantile(v, c(0.005, 0.995), na.rm = TRUE)
      if (diff(q) == 0) q <- range(v, na.rm = TRUE) + c(-1, 1)
      q
    })
    resc <- function(v, q) {
      v <- (v - q[1]) / (q[2] - q[1])
      v[v < 0 | v > 1] <- NA
      0.08 + 0.84 * v - 0.5
    }
    pts <- list()
    fits <- list()
    for (k in seq_len(nrow(sc_cells))) {
      i <- sc_cells$i[k]
      j <- sc_cells$j[k]
      xs <- R[[j]]
      ys <- R[[i]]
      okk <- is.finite(xs) & is.finite(ys)
      xs <- xs[okk]
      ys <- ys[okk]
      px <- sc_cells$x[k] + resc(xs, lims[[j]])
      py <- sc_cells$y[k] + resc(ys, lims[[i]])
      pts[[k]] <- data.frame(px = px, py = py)
      if (sc_cells$show[k] == "scatter2" && length(xs) > 10) {
        lf <- tryCatch(stats::loess.smooth(xs, ys, evaluation = 40),
                       error = function(e) NULL)
        if (!is.null(lf)) {
          fits[[k]] <- data.frame(fx = sc_cells$x[k] + resc(lf$x, lims[[j]]),
                                  fy = sc_cells$y[k] + resc(lf$y, lims[[i]]),
                                  id = k)
        }
      }
    }
    pts <- do.call(rbind, pts)
    pts <- pts[stats::complete.cases(pts), ]
    g <- g + ggplot2::geom_point(data = pts,
                                 ggplot2::aes(x = .data$px, y = .data$py),
                                 size = pointsize, colour = pointcol,
                                 alpha = pointalpha, shape = 16)
    fits <- do.call(rbind, fits)
    if (!is.null(fits) && nrow(fits)) {
      fits <- fits[stats::complete.cases(fits), ]
      g <- g + ggplot2::geom_path(data = fits,
                                  ggplot2::aes(x = .data$fx, y = .data$fy,
                                               group = .data$id),
                                  colour = fitcol,
                                  linewidth = max(0.15, 0.6 * 10 / n))
    }
  }

  # Dotted grid over every cell
  if (!is.na(gridcol)) {
    g <- g + ggplot2::geom_tile(data = cells,
                                ggplot2::aes(x = .data$x, y = .data$y),
                                fill = NA, colour = gridcol,
                                linetype = "dotted", linewidth = 0.15,
                                width = 1, height = 1)
  }

  # Number cells
  num_cells <- cells[cells$show == "number", ]
  if (nrow(num_cells)) {
    g <- g + ggplot2::geom_text(data = num_cells,
                                ggplot2::aes(x = .data$x, y = .data$y,
                                             label = .data$label),
                                size = textsize, colour = "black")
  }

  # ---- Scales, title, key, footnote -------------------------------------------------
  if (is.null(main)) {
    main <- paste(method_lab, "Correlation Matrix for",
                  .period(prep$date), "period")
    if (!identical(xname, "the data")) {
      main <- paste0(main, "\n(", gsub("_", " ", xname), ")")
    }
  }
  notes <- c(
    pearson = paste("Pearson correlation measure used measures the strength",
                    "and direction of a linear relationship between two",
                    "continuous, quantitative variables."),
    spearman = paste("Spearman correlation measure used measures the strength",
                     "and direction of a monotonic relationship (where",
                     "variables tend to move in the same relative direction,",
                     "not necessarily at a constant rate/straight line) using",
                     "ranked data instead of raw values."),
    kendall = paste("Kendall correlation measure used measures the strength",
                    "of dependence between two variables by evaluating the",
                    "consistency of ordinal/relative pairings (comparing",
                    "concordant vs. discordant pairs).")
  )
  note <- notes[[method]]
  if (use_stars) {
    note <- paste(note, if (isTRUE(signif))
      "***, ** and * denote correlations significant at the 1%, 5% and 10% levels, respectively."
      else sprintf("* denotes correlations significant at the %s%% level.",
                   format(100 * as.numeric(signif))))
  }
  caption <- if (footnote) paste(strwrap(note, width = 120), collapse = "\n")
             else NULL

  vertical <- keypos %in% c("left", "right")
  has_fill <- nrow(col_cells) > 0
  g <- g +
    ggplot2::scale_fill_gradient2(
      low = colorcomb[1], mid = colorcomb[2], high = colorcomb[3],
      midpoint = 0, limits = c(-1, 1), breaks = seq(-1, 1, by = 0.2),
      labels = scales::label_number(accuracy = 0.1, style_negative = "hyphen"),
      name = paste0(method_lab, "\nCorrelation"),
      guide = if (key && has_fill) ggplot2::guide_colourbar(
        barwidth = if (vertical) grid::unit(0.35, "cm") else grid::unit(7, "cm"),
        barheight = if (vertical) grid::unit(7.5, "cm") else grid::unit(0.3, "cm"),
        ticks.colour = "white", frame.colour = NA,
        title.position = if (vertical) "top" else "left",
        title.vjust = if (vertical) 0.5 else 0.9) else "none") +
    ggplot2::scale_x_continuous(breaks = seq_len(n), labels = vars,
                                expand = c(0, 0),
                                limits = c(0.5, n + 0.5)) +
    ggplot2::scale_y_continuous(breaks = seq_len(n), labels = rev(vars),
                                expand = c(0, 0),
                                limits = c(0.5, n + 0.5)) +
    ggplot2::coord_fixed() +
    ggplot2::labs(title = main, x = NULL, y = NULL, caption = caption) +
    ggplot2::theme_minimal(base_size = 8) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 9, hjust = 0.5,
                                         colour = "black"),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(size = 5.5, hjust = 0,
                                           face = "italic", colour = "black"),
      plot.caption.position = "plot",
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, vjust = 1,
                                          colour = "black", size = labelsize),
      axis.text.y = ggplot2::element_text(colour = "black", size = labelsize),
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.3),
      axis.ticks.length = grid::unit(1.5, "pt"),
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(colour = "black", fill = NA,
                                           linewidth = 0.5),
      legend.position = keypos,
      legend.title = ggplot2::element_text(size = 5.5),
      legend.text = ggplot2::element_text(size = 4.5),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(10, 10, 10, 10))

  attr(g, "cor") <- cm
  if (use_stars) attr(g, "pvalues") <- pm

  if (!is.null(file)) {
    ggplot2::ggsave(file, g, width = width, height = height, units = "in",
                    dpi = dpi, bg = "white")
    message("Plot saved to: ", normalizePath(file, mustWork = FALSE))
    return(invisible(g))
  }
  g
}
