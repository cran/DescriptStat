#' Publication-quality line plots of returns and prices with event shading
#'
#' @description
#' Draws one panel per variable and stacks the panels in one or more columns.
#' In each panel the returns (\code{X}) and prices (\code{Y}) are overlaid on
#' a dual y-axis: returns on the left axis, prices on the right axis. Shaded
#' event periods (crises, policy changes, wars, ...) can be added to every
#' panel, with a colour key at the bottom. Either \code{X} or \code{Y} may be
#' omitted to plot returns only or prices only.
#'
#' @param X A data frame of log returns with \code{Date} as the first column.
#'   May be \code{NULL} if \code{Y} is given.
#' @param Y A data frame of asset prices with \code{Date} as the first column.
#'   May be \code{NULL} if \code{X} is given.
#' @param vars Optional character vector of variable names (or column
#'   numbers, counting \code{Date} as column 1) to plot. Default: every
#'   variable common to \code{X} and \code{Y}.
#' @param ncol Number of columns of stacked panels (default \code{1}). The
#'   reference figure with 31 variables uses \code{ncol = 2}.
#' @param overlay Logical. \code{TRUE} (default) overlays returns and prices
#'   in one panel with a dual axis. \code{FALSE} draws the returns panel and
#'   the price panel of each variable one above the other.
#' @param rlty,plty Line types of the returns and prices lines (default
#'   \code{1}, solid).
#' @param rlwd,plwd Line widths of the returns and prices lines (default
#'   \code{0.35}).
#' @param rcol,pcol Colours of the returns and prices lines (defaults
#'   \code{"gray70"} and \code{"red"}).
#' @param eventdates Event periods, given as
#'   \code{list(start = c(...), end = c(...))} or a data frame with columns
#'   \code{start} and \code{end}, dates as \code{"YYYY-MM-DD"}. Default
#'   \code{NULL} (no events).
#' @param eventnames Names of the events, in the same order as
#'   \code{eventdates}. Shown in the key.
#' @param eventcol Colour(s) of the event shading: one colour for all events
#'   (default \code{"lightblue"} when \code{eventnames} is not given), a vector
#'   with one colour per event, or \code{"random"} to draw distinct colours
#'   with \code{randomcoloR::distinctColorPalette()} (if installed). When
#'   \code{eventnames} are given and \code{eventcol} is \code{NULL}, a built-in
#'   palette of clearly distinct colours is used.
#' @param eventalpha Transparency of the event shading, 0-1 (default
#'   \code{0.32}).
#' @param xlab Label of the x-axis. Default \code{NULL} gives \code{"Years"}
#'   when \code{xticktype = "years"} and \code{"Date"} otherwise.
#' @param lefty,righty Labels of the left and right y-axes (defaults
#'   \code{"Returns"} and \code{"Prices"}). They are written once per column,
#'   centred vertically on the figure. Use \code{NULL} to omit.
#' @param main Title of the plot. By default it is built from the name of the
#'   prices data (or returns data) and the sample period.
#' @param xtickformat Date format of the x-axis tick labels, e.g. \code{"\%Y"}
#'   (default), \code{"\%Y-\%m"}, \code{"\%b \%Y"}, \code{"\%Y-\%m-\%d"}. See
#'   \code{\link[base]{strptime}}.
#' @param xticktype Unit of the spacing between x-axis ticks: \code{"years"}
#'   (default), \code{"quarters"}, \code{"months"}, \code{"weeks"},
#'   \code{"days"}.
#' @param xtickgap Number of \code{xticktype} units between x-axis tick
#'   labels (default \code{1}, i.e. one label per year).
#' @param xticktilt Angle (degrees) of the x-axis tick labels (default
#'   \code{0}; use \code{45} or \code{90} for crowded axes).
#' @param ytickgap Approximate number of tick labels on each y-axis (default
#'   \code{4}).
#' @param majorgrid,minorgrid Logical; draw major / minor grid lines (default
#'   \code{TRUE}).
#' @param majorgridtype,minorgridtype Line types of the grids (default
#'   \code{"dotted"}).
#' @param majorgridcol,minorgridcol Colours of the grids (defaults
#'   \code{"gray80"} and \code{"gray90"}).
#' @param key Logical; show the event key. Default \code{NULL}: the key is
#'   shown whenever events with names and more than one colour are drawn.
#' @param keyloc Position of the key: \code{"bottom"} (default) or
#'   \code{"top"}.
#' @param keynrow,keyncol Number of rows / columns in the key (default:
#'   chosen automatically).
#' @param keytitle Title of the key (default \code{"Events"}).
#' @param keycol Colours of the key swatches. Default \code{NULL} uses the
#'   event colours so that the key matches the shading.
#' @param textsize Base text size in points for axis labels (default
#'   \code{6}). Panel names, tick labels and titles scale with it.
#' @param file Optional output file (\code{.pdf}, \code{.png}, \code{.jpg},
#'   \code{.tiff} or \code{.svg}). Nothing is written unless \code{file} is
#'   given.
#' @param width,height Size of the saved file in inches. Defaults depend on
#'   the number of panels and columns.
#' @param dpi Resolution of bitmap files (default \code{300}).
#'
#' @return A \code{ggplot}/\code{cowplot} object (invisibly when \code{file}
#'   is given). Print it to draw the figure, or save it with
#'   \code{ggplot2::ggsave()}.
#'
#' @details
#' Returns and prices have different units. For the overlay, prices are
#' linearly mapped onto the returns axis and the right-hand axis reverses
#' the mapping, so it shows the original price values; no prices or returns
#' are recalculated. Only dates present in both \code{X} and \code{Y} are
#' plotted. For a large figure, open a big graphics device first (e.g.
#' \code{dev.new(width = 15, height = 17.5)}) or, better, save to a file
#' with \code{file =}.
#'
#' @references
#' Wickham, H. (2016) \emph{ggplot2: Elegant Graphics for Data Analysis}. New
#' York: Springer-Verlag.
#'
#' Pedersen, T.L. (2024) \emph{patchwork: The Composer of Plots}. R package
#' version 1.2.0.
#'
#' Wilke, C.O. (2020) \emph{cowplot: Streamlined Plot Theme and Plot
#' Annotations for 'ggplot2'}. R package version 1.1.1.
#'
#' @seealso \code{\link{DescriptStat}}, \code{\link{CorrelationPlot}}
#'
#' @examples
#' # Two stocks, no events
#' LinePlot(SP500_Stocks_Returns[, c("Date", "AAPL", "MSFT")],
#'          SP500_Stocks_Prices[, c("Date", "AAPL", "MSFT")])
#'
#' # Events with names and their own colours, key at the bottom
#' ev <- list(start = c("2015-06-12", "2020-01-02", "2022-02-24"),
#'            end   = c("2016-02-28", "2020-06-30", "2022-05-24"))
#' LinePlot(SP500_Stocks_Returns, SP500_Stocks_Prices,
#'          vars = c("SPX", "AAPL", "JPM"),
#'          eventdates = ev,
#'          eventnames = c("Chinese Stock Market Crash", "COVID-19 Pandemic",
#'                         "Russian Invasion of Ukraine"),
#'          main = "S&P 500 prices and returns")
#'
#' # Prices only, monthly ticks for one year
#' p <- SP500_Stocks_Prices[SP500_Stocks_Prices$Date >= as.Date("2020-01-01") &
#'                          SP500_Stocks_Prices$Date <= as.Date("2020-12-31"),
#'                          c("Date", "SPX")]
#' LinePlot(Y = p, xticktype = "months", xtickgap = 2, xtickformat = "%b %Y")
#'
#' \donttest{
#' # All 31 variables in two columns, saved as a PDF
#' out <- file.path(tempdir(), "LinePlot.pdf")
#' LinePlot(SP500_Stocks_Returns, SP500_Stocks_Prices, ncol = 2,
#'          eventdates = ev, eventnames = c("China crash", "COVID-19",
#'                                          "Ukraine"), file = out)
#' }
#' @export
LinePlot <- function(X = NULL, Y = NULL,
                     vars = NULL,
                     ncol = 1,
                     overlay = TRUE,
                     rlty = 1, plty = 1,
                     rlwd = 0.35, plwd = 0.35,
                     rcol = "gray70", pcol = "red",
                     eventdates = NULL, eventnames = NULL, eventcol = NULL,
                     eventalpha = 0.32,
                     xlab = NULL,
                     lefty = "Returns", righty = "Prices",
                     main = NULL,
                     xtickformat = "%Y", xticktype = "years", xtickgap = 1,
                     xticktilt = 0,
                     ytickgap = 4,
                     majorgrid = TRUE, majorgridtype = "dotted",
                     majorgridcol = "gray80",
                     minorgrid = TRUE, minorgridtype = "dotted",
                     minorgridcol = "gray90",
                     key = NULL, keyloc = c("bottom", "top"),
                     keynrow = NULL, keyncol = NULL,
                     keytitle = "Events", keycol = NULL,
                     textsize = 6,
                     file = NULL, width = NULL, height = NULL, dpi = 300) {

  xname <- if (!is.null(substitute(X))) .data_name(substitute(X)) else NULL
  yname <- if (!is.null(substitute(Y))) .data_name(substitute(Y)) else NULL
  keyloc <- match.arg(keyloc)
  if (is.null(X) && is.null(Y)) {
    stop("Supply returns (X), prices (Y) or both.", call. = FALSE)
  }
  has_r <- !is.null(X)
  has_p <- !is.null(Y)

  # ---- Data -------------------------------------------------------------------
  rx <- .prepare_data(X, "X")
  py <- .prepare_data(Y, "Y")
  if (has_r && has_p) {
    common <- intersect(names(rx$data), names(py$data))
    if (!length(common)) {
      stop("X and Y have no variable names in common.", call. = FALSE)
    }
  } else {
    common <- names((if (has_r) rx else py)$data)
  }
  if (!is.null(vars)) {
    if (is.numeric(vars)) {
      src <- if (has_p) Y else X
      vars <- names(src)[vars]
      vars <- setdiff(vars, "Date")
    }
    miss <- setdiff(vars, common)
    if (length(miss)) {
      stop("Variable(s) not found",
           if (has_r && has_p) " in both X and Y", ": ",
           paste(miss, collapse = ", "), call. = FALSE)
    }
  } else {
    vars <- common
  }

  if (has_r && has_p) {
    r_df <- data.frame(Date = rx$date, rx$data[vars], check.names = FALSE)
    p_df <- data.frame(Date = py$date, py$data[vars], check.names = FALSE)
    names(r_df)[-1] <- paste0(vars, "\u0001r")
    names(p_df)[-1] <- paste0(vars, "\u0001p")
    dat <- dplyr::inner_join(p_df, r_df, by = "Date")
    dat <- dplyr::arrange(dat, .data$Date)
    if (!nrow(dat)) stop("X and Y share no dates.", call. = FALSE)
  } else if (has_r) {
    dat <- data.frame(Date = rx$date, rx$data[vars], check.names = FALSE)
    names(dat)[-1] <- paste0(vars, "\u0001r")
  } else {
    dat <- data.frame(Date = py$date, py$data[vars], check.names = FALSE)
    names(dat)[-1] <- paste0(vars, "\u0001p")
  }
  xlim <- range(dat$Date, na.rm = TRUE)

  # ---- Events -----------------------------------------------------------------
  events <- NULL
  show_key <- FALSE
  if (!is.null(eventdates)) {
    if (is.data.frame(eventdates) || is.list(eventdates)) {
      st <- eventdates[["start"]]
      en <- eventdates[["end"]]
    } else {
      stop("'eventdates' must be list(start = ..., end = ...).", call. = FALSE)
    }
    if (is.null(st) || is.null(en) || length(st) != length(en)) {
      stop("'eventdates' needs 'start' and 'end' vectors of equal length.",
           call. = FALSE)
    }
    events <- data.frame(start = .to_date(st), end = .to_date(en))
    if (anyNA(events)) stop("Some event dates could not be read.", call. = FALSE)
    if (any(events$end < events$start)) {
      stop("Every event 'end' date must be on or after its 'start' date.",
           call. = FALSE)
    }
    nev <- nrow(events)
    if (is.null(eventnames)) {
      eventnames <- paste0("Event ", seq_len(nev), " (",
                           format(events$start, "%b %Y"), ")")
      named <- FALSE
    } else {
      named <- TRUE
    }
    if (length(eventnames) != nev) {
      stop("Number of eventnames (", length(eventnames), ") does not match ",
           "number of events (", nev, ").", call. = FALSE)
    }
    if (anyDuplicated(eventnames)) eventnames <- make.unique(eventnames, " ")
    if (is.null(eventcol)) {
      eventcol <- if (named) .event_palette(nev) else "lightblue"
    } else if (identical(eventcol, "random")) {
      if (requireNamespace("randomcoloR", quietly = TRUE)) {
        eventcol <- randomcoloR::distinctColorPalette(nev)
      } else {
        message("Package 'randomcoloR' is not installed; using the built-in ",
                "distinct palette instead.")
        eventcol <- .event_palette(nev)
      }
    }
    if (length(eventcol) == 1) eventcol <- rep(eventcol, nev)
    if (length(eventcol) != nev) {
      stop("'eventcol' must have 1 colour or one colour per event (",
           nev, ").", call. = FALSE)
    }
    events$event <- factor(eventnames, levels = eventnames)
    names(eventcol) <- eventnames
    show_key <- if (is.null(key)) length(unique(eventcol)) > 1 else isTRUE(key)
    if (is.null(keycol)) keycol <- eventcol
    if (length(keycol) == 1) keycol <- rep(keycol, nev)
    names(keycol) <- eventnames
  }

  # ---- Axis breaks --------------------------------------------------------------
  unit <- match.arg(tolower(xticktype),
                    c("years", "quarters", "months", "weeks", "days"))
  if (is.null(xlab)) xlab <- if (unit == "years") "Years" else "Date"
  by_major <- if (unit == "quarters") paste(3 * xtickgap, "months") else
    paste(xtickgap, sub("s$", "", unit))
  start_major <- switch(unit,
                        years = as.Date(paste0(format(xlim[1], "%Y"), "-01-01")),
                        quarters = , months =
                          as.Date(paste0(format(xlim[1], "%Y-%m"), "-01")),
                        xlim[1])
  x_breaks <- seq(start_major, xlim[2], by = by_major)
  x_breaks <- x_breaks[x_breaks >= xlim[1]]
  by_minor <- switch(unit,
                     years = if (xtickgap == 1) "3 months" else "1 year",
                     quarters = "1 month", months = "1 week", weeks = "1 day",
                     days = NULL)
  x_minor <- if (is.null(by_minor)) ggplot2::waiver() else
    seq(start_major, xlim[2], by = by_minor)

  ts <- textsize
  grid_major <- if (majorgrid) ggplot2::element_line(
    colour = majorgridcol, linewidth = 0.28, linetype = majorgridtype) else
      ggplot2::element_blank()
  grid_minor <- if (minorgrid) ggplot2::element_line(
    colour = minorgridcol, linewidth = 0.20, linetype = minorgridtype) else
      ggplot2::element_blank()

  # ---- One panel ----------------------------------------------------------------
  make_panel <- function(v, what = c("both", "r", "p"), show_x = FALSE,
                         ylabel = v) {
    what <- match.arg(what)
    ret <- if (what %in% c("both", "r")) dat[[paste0(v, "\u0001r")]] else NULL
    prc <- if (what %in% c("both", "p")) dat[[paste0(v, "\u0001p")]] else NULL
    pd <- data.frame(Date = dat$Date)

    if (what == "both") {
      r_rng <- range(ret, na.rm = TRUE)
      p_rng <- range(prc, na.rm = TRUE)
      if (!all(is.finite(r_rng))) r_rng <- c(-1, 1)
      if (!all(is.finite(p_rng))) p_rng <- c(0, 1)
      if (diff(r_rng) == 0) r_rng <- r_rng + c(-1, 1)
      if (diff(p_rng) == 0) p_rng <- p_rng + c(-1, 1)
      p_to_r <- function(x) r_rng[1] + (x - p_rng[1]) / diff(p_rng) * diff(r_rng)
      r_to_p <- function(x) p_rng[1] + (x - r_rng[1]) / diff(r_rng) * diff(p_rng)
      pd$R <- ret
      pd$P <- p_to_r(prc)
      left_breaks <- pretty(r_rng, n = ytickgap)
      sec <- ggplot2::sec_axis(~ r_to_p(.),
                               breaks = pretty(p_rng, n = ytickgap),
                               labels = scales::label_number(big.mark = ""),
                               name = NULL)
    } else {
      pd$R <- if (what == "r") ret else NULL
      pd$P <- if (what == "p") prc else NULL
      yy <- if (what == "r") ret else prc
      left_breaks <- pretty(range(yy, na.rm = TRUE), n = ytickgap)
      sec <- ggplot2::waiver()
    }

    g <- ggplot2::ggplot(pd, ggplot2::aes(x = .data$Date))
    if (!is.null(events)) {
      g <- g +
        ggplot2::geom_rect(
          data = events,
          ggplot2::aes(xmin = .data$start, xmax = .data$end,
                       ymin = -Inf, ymax = Inf, fill = .data$event),
          inherit.aes = FALSE, alpha = eventalpha, colour = NA) +
        ggplot2::scale_fill_manual(values = eventcol, breaks = eventnames,
                                   guide = "none")
    }
    if (!is.null(pd$R)) {
      g <- g + ggplot2::geom_line(ggplot2::aes(y = .data$R), colour = rcol,
                                  linewidth = rlwd, linetype = rlty,
                                  na.rm = TRUE)
    }
    if (!is.null(pd$P)) {
      g <- g + ggplot2::geom_line(ggplot2::aes(y = .data$P), colour = pcol,
                                  linewidth = plwd, linetype = plty,
                                  na.rm = TRUE)
    }
    g +
      ggplot2::scale_x_date(limits = xlim, breaks = x_breaks,
                            minor_breaks = x_minor,
                            labels = function(d) format(d, xtickformat),
                            expand = c(0, 0)) +
      ggplot2::scale_y_continuous(
        name = ylabel, breaks = left_breaks,
        labels = scales::label_number(big.mark = "",
                                      style_negative = "hyphen",
                                      drop0trailing = TRUE),
        sec.axis = sec,
        expand = ggplot2::expansion(mult = c(0.03, 0.03))) +
      ggplot2::labs(x = if (show_x) xlab else NULL) +
      ggplot2::theme_bw(base_family = "sans") +
      ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = "white", colour = NA),
        plot.background = ggplot2::element_rect(fill = "white", colour = NA),
        panel.grid.major = grid_major,
        panel.grid.minor = grid_minor,
        panel.border = ggplot2::element_blank(),
        axis.line.x.bottom = ggplot2::element_line(colour = "black",
                                                   linewidth = 0.35),
        axis.line.y.left = ggplot2::element_line(colour = "black",
                                                 linewidth = 0.35),
        axis.line.y.right = ggplot2::element_line(colour = "black",
                                                  linewidth = 0.35),
        axis.line.x.top = ggplot2::element_blank(),
        axis.text.x = if (show_x) ggplot2::element_text(
          size = ts * 0.9, colour = "black", angle = xticktilt,
          hjust = if (xticktilt == 0) 0.5 else 1,
          vjust = if (xticktilt == 0) 1 else 1) else ggplot2::element_blank(),
        axis.ticks.x = if (show_x) ggplot2::element_line(colour = "black")
          else ggplot2::element_blank(),
        axis.text.y = ggplot2::element_text(size = ts * 0.9, colour = "black"),
        axis.title.x = ggplot2::element_text(size = ts * 1.4, colour = "black",
                                             margin = ggplot2::margin(t = 6)),
        axis.title.y = ggplot2::element_text(size = ts * 1.05, colour = "black",
                                             angle = 90,
                                             margin = ggplot2::margin(r = 2)),
        plot.margin = ggplot2::margin(t = if (show_x) 0.5 else 0, r = 2,
                                      b = if (show_x) 2 else 0, l = 2,
                                      unit = "pt"),
        legend.position = "none")
  }

  # ---- Panels ---------------------------------------------------------------------
  panel_list <- list()
  if (has_r && has_p && !overlay) {
    for (i in seq_along(vars)) {
      panel_list[[length(panel_list) + 1]] <-
        list(v = vars[i], what = "r", ylabel = paste(vars[i], "R", sep = "\n"))
      panel_list[[length(panel_list) + 1]] <-
        list(v = vars[i], what = "p", ylabel = paste(vars[i], "P", sep = "\n"))
    }
  } else {
    what <- if (has_r && has_p) "both" else if (has_r) "r" else "p"
    panel_list <- lapply(vars, function(v) list(v = v, what = what, ylabel = v))
  }
  ncol <- max(1L, min(as.integer(ncol), length(panel_list)))
  per_col <- ceiling(length(panel_list) / ncol)
  if (!overlay && has_r && has_p && per_col %% 2 == 1) per_col <- per_col + 1
  groups <- split(panel_list, ceiling(seq_along(panel_list) / per_col))

  lefty_lab <- if (has_r) lefty else righty
  righty_lab <- if (has_r && has_p && overlay) righty else NULL
  if (has_r && has_p && !overlay) {
    lefty_lab <- paste0(lefty, " (R) and ", righty, " (P)")
  }

  build_column <- function(items) {
    plots <- lapply(seq_along(items), function(i) {
      it <- items[[i]]
      make_panel(it$v, it$what, show_x = (i == length(items)),
                 ylabel = it$ylabel)
    })
    # Every column fills the full height (as in a two-column journal figure)
    stack <- patchwork::wrap_plots(plots, ncol = 1,
                                   heights = rep(1, length(plots)))
    col <- cowplot::ggdraw() +
      cowplot::draw_plot(stack, x = 0.05, y = 0, width = 0.90, height = 1)
    if (!is.null(lefty_lab)) {
      col <- col + cowplot::draw_label(lefty_lab, x = 0.02, y = 0.5,
                                       angle = 90, size = ts * 1.4,
                                       fontfamily = "sans", hjust = 0.5)
    }
    if (!is.null(righty_lab)) {
      col <- col + cowplot::draw_label(righty_lab, x = 0.98, y = 0.5,
                                       angle = 90, size = ts * 1.4,
                                       fontfamily = "sans", hjust = 0.5)
    }
    col
  }
  columns <- lapply(groups, build_column)
  body <- cowplot::plot_grid(plotlist = columns, nrow = 1)

  # ---- Title --------------------------------------------------------------------
  if (is.null(main)) {
    nm <- if (has_p) yname else xname
    nm <- gsub("_", " ", nm)
    what_txt <- if (has_r && has_p) "prices and returns" else
      if (has_r) "returns" else "prices"
    main <- paste0(nm, ": ", what_txt, " in the ",
                   .period(dat$Date, "-"), " period")
  }
  title <- cowplot::ggdraw() +
    cowplot::draw_label(main, x = 0.5, y = 0.5, fontface = "bold",
                        size = ts * 1.7, fontfamily = "sans", hjust = 0.5)

  # ---- Event key ------------------------------------------------------------------
  key_grob <- NULL
  if (show_key) {
    nev <- length(eventnames)
    if (is.null(keynrow) && is.null(keyncol)) {
      keyncol <- min(nev, if (ncol > 1) 6 else 3)
    }
    kd <- data.frame(event = factor(rep(eventnames, each = 2),
                                    levels = eventnames),
                     x = rep(c(0, 1), nev), y = rep(seq_len(nev), each = 2))
    kp <- ggplot2::ggplot(kd, ggplot2::aes(.data$x, .data$y,
                                           colour = .data$event)) +
      ggplot2::geom_line(linewidth = 3, alpha = min(1, eventalpha * 1.6)) +
      ggplot2::scale_colour_manual(name = keytitle, values = keycol,
                                   breaks = eventnames) +
      ggplot2::guides(colour = ggplot2::guide_legend(
        nrow = keynrow, ncol = keyncol, byrow = TRUE,
        title.position = "left")) +
      ggplot2::theme_bw(base_family = "sans") +
      ggplot2::theme(
        legend.position = "bottom",
        legend.title = ggplot2::element_text(size = ts * 1.3, face = "bold"),
        legend.text = ggplot2::element_text(
          size = ts * 1.2, margin = ggplot2::margin(l = 3, r = 12)),
        legend.spacing.x = grid::unit(0.25, "cm"),
        legend.key = ggplot2::element_rect(fill = "white", colour = NA),
        legend.key.width = grid::unit(0.6, "cm"),
        legend.key.height = grid::unit(0.3, "cm"),
        legend.background = ggplot2::element_rect(fill = "white",
                                                  colour = NA))
    key_grob <- .grab_legend(kp)
  }

  key_rows <- if (show_key) {
    if (!is.null(keynrow)) keynrow else ceiling(length(eventnames) / keyncol)
  } else 0
  n_rows <- per_col
  title_h <- 0.6
  key_h <- if (show_key) 0.25 + 0.22 * key_rows else 0
  panel_h <- 0.55
  body_h <- n_rows * panel_h + 0.5
  parts <- list(title, body)
  rel <- c(title_h, body_h)
  if (show_key) {
    key_plot <- cowplot::ggdraw() + cowplot::draw_grob(key_grob)
    if (keyloc == "bottom") {
      parts <- c(parts, list(key_plot))
      rel <- c(rel, key_h)
    } else {
      parts <- list(title, key_plot, body)
      rel <- c(title_h, key_h, body_h)
    }
  }
  final <- cowplot::plot_grid(plotlist = parts, ncol = 1, rel_heights = rel) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           colour = NA))

  if (!is.null(file)) {
    if (is.null(width)) width <- 7.5 * ncol
    if (is.null(height)) height <- sum(rel) + 0.3
    ext <- tolower(tools::file_ext(file))
    dev <- if (ext == "pdf" && capabilities("cairo")) grDevices::cairo_pdf
           else NULL
    ggplot2::ggsave(file, final, width = width, height = height,
                    units = "in", dpi = dpi, bg = "white", device = dev,
                    limitsize = FALSE)
    message("Plot saved to: ", normalizePath(file, mustWork = FALSE))
    return(invisible(final))
  }
  final
}

# Extract a legend grob in a way that works with old and new ggplot2/cowplot.
.grab_legend <- function(p) {
  for (nm in c("guide-box-bottom", "guide-box")) {
    g <- suppressWarnings(tryCatch(cowplot::get_plot_component(p, nm),
                                   error = function(e) NULL))
    if (!is.null(g) && !inherits(g, "zeroGrob")) return(g)
  }
  suppressWarnings(cowplot::get_legend(p))
}
