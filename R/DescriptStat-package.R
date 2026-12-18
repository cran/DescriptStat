#' DescriptStat: Descriptive Statistics, Line Plots and Correlation Plots
#'
#' @description
#' Descriptive statistics are often carried out piecemeal: the mean, median,
#' standard deviation and variance are computed separately, and the
#' autocorrelation, normality and stationarity tests are then run with
#' different packages, after which the researcher checks their significance
#' by hand. The DescriptStat package replaces this with three commands:
#'
#' \itemize{
#'   \item \code{\link{DescriptStat}}: one table of descriptive statistics
#'     with the Jarque-Bera, Ljung-Box and Augmented Dickey-Fuller tests and
#'     significance stars (5\% level by default for the conclusions).
#'   \item \code{\link{LinePlot}}: stacked or overlaid line plots of returns
#'     and prices with shaded, named event periods.
#'   \item \code{\link{CorrelationPlot}}: Pearson, Spearman or Kendall
#'     correlation heatmaps with colours, numbers or scatter plots.
#' }
#'
#' \code{\link{ReadData}} reads your own prices and returns CSV files (stored
#' in the working directory; type \code{getwd()} to see where), and the
#' datasets \code{\link{SP500_Stocks_Prices}} and
#' \code{\link{SP500_Stocks_Returns}} let you try every command at once. See
#' \code{vignette("DescriptStat")} for a step-by-step guide.
#'
#' @references
#' Jarque, C.M. and Bera, A.K. (1987) 'A test for normality of observations
#' and regression residuals', \emph{International Statistical Review}, 55(2),
#' pp. 163-172.
#'
#' Said, S.E. and Dickey, D.A. (1984) 'Testing for unit roots in
#' autoregressive-moving average models of unknown order', \emph{Biometrika},
#' 71(3), pp. 599-607.
#'
#' Ljung, G.M. and Box, G.E.P. (1978) 'On a measure of lack of fit in time
#' series models', \emph{Biometrika}, 65(2), pp. 297-303.
#'
#' Wilke, C.O. (2020) \emph{cowplot: Streamlined plot theme and plot
#' annotations for 'ggplot2'}. R package version 1.1.1.
#'
#' Wickham, H., François, R., Henry, L. and Müller, K. (2023) \emph{dplyr: A
#' grammar of data manipulation}. R package version 1.1.4.
#'
#' Wuertz, D., Setz, T. and Chalabi, Y. (2022) \emph{fBasics: Rmetrics -
#' Markets and basic statistics}. R package version 4022.94.
#'
#' Wickham, H. (2016) \emph{ggplot2: Elegant graphics for data analysis}. New
#' York: Springer-Verlag.
#'
#' Zhu, H. (2024) \emph{kableExtra: Construct complex table with 'kable' and
#' pipe syntax}. R package version 1.4.0.
#'
#' Xie, Y. (2023) \emph{knitr: A general-purpose package for dynamic report
#' generation in R}. R package version 1.45.
#'
#' Pedersen, T.L. (2024) \emph{patchwork: The composer of plots}. R package
#' version 1.2.0.
#'
#' Wickham, H. and Seidel, D. (2023) \emph{scales: Scale functions for
#' visualization}. R package version 1.3.0.
#'
#' Trapletti, A. and Hornik, K. (2024) \emph{tseries: Time series analysis
#' and computational finance}. R package version 0.10-56.
#'
#' @importFrom ggplot2 .data
#' @keywords internal
"_PACKAGE"
