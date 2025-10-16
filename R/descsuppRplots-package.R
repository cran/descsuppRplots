##' @importFrom dplyr "%>%"
##' @importFrom rlang .data
##' @importFrom tibble tibble
##' @importFrom tibble tribble
##' @importFrom ggplot2 scale_y_continuous
##' @importFrom ggsignif geom_signif
##' @importFrom descutils prettyPvalues
##' @importFrom zoo as.Date
##' @importFrom stats na.omit
##' @import descsuppR
##'
##' @details Take the output of buildDescrTbl from the descsuppR
##'   package and use ggstatsplot to generate some default
##'   visualizations.
##' @aliases descsuppRplots-package
##' @keywords internal
"_PACKAGE"

if (getRversion() >= "2.15.1") utils::globalVariables(c(".", "p value", "adjusted p value", "parameter", "paramnumber"))
