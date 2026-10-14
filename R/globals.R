# Package-wide imports.
#
# v3's app.R attached every dependency with library() before sourcing any
# helper/module file, so unqualified calls to shiny/bslib/etc. functions
# work throughout the whole codebase. A package namespace has no such
# ambient attachment — NAMESPACE import(...) directives are the
# equivalent, and (unlike @include collation order) apply package-wide
# regardless of which file declares them. Declaring the full set here,
# matching v3's library() list exactly, keeps every unqualified call in
# every helper/module working without auditing thousands of call sites.
#
#' @import shiny
#' @importFrom shiny incProgress withProgress
#' @import bslib
#' @import shinyWidgets
#' @import shinyjs
#' @import shinyFeedback
#' @import DT
#' @import ggplot2
#' @import visNetwork
#' @import colourpicker
#' @import corrplot
#' @import qgraph
#' @import bootnet
#' @import EGAnet
#' @import igraph
#' @import networktools
#' @import mgm
#' @import IsingFit
#' @import mice
#' @import rio
#' @import openxlsx
#' @import rmarkdown
#' @import glue
#' @import patchwork
#' @import svglite
#' @import future
#' @import promises
#' @noRd
NULL
