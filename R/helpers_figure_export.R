#' @include utils.R
NULL

FIG_DPI_CHOICES <- c(
  "300 dpi — draft / screen"            = 300L,
  "600 dpi — print (default)"           = 600L,
  "1200 dpi — journal line-art maximum" = 1200L
)

FIG_DEFAULT_DPI <- 600L

#' Resolution (dpi) the user chose in the top bar; always a sane integer.
export_dpi <- function(rv = NULL) {
  d <- suppressWarnings(as.integer(tryCatch(rv$export_dpi, error = function(e) NULL) %||% FIG_DEFAULT_DPI))
  if (length(d) != 1 || is.na(d) || d < 72L) FIG_DEFAULT_DPI else min(d, 2400L)
}

#' Draw one figure to `file`.
#'
#' @param draw A zero-argument function that draws on the open device. If it
#'   returns a ggplot/patchwork object that object is printed (bootnet and
#'   ggplot-based figures return rather than draw); base-graphics and qgraph
#'   figures draw as a side effect and their return value is ignored.
#' @return The dpi actually used (NA for vector formats), invisibly.
save_figure <- function(file, draw, width = 8, height = 7, fmt = "png",
                        dpi = FIG_DEFAULT_DPI, bg = "white") {
  eff    <- open_figure_device(file, fmt, width, height, dpi, bg)
  dev_id <- grDevices::dev.cur()
  on.exit({
    if (dev_id %in% grDevices::dev.list()) {
      grDevices::dev.set(dev_id)
      grDevices::dev.off()
    }
  }, add = TRUE)
  res <- withVisible(draw())
  # Only auto-print a *visible* ggplot: callers that already print() it (and so
  # return invisibly) must not be drawn twice.
  if (isTRUE(res$visible) && inherits(res$value, c("ggplot", "patchwork"))) print(res$value)
  invisible(eff)
}

#' Create the downloadHandlers behind figure_download_ui().
#'
#' @param output The module's `output`.
#' @param id Same `id` passed to figure_download_ui().
#' @param rv Shared reactive state (supplies the global dpi).
#' @param filename function(ext) -> character, the download file name.
#' @param draw function() that draws the figure (evaluated in the handler).
#' @param width,height Canvas in inches, numbers or functions returning numbers.
#' @param bg Background colour or a function returning one ("transparent" ok).
register_figure_downloads <- function(output, id, rv, filename, draw,
                                      width = 8, height = 7,
                                      formats = c("png", "svg", "pdf", "tiff"),
                                      bg = "white", label = "Figure") {
  as_fn <- function(x) if (is.function(x)) x else function() x
  w_fn <- as_fn(width); h_fn <- as_fn(height); bg_fn <- as_fn(bg)
  for (f in formats) {
    local({
      fmt <- f
      output[[paste0(id, "_", fmt)]] <- downloadHandler(
        filename = function() filename(fmt),
        content  = safe_download(function(file) {
          save_figure(file, draw, width = w_fn(), height = h_fn(), fmt = fmt,
                      dpi = export_dpi(rv), bg = bg_fn() %||% "white")
        }, label = label)
      )
    })
  }
  invisible(NULL)
}

#' Global "Figure export" selector shown in the top bar.
export_controls_ui <- function() {
  div(
    class = "cl-export-controls",
    `data-cl-tip-text` = paste0("Resolution of every figure you download (PNG/TIFF), the figure bundle and the ",
                                "Word report. 600 dpi suits print; 1200 dpi is the journal line-art maximum ",
                                "(large files). SVG/PDF are vector and ignore this."),
    `data-cl-tip-placement` = "bottom",
    bsicons::bs_icon("image"),
    tags$span(class = "cl-export-label", "Figure export"),
    tags$select(
      id = "export_dpi", class = "form-select form-select-sm",
      lapply(seq_along(FIG_DPI_CHOICES), function(i) {
        tags$option(value = unname(FIG_DPI_CHOICES[i]),
                    selected = if (unname(FIG_DPI_CHOICES[i]) == FIG_DEFAULT_DPI) NA else NULL,
                    names(FIG_DPI_CHOICES)[i])
      })
    )
  )
}

