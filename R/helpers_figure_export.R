#' @include utils.R
NULL

# Figure export — one place that decides how every figure in the app is written
# to disk.
#
# Before this file existed each module opened its own grDevices::png(res = 300)
# (or svglite/pdf) device inline, so resolution, format availability and error
# handling differed per figure and nothing could be raised app-wide. Now:
#   * every raster export goes through ragg (anti-aliased, fast at very high
#     pixel counts) with a grDevices cairo fallback when ragg is missing;
#   * vector exports (SVG via svglite, PDF via cairo_pdf) are always lossless;
#   * the resolution is the user's global "Figure export" setting
#     (rv$export_dpi, default 600, up to 1200 for line-art journals);
#   * a pixel budget stops a 1200-dpi export of a very large canvas from
#     exhausting memory — the dpi is lowered just enough to fit and the
#     reduction is reported in the filename-independent return value.

FIG_FORMATS <- c(png = "PNG", svg = "SVG", pdf = "PDF", tiff = "TIFF")

FIG_DPI_CHOICES <- c(
  "300 dpi — draft / screen"            = 300L,
  "600 dpi — print (default)"           = 600L,
  "1200 dpi — journal line-art maximum" = 1200L
)

FIG_DEFAULT_DPI <- 600L

# 160 megapixels ~ 640 MB of RGBA in the raster device: 10 x 8 in at 1200 dpi
# (115 MP) fits, a 14 x 12 in canvas at 1200 dpi is reduced to ~1000 dpi.
FIG_MAX_PIXELS <- 1.6e8

#' Resolution (dpi) the user chose in the top bar; always a sane integer.
export_dpi <- function(rv = NULL) {
  d <- suppressWarnings(as.integer(tryCatch(rv$export_dpi, error = function(e) NULL) %||% FIG_DEFAULT_DPI))
  if (length(d) != 1 || is.na(d) || d < 72L) FIG_DEFAULT_DPI else min(d, 2400L)
}

#' Largest dpi <= `dpi` whose pixel count fits the memory budget.
fig_effective_dpi <- function(width, height, dpi, max_pixels = FIG_MAX_PIXELS) {
  px <- width * height * dpi^2
  if (!is.finite(px) || px <= max_pixels) return(as.integer(dpi))
  as.integer(max(72, floor(sqrt(max_pixels / (width * height)))))
}

#' Open a graphics device for `fmt`. Returns the effective dpi (NA for vector).
open_figure_device <- function(file, fmt = "png", width = 8, height = 7,
                               dpi = FIG_DEFAULT_DPI, bg = "white") {
  fmt <- tolower(fmt)
  if (!fmt %in% names(FIG_FORMATS)) stop("Unsupported figure format: ", fmt)
  has_ragg <- requireNamespace("ragg", quietly = TRUE)
  eff <- NA_integer_
  switch(fmt,
    png = {
      eff <- fig_effective_dpi(width, height, dpi)
      if (has_ragg) ragg::agg_png(file, width = width, height = height, units = "in",
                                  res = eff, background = bg)
      else grDevices::png(file, width = width, height = height, units = "in",
                          res = eff, type = "cairo", bg = bg)
    },
    tiff = {
      eff <- fig_effective_dpi(width, height, dpi)
      if (has_ragg) ragg::agg_tiff(file, width = width, height = height, units = "in",
                                   res = eff, background = bg, compression = "lzw")
      else grDevices::tiff(file, width = width, height = height, units = "in",
                           res = eff, type = "cairo", compression = "lzw", bg = bg)
    },
    svg = svglite::svglite(file, width = width, height = height, bg = bg),
    pdf = {
      ok <- tryCatch({ grDevices::cairo_pdf(file, width = width, height = height, bg = bg); TRUE },
                     error = function(e) FALSE)
      if (!ok) grDevices::pdf(file, width = width, height = height, bg = bg)
    }
  )
  eff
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

#' A compact PNG/SVG/PDF/TIFF button group for one figure.
#'
#' Pair with register_figure_downloads(), which creates the matching
#' `output[[paste0(id, "_", fmt)]]` handlers.
figure_download_ui <- function(ns, id, formats = c("png", "svg", "pdf", "tiff"),
                               class = "btn-sm btn-outline-secondary", label = "Save figure:") {
  btn <- lapply(formats, function(f) {
    downloadButton(ns(paste0(id, "_", f)), FIG_FORMATS[[f]], class = class,
                   title = if (f %in% c("png", "tiff"))
                     "Raster image at the resolution chosen under “Figure export” in the top bar."
                   else "Vector graphic — lossless at any zoom, editable in Illustrator/Inkscape.")
  })
  div(class = "d-flex align-items-center gap-2 flex-wrap cl-fig-downloads",
      if (!is.null(label)) tags$span(class = "small text-muted", label),
      btn)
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
