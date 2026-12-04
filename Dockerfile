# Hosting image for Hugging Face Spaces (free CPU tier: 2 vCPU / 16 GB RAM).
#
# Layers are ordered slowest-to-fastest-changing so that day-to-day edits to
# app.R / R/ / www/ only rebuild the last COPY layer (seconds), while the
# package install layer is reused as long as install_packages.R is unchanged.
FROM rocker/r-ver:4.5.1

# System libraries: Fortran + BLAS/LAPACK for qgraph/bootnet/mgm/IsingFit,
# cairo/fonts for Cairo/svglite/flextable, glpk/gmp for igraph, pandoc for the
# rmarkdown HTML report (same list as .github/workflows/r-tests.yml + extras).
RUN apt-get update && apt-get install -y --no-install-recommends \
      gfortran libblas-dev liblapack-dev \
      libcurl4-openssl-dev libssl-dev libxml2-dev libgit2-dev \
      libcairo2-dev libxt-dev libfontconfig1-dev libfreetype6-dev \
      libharfbuzz-dev libfribidi-dev libpng-dev libjpeg-dev libtiff-dev \
      libglpk-dev libgmp-dev libnlopt-dev libicu-dev \
      pandoc zip unzip \
    && rm -rf /var/lib/apt/lists/*

RUN echo 'options(Ncpus = 4)' >> "$(R RHOME)/etc/Rprofile.site"

WORKDIR /app

# 1) Packages: single source of truth is the project's own install script
#    (includes the optional CRAN packages and the Bioconductor pcalg block).
COPY install_packages.R .
RUN Rscript install_packages.R

# 1b) pcalg (Bioconductor; PC-algorithm DAG option) is wanted in the hosted
#     app, so its install script's "optional, failures swallowed" path is
#     promoted to a hard build error here. The script's own log line above
#     shows the underlying reason if it fails.
RUN Rscript -e 'if (!requireNamespace("pcalg", quietly = TRUE)) stop("pcalg failed to install (see log above)", call. = FALSE)'

# 2) Fail the build (not the running app) if an Import is missing.
COPY DESCRIPTION .
COPY deploy/check_deps.R deploy/check_deps.R
RUN Rscript deploy/check_deps.R

# 3) The app itself -- the only layer that changes on a normal commit.
RUN useradd -m -u 1000 user
COPY --chown=user . /app
USER user
ENV HOME=/home/user

EXPOSE 7860
CMD ["R", "-e", "shiny::runApp('/app', host = '0.0.0.0', port = 7860)"]
