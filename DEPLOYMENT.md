# Deploying Cleome

This covers running Cleome somewhere other than a single researcher's own machine — sharing it with a lab, a department, or the public. It assumes you've read the README's "Quick start" (local `shiny::runApp()` usage); everything here is about hosting that same app for other people to reach over a network.

There are three common paths, in increasing order of control and decreasing order of setup effort: **shinyapps.io** (managed, fastest), **Shiny Server Open Source** (self-hosted, single-app-per-process), and **ShinyProxy** (self-hosted, containerised, best for multi-user isolation). Which one fits depends mostly on how many concurrent users you expect and whether you're willing to run Docker.

## What makes this app harder to deploy than a typical Shiny app

Before picking a path, understand what's actually heavy here:

- **Compiled dependencies.** `qgraph`, `bootnet`, `EGAnet`, `mgm`, `IsingFit`, and a few others pull in packages that compile from source (they need a Fortran compiler and BLAS/LAPACK — see `install_packages.R`'s comments and the system-dependency list in `.github/workflows/r-tests.yml`). A from-scratch install is not instant; budget real time for the first `Rscript install_packages.R` on a fresh server, and prefer a base Docker image that already includes a compiler toolchain over installing one manually.
- **Optional packages won't auto-install on a server.** `R/setup/packages.R` (sourced automatically at app startup) only installs *required* packages, and even that self-bootstrap behaviour is meant for a single interactive user's first launch — it is not a substitute for running `install_packages.R` once, deliberately, as part of provisioning a server. `DESCRIPTION`'s `Suggests:` list (`NetworkComparisonTest`, `BGGM`, `leiden`, `pcalg`, `bnlearn`, `huge`, plus `powerly` and `relaimpo` from `install_packages.R`) will not appear unless you run the full install script — a locked-down server that only ever runs `R CMD INSTALL` against a manifest, rather than executing `install_packages.R` directly, will silently end up with those tabs greyed out. Run `install_packages.R` as an explicit provisioning step, not as an assumption baked into the app itself.
- **Per-session state, not a database.** Autosave (`app.R`, around the `reactiveTimer(300000)` block) writes to `tempdir()`, which is private to each R process — under Shiny Server or ShinyProxy, each user session is its own process, so autosave files don't collide between users. But it also means autosave doesn't survive a server restart or a session getting killed and relaunched in a fresh container; don't present it to users as durable storage.
- **`parallel::detectCores()` sees the host, not the container.** `rv$n_cores` (set once at app startup — see `app.R`'s `.n_cores <- max(1L, .n_cores_logical - 2L)`) is used by every `bootnet`/`EGAnet` call that accepts an `ncores` argument. Inside a Docker/ShinyProxy container with a CPU limit (e.g. `--cpus=2` or a Kubernetes `resources.limits.cpu`), `detectCores()` still reports the *host's* full core count, not the container's cgroup-limited share — so the app may spawn more parallel workers than the container actually has, causing contention rather than speedup. If you're deploying in containers with a hard CPU limit, either set that limit high enough to match what `detectCores()` will report, or patch `app.R`'s `.n_cores` calculation to read the container's actual limit (e.g. via `future::availableCores(methods = "Slurm", "mc.cores", "system", ...)`'s automatic cgroup-awareness in recent versions, or by reading `/sys/fs/cgroup/cpu.max` yourself) before deploying at scale.
- **Bootstrap procedures are genuinely slow.** The Stability page and Batch Networks' "Full Analysis" mode run many-iteration bootstraps. On a shared server with several concurrent users, this is the resource contention point that matters most — see "Performance profiling on large datasets" in `FUTURE_PLANS.md` for the (currently unaddressed) larger-scale profiling question.

## Option 1: shinyapps.io (managed hosting)

Lowest effort, good for a small lab or a public-facing demo; free tier has limits on active hours and concurrent sessions, paid tiers lift them.

1. Install and authorise `rsconnect`:
   ```r
   install.packages("rsconnect")
   rsconnect::setAccountInfo(name = "<your-account>", token = "<token>", secret = "<secret>")
   ```
   (Token/secret come from your shinyapps.io account's Tokens page.)
2. Run `install_packages.R` locally first so `rsconnect` can detect every dependency your app actually uses when it scans the project.
3. Deploy:
   ```r
   rsconnect::deployApp(appDir = ".")
   ```
   The first deploy uploads and rebuilds every dependency on shinyapps.io's servers, which can take a while given the compiled-package list above; subsequent deploys only push the diff and are much faster.
4. **Check the optional packages after deploying.** shinyapps.io builds packages from CRAN/GitHub/Bioconductor same as any R environment, but Bioconductor packages (`pcalg`) have occasionally needed special handling on managed platforms — verify the DAG tab's PC-algorithm option actually appears after your first deploy, and fall back to hill-climbing-only if it doesn't, rather than assuming parity with your local install.
5. shinyapps.io does not give you shell access, so if `install_packages.R`'s Bioconductor block for `pcalg` fails silently there, you can't `apt-get install` your way around it — this is the main reason to prefer Shiny Server or ShinyProxy once you need full control over the compiled-package story.

## Option 2: Shiny Server Open Source (self-hosted, single-tenant process model)

Good for an internal lab server behind existing network access controls, where you're comfortable managing an Ubuntu/Debian box directly and don't need per-user container isolation.

1. Provision a Linux server with R installed, then run the same system-dependency install `.github/workflows/r-tests.yml` uses for CI (Fortran, BLAS/LAPACK, libcurl, libxml2, libgit2, plus Pandoc for the rmarkdown-based HTML export path):
   ```
   sudo apt-get update
   sudo apt-get install -y r-base gfortran libblas-dev liblapack-dev \
     libcurl4-openssl-dev libssl-dev libxml2-dev libgit2-dev pandoc
   ```
2. Install Shiny Server itself (see Posit's current install instructions for your distro — the package and repo names have changed over the product's history, so check the current docs rather than a remembered command).
3. Run `Rscript install_packages.R` as the same user Shiny Server will run apps as (commonly `shiny`), so the installed package library is visible to the running app rather than sitting in a different user's personal library.
4. Copy the whole project directory into Shiny Server's app directory (commonly `/srv/shiny-server/cleome/`), preserving `R/`, `www/`, `app.R`, and the data files under `R/data/`.
5. Shiny Server serves one process per app by default (with a configurable pool for concurrent sessions) — this is the "single-tenant process model" caveat: all users share the same R package library and the same host-level resource limits, with no per-user filesystem or CPU isolation beyond what Shiny Server's own session pooling provides. If different users need genuinely isolated environments (e.g. testing different package versions, or hard per-user resource caps), that's what ShinyProxy is for.
6. Point a reverse proxy (nginx/Apache) at Shiny Server's port if you need TLS termination or a custom domain — Shiny Server itself doesn't handle HTTPS.

## Option 3: ShinyProxy (self-hosted, containerised, per-user isolation)

Best fit if you want each user's session in its own container (real resource isolation, easy horizontal scaling, no shared-library version conflicts), at the cost of needing Docker and a bit more configuration.

1. Write a `Dockerfile` that starts from an R base image already carrying a compiler toolchain (e.g. `rocker/r-ver` or similar), copies the project in, and runs `install_packages.R` at build time so the image ships with every package baked in rather than installing them at container-start (which would make every session slow to boot and would hit any egress restrictions your container network has):
   ```dockerfile
   FROM rocker/r-ver:4.4.0
   RUN apt-get update && apt-get install -y --no-install-recommends \
       gfortran libblas-dev liblapack-dev libcurl4-openssl-dev \
       libssl-dev libxml2-dev libgit2-dev pandoc && rm -rf /var/lib/apt/lists/*
   COPY . /app
   WORKDIR /app
   RUN Rscript install_packages.R
   EXPOSE 3838
   CMD ["R", "-e", "shiny::runApp('/app/app.R', host='0.0.0.0', port=3838)"]
   ```
   Build and tag it (`docker build -t cleome:latest .`), and confirm the `pcalg`/Bioconductor step in `install_packages.R` actually completes during the build — check the build log rather than assuming, since this is the step most likely to need extra system libraries depending on the base image.
2. Configure ShinyProxy's `application.yml` (note: the file extension must be `.yml`, not `.yaml` — ShinyProxy only reads the former) with a spec pointing at your image:
   ```yaml
   proxy:
     specs:
       - id: cleome
         display-name: Cleome
         container-image: cleome:latest
         container-cmd: ["R", "-e", "shiny::runApp('/app/app.R', host='0.0.0.0', port=3838)"]
         port: 3838
   ```
3. Set an explicit CPU limit per container that accounts for the `detectCores()` caveat above — either via ShinyProxy's own container resource settings or Docker's `--cpus`, and sanity-check that `rv$n_cores` (visible in-app, or loggable via a one-off `cat()` during testing) ends up sensible relative to that limit rather than assuming the host's core count.
4. ShinyProxy's own docs (shinyproxy.io) cover authentication backends (LDAP, OpenID Connect, simple username/password) and reverse-proxy/TLS setup in more depth than is useful to duplicate here — follow those directly for anything beyond the app-specific config above.

## Common to all three options

- **Test the optional-package tabs after every deploy**, not just the core pipeline. Power Check, Moderated Networks, Relative Importance, and the DAG tab's PC-algorithm/pcalg option are the ones most likely to silently disappear if a server-side install step is incomplete — each one degrades gracefully (info banner instead of a crash) per the optional-package pattern, so a missing package won't be obvious unless you specifically click into that tab.
- **Re-run `install_packages.R` after any dependency-list change** (a new package added to `install_packages.R` or `DESCRIPTION`) as part of your redeploy process, not just on first setup — the same `actions/cache@v4` keying-on-`hashFiles('install_packages.R')` trick used in CI (`.github/workflows/r-tests.yml`) is a reasonable pattern to mirror in your own deployment pipeline if you're automating this.
- **Budget for compiled-package build time** on any environment that builds from source rather than pulling binaries (Posit Package Manager's binary CRAN mirror, when available for your OS/R-version combination, avoids most of this — check `install_packages.R`'s CRAN-mirror-setting comment near the top of the file, and consider pointing `options(repos=...)` at a binary-serving mirror for your platform if first-deploy build time becomes a real problem).

Sources: [shinyapps.io Getting Started](https://docs.posit.co/shinyapps.io/guide/getting_started/), [Shiny — Getting started with shinyapps.io](https://shiny.posit.co/r/articles/share/shinyapps/), [ShinyProxy Configuration docs](https://www.shinyproxy.io/documentation/configuration/), [ShinyProxy Deploying Apps docs](https://www.shinyproxy.io/documentation/deploying-apps/)
