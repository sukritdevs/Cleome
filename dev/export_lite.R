# Build the browser-only ("lite") Cleome and export it as a static website that
# can be hosted on GitHub Pages (or any static host).
#
# Usage (from the repo root):
#   Rscript dev/export_lite.R <site_dir> [download_bytes]
#
#   <site_dir>        where the finished website goes (default ../cleome-lite-site).
#                     If it already holds a git repo, the .git folder is kept, so
#                     you can commit and push the refreshed site afterwards.
#   [download_bytes]  size shown in the loading bar's "of about N MB". Defaults to
#                     the total size of the downloaded R/package files.
#
# Environment: CLEOME_FULL_URL = where the "Get the full version" buttons point.
#
# Steps: build_lite.R (app copy) -> shinylive::export() -> replace index.html with
# the loading screen (dev/lite/index.html) -> add a byte counter to the service
# worker so the loading bar shows real download progress.

args <- commandArgs(trailingOnly = TRUE)
repo <- normalizePath(getwd(), winslash = "/")
if (!file.exists(file.path(repo, "DESCRIPTION"))) stop("Run from the Cleome repo root.")
dest <- if (length(args) >= 1) args[1] else file.path(dirname(repo), "cleome-lite-site")
full_url <- Sys.getenv("CLEOME_FULL_URL", "https://github.com/sukritdevs/Cleome")

work <- tempfile("cleome-lite-")
dir.create(work)
app_dir  <- file.path(work, "app")
site_tmp <- file.path(work, "site")

status <- system2(file.path(R.home("bin"), "Rscript"), c("dev/build_lite.R", shQuote(app_dir)))
if (status != 0) stop("build_lite.R failed")
shinylive::export(app_dir, site_tmp)

# --- download size ----------------------------------------------------------------
webr_files <- list.files(file.path(site_tmp, "shinylive", "webr"), recursive = TRUE, full.names = TRUE)
# A cold load measured about 97% of the files' total size (some files are never requested).
total <- if (length(args) >= 2) as.numeric(args[2]) else 0.97 * sum(file.size(webr_files))

# --- loading screen ---------------------------------------------------------------
idx <- paste(readLines(file.path(repo, "dev", "lite", "index.html"), warn = FALSE), collapse = "\n")
idx <- gsub("__FULL_URL__", full_url, idx, fixed = TRUE)
idx <- gsub("__TOTAL_BYTES__", format(round(total), scientific = FALSE), idx, fixed = TRUE)
writeLines(idx, file.path(site_tmp, "index.html"))

# --- service worker: count the bytes of the R/package downloads --------------------
sw_path <- file.path(site_tmp, "shinylive-sw.js")
sw <- paste(readLines(sw_path, warn = FALSE), collapse = "\n")
anchor <- '  if (request.method !== "GET") {\n    return;\n  }\n  if (useCaching) {'
if (!grepl(anchor, sw, fixed = TRUE)) stop("service worker layout changed; update dev/export_lite.R")
hook <- paste0(
  '  if (request.method === "GET" && /\\/shinylive\\/webr\\//.test(url.pathname)) {\n',
  '    event.respondWith(cleomeCountedFetch(request));\n',
  '    return;\n',
  '  }\n')
sw <- sub(anchor, paste0(hook, anchor), sw, fixed = TRUE)
counter <- '
// The R and package files are kept in the browser\'s own storage, so they are downloaded once and not
// again on every visit (GitHub Pages only lets the normal browser cache keep them for 10 minutes).
// The cache name carries a fingerprint of those files: it changes only when they do, and the old
// copy is then deleted.
var cleomeCacheName = version + cacheName + "-cleome-__WEBR_HASH__";
self.addEventListener("activate", (event) => {
  event.waitUntil((async () => {
    for (const k of await caches.keys()) {
      if (k.startsWith(version + cacheName + "-cleome-") && k !== cleomeCacheName) await caches.delete(k);
    }
  })());
});

// Progress for the loading screen: bytes of the R / package files, and how many came from storage.
var cleomeLoaded = 0;
var cleomeFromStore = 0;
var cleomeLastSent = 0;
async function cleomeNotify(force) {
  const now = Date.now();
  if (!force && now - cleomeLastSent < 150) return;
  cleomeLastSent = now;
  const all = await self.clients.matchAll({ includeUncontrolled: true });
  for (const c of all) c.postMessage({ type: "cleome-dl", loaded: cleomeLoaded, stored: cleomeFromStore });
}
async function cleomeCountedFetch(request) {
  if (request.headers.has("range")) return fetch(request);   // partial requests are never cached
  let resp = null, stored = false;
  try {
    const cache = await caches.open(cleomeCacheName);
    resp = await cache.match(request, { ignoreVary: true });
    if (resp) {
      stored = true;
    } else {
      resp = await fetch(request);
      if (resp.status === 200 && resp.body) cache.put(request, resp.clone()).catch(() => {});
    }
  } catch (e) {
    resp = resp || await fetch(request);
  }
  if (!resp.body) return resp;
  const reader = resp.body.getReader();
  const stream = new ReadableStream({
    async pull(controller) {
      const { done, value } = await reader.read();
      if (done) {
        controller.close();
        cleomeNotify(true);
        return;
      }
      cleomeLoaded += value.byteLength;
      if (stored) cleomeFromStore += value.byteLength;
      cleomeNotify(false);
      controller.enqueue(value);
    },
    cancel(reason) {
      return reader.cancel(reason);
    }
  });
  return new Response(stream, { status: resp.status, statusText: resp.statusText, headers: resp.headers });
}
self.addEventListener("message", (event) => {
  if (event.data && event.data.type === "cleome-reset") { cleomeLoaded = 0; cleomeFromStore = 0; }
});
'
# fingerprint of the R / package files: the stored copy is reused until one of them changes
fp <- paste(sub(".*/shinylive/webr/", "", sort(webr_files)), unname(tools::md5sum(sort(webr_files))))
fp_file <- tempfile(); writeLines(fp, fp_file)
counter <- gsub("__WEBR_HASH__", substr(unname(tools::md5sum(fp_file)), 1, 12), counter, fixed = TRUE)
sw <- sub("self.addEventListener(\"install\"", paste0(counter, "self.addEventListener(\"install\""), sw, fixed = TRUE)
writeLines(sw, sw_path)

# --- housekeeping files -----------------------------------------------------------
file.create(file.path(site_tmp, ".nojekyll"))
writeLines(c(
  "# Cleome (lite)",
  "",
  "Cleome in your browser: psychological network analysis that runs entirely on your own computer. Your data never leaves your machine.",
  "",
  "This repository only holds the built website. The app source lives in the main Cleome project.",
  "",
  "Limits of the browser version: no Bayesian GGM, no hill-climbing DAG and no nonparanormal transform, and everything runs on a single thread, so bootstraps are slow. The first visit downloads a large amount of data."
), file.path(site_tmp, "README.md"))

# --- move into place, keeping any .git folder --------------------------------------
dir.create(dest, showWarnings = FALSE, recursive = TRUE)
old <- list.files(dest, all.files = TRUE, no.. = TRUE)
unlink(file.path(dest, setdiff(old, ".git")), recursive = TRUE)
ok <- file.copy(list.files(site_tmp, all.files = TRUE, full.names = TRUE, no.. = TRUE), dest, recursive = TRUE)
if (!all(ok)) stop("copying the site failed")
unlink(work, recursive = TRUE)
cat("Site written to", dest, "- download size shown:", round(total / 1048576), "MB\n")
