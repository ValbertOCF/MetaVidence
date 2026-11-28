## Builds the macOS app (.dmg) of MetaVidence, frozen on the validated R
## environment. Runs on a GitHub macOS runner (.github/workflows/desktop-mac.yml)
## from the repository root:
##   MV_ARCH=arm64 Rscript desktop/build_mac.R      (or MV_ARCH=x64 on Intel)
##
## 1. shinyelectron scaffolds the Electron app with portable R 4.4.2 for macOS.
## 2. pin_validated_mac.R replaces its packages with the validated versions.
## 3. check_runtime.R loads them and draws one plot of each kind.
## 4. The startup patches from the Windows build are applied.
## 5. electron-builder signs and notarizes the app and packs it twice: a .pkg
##    installer (the main download) and a .dmg (drag to Applications). The
##    .pkg is then notarized on its own. Without the Apple secrets it builds
##    an unsigned .dmg only, useful only for testing.
arch <- Sys.getenv("MV_ARCH")
if (!arch %in% c("arm64", "x64")) stop("Set MV_ARCH to arm64 or x64")
repo <- normalizePath(".")
work <- file.path(repo, "desktop-build")
appdir <- file.path(work, "app")
unlink(work, recursive = TRUE)
dir.create(file.path(appdir, "icons"), recursive = TRUE)
file.copy(list.files(file.path(repo, "desktop", "app"), full.names = TRUE, all.files = TRUE, no.. = TRUE),
          appdir, overwrite = TRUE)
icns <- file.path(work, "icon.icns")
if (!file.exists(icns)) {
  ## Made from desktop/icon.png with the macOS tools sips and iconutil.
  set <- file.path(work, "icon.iconset"); dir.create(set)
  for (s in c(16, 32, 128, 256, 512)) {
    system2("sips", c("-z", s, s, file.path(repo, "desktop", "icon.png"), "--out",
                      file.path(set, sprintf("icon_%dx%d.png", s, s))), stdout = FALSE)
    system2("sips", c("-z", 2 * s, 2 * s, file.path(repo, "desktop", "icon.png"), "--out",
                      file.path(set, sprintf("icon_%dx%d@2x.png", s, s))), stdout = FALSE)
  }
  if (system2("iconutil", c("-c", "icns", set, "-o", icns)) != 0) stop("iconutil failed")
}
file.copy(icns, file.path(appdir, "icons", "icon.icns"))

## ---- 1. scaffold --------------------------------------------------------------
## shinyelectron also runs an unsigned electron-builder pass here; the real
## package is built in step 5, after the runtime is replaced.
Sys.setenv(CSC_IDENTITY_AUTO_DISCOVERY = "false")
shinyelectron::export(appdir = appdir, destdir = file.path(work, "out"), app_name = "MetaVidence",
                      runtime_strategy = "bundled", platform = "mac", arch = arch,
                      icon = icns, overwrite = TRUE, build = TRUE)
proj <- file.path(work, "out", "electron-app")
rt <- file.path(proj, "runtime", "R")
rscript <- Sys.glob(file.path(rt, c("*/bin/Rscript", "*/*/bin/Rscript")))
rscript <- rscript[grepl("portable-r-4\\.4\\.2", rscript)][1]
if (is.na(rscript)) stop("Bundled portable R 4.4.2 not found under ", rt)
cat("bundled R:", rscript, "\n")

## ---- 2 and 3. validated packages, then the check -------------------------------
run_r <- function(script) {
  st <- system2(rscript, c(file.path(repo, "desktop", script), shQuote(rt), shQuote(repo)))
  if (st != 0) stop(script, " failed with status ", st)
}
run_r("pin_validated_mac.R")
run_r("check_runtime.R")

## ---- 4. startup patches (same as the Windows build) -------------------------
## shinyelectron decides the R server is up by requesting the home page every
## 0.5 s and abandoning each request after 1 s. MetaVidence takes longer than
## that to build its interface, so every request was abandoned and the window
## gave up after 60 s on a server that was in fact running. The patched check
## waits up to 20 s per request and allows 3 minutes in total.
utils_js <- file.path(proj, "backends", "utils.js")
js <- readLines(utils_js, warn = FALSE)
start <- grep("^function waitForServer", js)
end <- start + which(js[(start + 1):length(js)] == "}")[1]
if (length(start) != 1 || is.na(end)) stop("waitForServer() not found in ", utils_js)
patched <- c(
  "function waitForServer(port, { timeout = 30000, interval = 500 } = {}) {",
  "  // Patched for MetaVidence (see desktop/build_mac.R).",
  "  timeout = Math.max(timeout, 180000);",
  "  return new Promise((resolve, reject) => {",
  "    const start = Date.now();",
  "    function retry() {",
  "      if (Date.now() - start > timeout) {",
  "        reject(new Error(`Server on port ${port} did not start within ${timeout}ms`));",
  "      } else {",
  "        setTimeout(check, interval);",
  "      }",
  "    }",
  "    function check() {",
  "      let settled = false;",
  "      const once = (fn) => (...args) => { if (!settled) { settled = true; fn(...args); } };",
  "      const req = http.get(`http://127.0.0.1:${port}/`, once((res) => { res.resume(); resolve(); }));",
  "      req.on('error', once(retry));",
  "      req.setTimeout(20000, once(() => { req.destroy(); retry(); }));",
  "    }",
  "    check();",
  "  });",
  "}")
js <- c(js[seq_len(start - 1)], patched, js[(end + 1):length(js)])
writeLines(js, utils_js)
nr_js <- file.path(proj, "backends", "native-r.js")
nr <- readLines(nr_js, warn = FALSE)
nr <- sub("waitForServer(actualPort, { timeout: 60000,", "waitForServer(actualPort, { timeout: 180000,", nr, fixed = TRUE)
## If R dies before the server is up, show the error at once instead of a
## loading screen for 3 minutes.
at <- grep("const msg = `R process exited unexpectedly (code ${code})`;", nr, fixed = TRUE)
if (length(at) != 1) stop("R process close handler not found in ", nr_js)
nr <- append(nr, c(
  "          // MetaVidence: fail fast (see desktop/build_mac.R). No effect once the server is ready.",
  "          reject(new Error(`${msg}\\n\\nR stderr output:\\n${stderr}`));"), after = at)
writeLines(nr, nr_js)

## ---- 5. sign, notarize, pack ------------------------------------------------
signed <- nzchar(Sys.getenv("CSC_LINK"))
if (!signed) {
  for (v in c("CSC_LINK", "CSC_KEY_PASSWORD", "CSC_INSTALLER_LINK", "CSC_INSTALLER_KEY_PASSWORD",
              "APPLE_ID", "APPLE_APP_SPECIFIC_PASSWORD", "APPLE_TEAM_ID")) {
    Sys.unsetenv(v)
  }
  message("No Apple certificate: building an UNSIGNED .dmg (for testing only)")
} else {
  if (!nzchar(Sys.getenv("CSC_INSTALLER_LINK"))) {
    stop("CSC_INSTALLER_LINK is empty: the .pkg needs the Developer ID Installer certificate")
  }
  Sys.unsetenv("CSC_IDENTITY_AUTO_DISCOVERY")
}
## The .pkg only when it can be signed: macOS blocks an unsigned installer.
targets <- if (signed) c("pkg", "dmg") else "dmg"
dir.create(file.path(proj, "build"), showWarnings = FALSE)
file.copy(file.path(repo, "desktop", "entitlements.mac.plist"), file.path(proj, "build"), overwrite = TRUE)
## .dmg window background (from desktop/dmg_background.R): the 1x and 2x PNGs
## joined into one .tiff, so Retina screens get the sharp copy.
bgs <- file.path(repo, "desktop", "dmg", c("background.png", "background@2x.png"))
if (system2("tiffutil", c("-cathidpicheck", shQuote(bgs), "-out",
                          shQuote(file.path(proj, "build", "background.tiff")))) != 0) {
  stop("tiffutil failed")
}

pj_path <- file.path(proj, "package.json")
pj <- jsonlite::read_json(pj_path)
pj$description <- "Meta-analysis without coding"
pj$author <- "Valbert Oliveira Costa Filho"
pj$license <- "GPL-3.0"
pj$build$productName <- "MetaVidence"
pj$build$directories$output <- "dist_mac"
pj$build$mac <- list(
  target = lapply(targets, function(t) list(target = t, arch = list(arch))),
  icon = "assets/icon.icns",
  category = "public.app-category.education",
  minimumSystemVersion = "12.0",
  hardenedRuntime = TRUE,
  gatekeeperAssess = FALSE,
  entitlements = "build/entitlements.mac.plist",
  entitlementsInherit = "build/entitlements.mac.plist",
  notarize = signed
)
## identity: null tells electron-builder not to sign at all.
if (!signed) pj$build$mac["identity"] <- list(NA)
## Positions match the arrow drawn in desktop/dmg_background.R.
pj$build$dmg <- list(
  title = "MetaVidence", artifactName = "MetaVidence-mac-${arch}.${ext}",
  background = "build/background.tiff", iconSize = 100,
  window = list(width = 540, height = 380),
  contents = list(list(x = 140, y = 185, type = "file"),
                  list(x = 400, y = 185, type = "link", path = "/Applications")))
## Always into /Applications. With isRelocatable (the default) the installer
## would instead update any other MetaVidence.app it finds on the disk, for
## example a copy left in Downloads.
pj$build$pkg <- list(artifactName = "MetaVidence-mac-${arch}.${ext}",
                     installLocation = "/Applications", isRelocatable = FALSE)
pj$build$appx <- NULL
writeLines(jsonlite::toJSON(pj, auto_unbox = TRUE, pretty = TRUE, na = "null"), pj_path)

old <- setwd(proj)
unlink("dist_mac", recursive = TRUE)
st <- system2("npx", c("electron-builder", "--mac", targets, paste0("--", arch), "--publish", "never"))
setwd(old)
if (st != 0) stop("electron-builder failed with status ", st)
found <- function(ext) {
  f <- list.files(file.path(proj, "dist_mac"), pattern = paste0("[.]", ext, "$"), full.names = TRUE)
  if (length(f) != 1) stop("Expected one .", ext, ", found ", length(f))
  f
}
out <- vapply(targets, found, "")

## electron-builder notarizes the app, not the installer around it. macOS
## refuses to run a downloaded .pkg that is not notarized itself, so it is
## sent to Apple here and the ticket is stapled to it. Apple's service has
## failed on a runner before ("Internet connection appears to be offline"),
## hence the retries.
if (signed) {
  pkg <- out[["pkg"]]
  ok <- FALSE
  for (try in 1:3) {
    log <- suppressWarnings(system2("xcrun", c("notarytool", "submit", shQuote(pkg),
      "--apple-id", shQuote(Sys.getenv("APPLE_ID")),
      "--password", shQuote(Sys.getenv("APPLE_APP_SPECIFIC_PASSWORD")),
      "--team-id", shQuote(Sys.getenv("APPLE_TEAM_ID")), "--wait"), stdout = TRUE, stderr = TRUE))
    cat(log, sep = "\n")
    if (any(grepl("status: Accepted", log, fixed = TRUE))) { ok <- TRUE; break }
    if (any(grepl("status: (Invalid|Rejected)", log))) break   # Apple said no: retrying will not help
    Sys.sleep(30)
  }
  if (!ok) stop("Notarization of ", basename(pkg), " failed")
  if (system2("xcrun", c("stapler", "staple", shQuote(pkg))) != 0) stop("stapler failed")
  if (system2("spctl", c("-a", "-vv", "-t", "install", shQuote(pkg))) != 0) {
    stop("Gatekeeper rejects ", basename(pkg))
  }
}

dir.create(file.path(repo, "desktop-dist"), showWarnings = FALSE)
file.copy(out, file.path(repo, "desktop-dist"), overwrite = TRUE)
file.copy(file.path(rt, "VERSIONS.txt"),
          file.path(repo, "desktop-dist", sprintf("VERSIONS-mac-%s.txt", arch)), overwrite = TRUE)
cat("built", basename(out), if (signed) "(signed and notarized)" else "(UNSIGNED)", "\n")
