## Fills the macOS app's bundled R library with the package versions of the
## Windows app, which are the ones the JCE validation ran on (R 4.4.2, meta
## 8.3-0, metafor 4.8-0, netmeta 3.2-0). Run with the BUNDLED portable Rscript,
## so binary packages are patched for it as they install:
##   <runtime/R>/portable-r-4.4.2-macos-<arch>/bin/Rscript pin_validated_mac.R <runtime/R> <repo>
##
## Packages without compiled code are installed at the exact Windows version
## from CRAN's source archive. Compiled packages need a macOS binary, which
## only exists for some versions, so they come from a dated Posit Package
## Manager snapshot (the date when meta 8.3-0 and metafor 4.8-0 were current).
## Every version that ends up in the app is written to runtime/R/VERSIONS.txt.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("usage: Rscript pin_validated_mac.R <runtime/R> <repo>")
rt   <- normalizePath(args[1], mustWork = TRUE)
repo <- normalizePath(args[2], mustWork = TRUE)

snapshot  <- "https://packagemanager.posit.co/cran/2026-04-10"
cran      <- "https://cloud.r-project.org"
validated <- c(meta = "8.3-0", metafor = "4.8-0", netmeta = "3.2-0")

if (getRversion() != "4.4.2") stop("Bundled R is ", getRversion(), "; the validation used 4.4.2.")
options(timeout = 600)

want <- read.delim(file.path(repo, "desktop", "validated-versions.txt"),
                   comment.char = "#", colClasses = "character")
lib <- file.path(rt, "library")
unlink(lib, recursive = TRUE)
dir.create(lib)
.libPaths(c(lib, .Library))

## ---- 1. packages that ship with R itself ------------------------------------
in_r <- installed.packages(lib.loc = .Library)
r_version_of <- in_r[match(want$package, rownames(in_r)), "Version"]
same_as_r <- !is.na(r_version_of) & r_version_of == want$version
todo <- want[!same_as_r, ]
cat(sum(same_as_r), "packages come with R 4.4.2;", nrow(todo), "to install\n")

## ---- 2. binaries from the dated snapshot -----------------------------------
install.packages(todo$package, lib = lib, repos = snapshot, type = "binary",
                 dependencies = FALSE, quiet = TRUE)
got <- installed.packages(lib.loc = lib)
missing <- setdiff(todo$package, rownames(got))
if (length(missing)) stop("Not installed from the snapshot: ", paste(missing, collapse = ", "))

## ---- 3. exact versions of the packages without compiled code ---------------
source_tarball <- function(p, v) {
  f <- file.path(tempdir(), paste0(p, "_", v, ".tar.gz"))
  for (u in c(sprintf("%s/src/contrib/Archive/%s/%s_%s.tar.gz", cran, p, p, v),
              sprintf("%s/src/contrib/%s_%s.tar.gz", cran, p, v))) {
    ok <- tryCatch(utils::download.file(u, f, quiet = TRUE, mode = "wb") == 0,
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(f)
  }
  stop("No source tarball for ", p, " ", v)
}
## R CMD INSTALL instead of install.packages(): install.packages() only WARNS
## when a source install fails, so netmeta once stayed at the snapshot's 3.3-1
## without a word. This stops with the installer's own output instead.
## Portable R's etc/Rprofile.site REPLACES .libPaths() with R's own library,
## so the installer's R process could not see the packages already in `lib`
## ("there is no package called 'htmltools'"). That profile only patches
## binary .so files, which these packages have none of, so the installer runs
## without it (R_PROFILE = an empty file) and gets `lib` through R_LIBS.
## The app itself is unaffected: it sets .libPaths() after the profile.
no_profile <- tempfile(fileext = ".R")
file.create(no_profile)
Sys.setenv(R_LIBS = lib, R_PROFILE = no_profile)   # read by the child R processes only
r_cmd_install <- function(src, p, v = NULL) {
  out <- suppressWarnings(system2(file.path(R.home("bin"), "R"),
                                  c("CMD", "INSTALL", "-l", shQuote(lib), shQuote(src)),
                                  stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status")
  ## DESCRIPTION's Version as written ("3.2-0"); packageVersion() would give "3.2.0".
  now <- tryCatch(utils::packageDescription(p, lib.loc = lib, fields = "Version"),
                  error = function(e) NA, warning = function(w) NA)
  if ((!is.null(st) && st != 0) || (!is.null(v) && !identical(now, v))) {
    cat(out, sep = "\n")
    stop("Installing ", p, if (!is.null(v)) paste0(" ", v), " failed (installed now: ", now, ")")
  }
}
for (i in seq_len(nrow(todo))) {
  p <- todo$package[i]; v <- todo$version[i]
  if (got[p, "Version"] == v || todo$compiled[i] == "yes") next
  cat("  ", p, got[p, "Version"], "->", v, "(source)\n")
  r_cmd_install(source_tarball(p, v), p, v)
}

## ---- 4. MetaVidence itself, from this repository ---------------------------
r_cmd_install(file.path(repo, "pkg"), "metavidence")

## ---- 5. check and record -----------------------------------------------------
got <- installed.packages(lib.loc = c(lib, .Library))
got <- got[!duplicated(got[, "Package"]), , drop = FALSE]
for (p in names(validated)) {
  if (!p %in% rownames(got) || got[p, "Version"] != validated[[p]]) {
    stop(p, " is ", got[p, "Version"], ", but the validation used ", validated[[p]], ".")
  }
}
have <- got[match(want$package, rownames(got)), "Version"]
off <- want$package[have != want$version]
lines <- c(paste("R", getRversion()),
           paste("metavidence", got["metavidence", "Version"]),
           sprintf("%s %s%s", want$package, have,
                   ifelse(have != want$version, paste0("  (Windows app: ", want$version, ")"), "")))
writeLines(lines, file.path(rt, "VERSIONS.txt"))
cat("validated:", paste(names(validated), got[names(validated), "Version"], collapse = ", "), "\n")
cat(length(off), "compiled packages differ from the Windows app:",
    if (length(off)) paste(off, collapse = ", ") else "none", "\n")
