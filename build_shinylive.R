## Builds the static shinylive (WebAssembly) version of MetaVidence.
## Output: ./docs, published on Cloudflare Pages (metavidence.com) with
##   npx wrangler pages deploy docs --project-name metavidence-teste --branch main
## GitHub Pages is no longer used: it cached files for 10 minutes and reset every
## file's ETag on each push, so returning visitors re-downloaded ~130 MB.
##
## shinylive::export() rewrites docs/ on every run, so anything that is not part
## of the export has to be re-applied here:
##   1. docs/_headers     : Cloudflare cache rules (see below)
##   2. the loading screen : the generated index.html has none, and the visitor
##                           would stare at a blank page for 30 to 60 seconds
##   3. docs/favicon.svg   : the tab icon, which the app cannot set from inside
##                           the iframe
##   4. docs/tutorials/    : the rendered Quarto pages
## Doing it by hand after each build is how it got lost before.

app_dir <- "shinylive_app"
out_dir <- "docs"
domain <- "metavidence.com"
loading_file <- "loading_screen.html"
favicon_file <- "favicon.svg"

## shinylive_app/ is disposable: it exists only because the export needs a folder
## with the app inside it. It is recreated here, so it stays out of the
## repository, and there is never a second copy of app.R to fall out of sync.
if (!dir.exists(app_dir)) dir.create(app_dir, recursive = TRUE)
for (f in c("app.R", "easymeta.css", "easymeta.js")) {
  file.copy(f, file.path(app_dir, f), overwrite = TRUE)
}

cat("shinylive version:", as.character(packageVersion("shinylive")), "\n")
cat("exporting", app_dir, "->", out_dir, "\n\n")

start <- Sys.time()
shinylive::export(app_dir, out_dir, quiet = FALSE)
cat("\nelapsed:", round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1), "min\n")

## ---- 1. cache rules -------------------------------------------------------
## The domain itself is attached in the Cloudflare dashboard (Pages > Custom
## domains), so no CNAME file is written any more.
unlink(file.path(out_dir, "CNAME"))

## Cache rules for Cloudflare Pages (GitHub Pages ignores this file). Package
## archives carry their version in the file name, so a new version is a new URL
## and they can be cached for a year. The R runtime and shinylive's own files
## keep their names across upgrades, so they get short lifetimes: a returning
## visitor never runs a stale shinylive.js against newer chunks for more than an
## hour. The rules never overlap, because Cloudflare joins the values of every
## rule that matches a path.
writeLines(c(
  "/shinylive/webr/packages/*",
  "  Cache-Control: public, max-age=31536000, immutable",
  "",
  "/shinylive/webr/vfs/*",
  "  Cache-Control: public, max-age=86400",
  "",
  "/shinylive/webr/:file",
  "  Cache-Control: public, max-age=86400",
  "",
  "/shinylive/:file",
  "  Cache-Control: public, max-age=3600",
  "",
  ## The tutorials' styles.css keeps its name across edits; without this the
  ## browser reused the old one for 4 hours and new layouts looked broken.
  "/tutorials/*",
  "  Cache-Control: public, max-age=0, must-revalidate"
), file.path(out_dir, "_headers"))


## ---- 2. loading screen, tab title and tab icon --------------------------
index_path <- file.path(out_dir, "index.html")
index <- paste(readLines(index_path, warn = FALSE), collapse = "\n")

## Title, description and link previews. The app itself is drawn by JavaScript
## inside an iframe, so without these a search engine sees almost no text here.
index <- sub("<title>[^<]*</title>", paste0(
  "<title>MetaVidence | Free Meta-analysis Software Without Coding</title>\n",
  "    <meta name=\"description\" content=\"Run pairwise, single-arm, pre-calculated, network ",
  "and diagnostic test accuracy meta-analyses without coding. Free, browser-based software ",
  "with downloadable plots and tables.\">\n",
  "    <link rel=\"canonical\" href=\"https://", domain, "/\">\n",
  "    <meta property=\"og:title\" content=\"MetaVidence | Meta-analysis Without Coding\">\n",
  "    <meta property=\"og:description\" content=\"Free software for running meta-analyses ",
  "in your browser, without coding.\">\n",
  "    <meta property=\"og:url\" content=\"https://", domain, "/\">\n",
  "    <meta property=\"og:type\" content=\"website\">"), index)
if (!grepl("name=\"description\"", index, fixed = TRUE)) {
  stop("Description was not injected. Check the <title> anchor in index.html.")
}

## The tab icon comes from the OUTER document. The app declares its own in
## app.R, but on the website shinylive mounts the app inside an iframe, and an
## iframe favicon never reaches the tab: that is why the site showed the generic
## globe while the locally running app already showed the logo. Here the same
## drawing is linked from index.html, which is the page the tab actually loads.
if (!file.exists(favicon_file)) {
  stop("Missing ", favicon_file, ". The tab icon would silently fall back to the browser globe.")
}
file.copy(favicon_file, file.path(out_dir, "favicon.svg"), overwrite = TRUE)

## The privacy policy (metavidence.com/privacy) is the URL given to the
## Microsoft Store listing. If it 404s, the Store can pull the app.
privacy_file <- "privacy.html"
if (!file.exists(privacy_file)) {
  stop("Missing ", privacy_file, ". The Store listing links to metavidence.com/privacy.")
}
file.copy(privacy_file, file.path(out_dir, "privacy.html"), overwrite = TRUE)

## Desktop apps: short links to share. The download instructions live in the
## tutorials (Get started > Desktop app). The Mac .dmg is too big for Cloudflare
## Pages (25 MB per file), so it stays on the GitHub release and /mac only
## redirects there; "latest" always points to the newest release, so these
## lines never change between versions.
writeLines(c(
  "/download  /tutorials/en/get-started#desktop  302",
  "/baixar    /tutorials/pt/get-started#desktop  302",
  "/mac       https://github.com/ValbertOCF/MetaVidence/releases/latest/download/MetaVidence-mac-arm64.dmg  302"
  ## Add once the Store listing is public:
  ## "/windows   https://apps.microsoft.com/detail/9NQCRHSW8P50  302"
), file.path(out_dir, "_redirects"))
index <- sub("</title>",
             "</title>
    <link rel=\"icon\" type=\"image/svg+xml\" href=\"favicon.svg\">",
             index, fixed = TRUE)

if (!grepl("rel=\"icon\"", index, fixed = TRUE)) {
  stop("Favicon link was not injected. Check the </title> anchor in index.html.")
}

if (!file.exists(loading_file)) {
  stop("Missing ", loading_file, ". The loading screen would be silently dropped.")
}
overlay <- paste(readLines(loading_file, warn = FALSE), collapse = "\n")

## Injected as the first child of <body>, BEFORE #root, so it paints on the
## first frame without waiting for shinylive.js to load.
index <- sub("<body>", paste0("<body>\n", overlay), index, fixed = TRUE)

if (!grepl("mv-boot", index, fixed = TRUE)) {
  stop("Loading screen was not injected. Check the <body> anchor in index.html.")
}
writeLines(index, index_path)

## ---- 3. tutorial pages ---------------------------------------------------
## Same reason as the cache rules: the export rewrites docs/, so the tutorials
## have to be put back here rather than by hand.
achar_quarto <- function() {
  no_path <- Sys.which("quarto")
  if (nzchar(no_path)) return(unname(no_path))
  candidatos <- c(
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe",
    "/usr/local/bin/quarto", "/usr/bin/quarto")
  for (cand in candidatos) if (file.exists(cand)) return(cand)
  ""
}

tutorial_src <- "tutorials"
tutorial_site <- file.path(tutorial_src, "_site")
quarto <- achar_quarto()

## One Quarto project per language, so each navbar comes out in its own
## language rather than being translated at render time.
idiomas <- c("pt", "en")

if (nzchar(quarto)) {
  cat("
renderizando os tutoriais
")
  for (idioma in idiomas) {
    st <- system2(quarto, c("render", shQuote(normalizePath(file.path(tutorial_src, idioma)))),
                  stdout = TRUE, stderr = TRUE)
    if (!dir.exists(file.path(tutorial_site, idioma))) {
      stop("Quarto did not produce ", file.path(tutorial_site, idioma), ":
",
           paste(utils::tail(st, 10), collapse = "
"))
    }
    ## Once (Nov 2026) a render produced the pages but not site_libs/, which
    ## holds every page's CSS and JS: the tutorials would have gone out unstyled.
    if (!dir.exists(file.path(tutorial_site, idioma, "site_libs"))) {
      stop("Quarto rendered ", idioma, " without site_libs/. Run build_shinylive.R again.")
    }
    cat("  ", idioma, "ok
")
  }
  ## The images are shared by both languages: they sit one level up and the
  ## pages reference them as ../img/. Without this copy they all break.
  file.copy(file.path(tutorial_src, "img"), tutorial_site, recursive = TRUE, overwrite = TRUE)
  ## Same for the citation files (RIS, BibTeX, EndNote) that how-to-cite links
  ## to as ../cite/.
  file.copy(file.path(tutorial_src, "cite"), tutorial_site, recursive = TRUE, overwrite = TRUE)
  file.copy(file.path(tutorial_src, "index.html"), tutorial_site, overwrite = TRUE)
} else if (!dir.exists(tutorial_site)) {
  ## Fail loudly: publishing without tutorials would leave the app's buttons
  ## pointing at a 404.
  stop("Quarto not found and ", tutorial_site, " does not exist. ",
       "Instale o Quarto ou renderize os tutoriais antes de reconstruir.")
} else {
  cat("
Quarto nao encontrado; usando ", tutorial_site, " ja renderizado
")
}

destino_tutoriais <- file.path(out_dir, "tutorials")
unlink(destino_tutoriais, recursive = TRUE)
dir.create(destino_tutoriais, recursive = TRUE, showWarnings = FALSE)
file.copy(list.files(tutorial_site, full.names = TRUE), destino_tutoriais,
          recursive = TRUE, overwrite = TRUE)

## ---- 4. robots.txt and sitemap.xml ----------------------------------------
## Also wiped by the export, so they are written here. The sitemap lists only the
## public pages (the app and the tutorials), never the WebAssembly files.
writeLines(c("User-agent: *", "Allow: /", "",
             paste0("Sitemap: https://", domain, "/sitemap.xml")),
           file.path(out_dir, "robots.txt"))
paginas <- unlist(lapply(idiomas, function(idioma) {
  html <- sort(list.files(file.path(destino_tutoriais, idioma), pattern = "[.]html$"))
  html <- setdiff(html, "404.html")
  ## Cloudflare Pages serves pages without the .html extension and redirects
  ## the .html form, so the sitemap lists the final addresses.
  paste0("https://", domain, "/tutorials/", idioma, "/", sub("[.]html$", "", sub("^index[.]html$", "", html)))
}))
urls <- unique(c(paste0("https://", domain, "/"), paste0("https://", domain, "/tutorials/"),
                 paste0("https://", domain, "/privacy"), paginas))
writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
             '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
             paste0("  <url><loc>", urls, "</loc></url>"),
             "</urlset>"),
           file.path(out_dir, "sitemap.xml"))

## ---- verificacao --------------------------------------------------------
final <- paste(readLines(index_path, warn = FALSE), collapse = "\n")
cat("\npost-export checks\n")
cat("  _headers       :", if (file.exists(file.path(out_dir, "_headers"))) "written" else "MISSING", "\n")
cat("  _redirects     :", if (file.exists(file.path(out_dir, "_redirects"))) "written" else "MISSING", "\n")
cat("  <title>        :", sub('.*<title>([^<]*)</title>.*', '\\1', final), "\n")
cat("  favicon        :",
    if (file.exists(file.path(out_dir, "favicon.svg")) &&
        grepl("rel=\"icon\"", paste(readLines(index_path, warn = FALSE), collapse = ""), fixed = TRUE))
      "linked" else "MISSING", "
")
cat("  loading screen :", if (grepl("id=\"mv-boot\"", final, fixed = TRUE)) "injected" else "MISSING", "\n")
cat("  #root present  :", if (grepl('id="root"', final, fixed = TRUE)) "yes" else "NO", "\n")
cat("  description    :", if (grepl('name="description"', final, fixed = TRUE)) "injected" else "MISSING", "\n")
cat("  sitemap        :", length(urls), "URLs | robots.txt",
    if (file.exists(file.path(out_dir, "robots.txt"))) "ok" else "MISSING", "\n")
n_tut <- vapply(idiomas, function(i)
  length(list.files(file.path(destino_tutoriais, i), pattern = "[.]html$")), integer(1))
cat("  tutorials      :", if (all(n_tut > 0))
      paste(paste0(idiomas, " ", n_tut), collapse = ", ") else "MISSING", "
")

files <- list.files(out_dir, recursive = TRUE, full.names = TRUE)
total_mb <- round(sum(file.info(files)$size) / 1024^2, 1)
cat("files:", length(files), "| total size:", total_mb, "MB\n")
