## Smoke test of the R inside the macOS app, run in CI with the bundled Rscript:
##   <runtime/R>/portable-r-4.4.2-macos-<arch>/bin/Rscript check_runtime.R <runtime/R>
## Loads every package, checks the validated versions, runs one analysis per
## family and draws the plots to PNG. The pre-calculated forest below is the
## call that meta 9.0 broke ("non-finite location and/or size for viewport").
rt <- normalizePath(commandArgs(trailingOnly = TRUE)[1], mustWork = TRUE)
.libPaths(c(file.path(rt, "library"), .Library))

stopifnot(getRversion() == "4.4.2")
want <- c(meta = "8.3-0", metafor = "4.8-0", netmeta = "3.2-0")
for (p in names(want)) {
  v <- as.character(utils::packageDescription(p)$Version)
  if (v != want[[p]]) stop(p, " ", v, " (expected ", want[[p]], ")")
}
pkgs <- rownames(installed.packages(lib.loc = file.path(rt, "library")))
for (p in pkgs) loadNamespace(p)
cat(length(pkgs), "packages load\n")

out <- file.path(tempdir(), "mv-check")
dir.create(out, showWarnings = FALSE)
draw <- function(name, expr) {
  f <- file.path(out, paste0(name, ".png"))
  grDevices::png(f, width = 1600, height = 1000, res = 150)
  force(expr)
  grDevices::dev.off()
  if (file.size(f) < 5000) stop(name, " plot looks empty")
  cat("plot ok:", name, "\n")
}

## pairwise binary (meta) and its forest
bin <- meta::metabin(c(12, 18, 9, 31), c(120, 150, 95, 210), c(20, 24, 13, 40), c(118, 148, 97, 208),
                     studlab = LETTERS[1:4], sm = "RR")
draw("binary-forest", meta::forest(bin, layout = "RevMan5"))

## pre-calculated ratio effects on the log scale, as the app does it
pc <- meta::metagen(TE = log(c(0.78, 0.85, 0.71, 0.92)),
                    lower = log(c(0.61, 0.72, 0.54, 0.79)),
                    upper = log(c(0.95, 1.01, 0.93, 1.07)),
                    studlab = LETTERS[1:4], sm = "HR", transf = FALSE)
draw("precalc-forest", meta::forest(pc, layout = "RevMan5",
                                    label.left = "Favors Experimental",
                                    label.right = "Favors Control"))

## metafor
dat <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
fit <- metafor::rma(yi, vi, data = dat)
draw("metafor-funnel", metafor::funnel(fit))

## network (netmeta)
data(Senn2013, package = "netmeta")
nma <- netmeta::netmeta(TE, seTE, treat1, treat2, studlab, data = Senn2013, sm = "MD")
draw("netmeta-graph", netmeta::netgraph(nma))

## diagnostic accuracy uses lme4
d <- data.frame(study = rep(1:6, each = 2), sens = rep(c(1, 0), 6),
                pos = c(40, 8, 35, 10, 50, 6, 28, 9, 44, 7, 39, 12),
                n = c(50, 60, 45, 55, 60, 70, 35, 50, 52, 58, 48, 66))
g <- lme4::glmer(cbind(pos, n - pos) ~ sens + (1 | study), data = d, family = binomial)
stopifnot(is.finite(lme4::fixef(g)[1]))
cat("lme4 ok\n")

cat("runtime check passed:", paste(names(want), want, collapse = ", "), "\n")
