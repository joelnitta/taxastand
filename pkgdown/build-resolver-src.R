# Build the files the in-browser resolver (pkgdown/assets/resolve/) needs from
# the package source:
# - taxastand-src.R: taxastand's R/ files in one script, which the page
#   evaluates under webR (no wasm build of the package needed)
# - taxastand-version.json: the package version and git commit, which the
#   page writes into the R script it offers for reproducing results
# Run from the package root: Rscript pkgdown/build-resolver-src.R
# (the pkgdown workflow runs it before building the site)
out_dir <- "pkgdown/assets/resolve"
files <- setdiff(
  list.files("R", pattern = "\\.[Rr]$", full.names = TRUE),
  file.path("R", c("data.R", "taxastand-package.R"))
)
out <- unlist(lapply(files, function(f) c(paste0("# ---- ", f), readLines(f), "")))
writeLines(out, file.path(out_dir, "taxastand-src.R"))

git <- function(...) {
  x <- tryCatch(
    suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  if (length(x) && is.null(attr(x, "status"))) x else character()
}
commit <- Sys.getenv("GITHUB_SHA", git("rev-parse", "HEAD"))
# uncommitted changes to R/ mean the commit does not match the code exactly
dirty <- length(git("status", "--porcelain", "--", "R")) > 0
version <- read.dcf("DESCRIPTION", fields = "Version")[1, 1]
writeLines(
  sprintf(
    '{"version": "%s", "commit": "%s", "dirty": %s}',
    version, if (length(commit)) commit else "", tolower(dirty)
  ),
  file.path(out_dir, "taxastand-version.json")
)
message(
  "Wrote ", length(files), " files (taxastand ", version, ", ",
  substr(commit, 1, 7), if (dirty) ", with uncommitted changes", ")"
)
