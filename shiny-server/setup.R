#!/usr/bin/env Rscript

setwd(this.path::this.dir())

dir.create(
  file.path("apps", "downstreamAnalysis", "libraries"),
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  file.path("apps", "downstreamAnalysis", "www"),
  recursive = TRUE,
  showWarnings = FALSE
)
fs::file_chmod(file.path("apps", "downstreamAnalysis", "www"), "a+w")

dir.create(
  "log",
  recursive = TRUE,
  showWarnings = FALSE
)
fs::file_chmod("log", "a+w")

for (package in c("rearrVis", "ggseqlogo")) {
  withr::with_libpaths(
    file.path("apps", "downstreamAnalysis", "libraries"),
    devtools::install(
      file.path("apps", "downstreamAnalysis", package),
      dependencies = FALSE
    )
  )
}
