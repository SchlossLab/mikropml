#!/usr/bin/env Rscript

install.packages('remotes', repos = "https://cloud.r-project.org")

# TODO: Remove this workaround once BiocParallel 1.48.1 is available from Bioconductor.
# https://github.com/Bioconductor/BiocParallel/issues/290
remotes::install_github(
  'Bioconductor/BiocParallel',
  ref = '77c151e3475aea166d7aff744aca887727a7d1f6',
  upgrade = FALSE
)
stopifnot(packageVersion('BiocParallel') >= '1.48.1')

# install all dependencies, but do not upgrade already-installed pkg versions
remotes::install_local('/opt/mikropml', dependencies = TRUE, upgrade = FALSE)
# raise an error if mikropml was not actually installed
packageVersion('mikropml')

dir.create('/data')
readr::write_csv(
  tibble::as_tibble(installed.packages()),
  '/data/r-packages.csv'
)
