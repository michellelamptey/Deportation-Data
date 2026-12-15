if (dir.exists(".r_packages")) .libPaths(c(normalizePath(".r_packages"), .libPaths()))
suppressPackageStartupMessages(library(tidyverse))
options(width=130, dplyr.summarise.inform=FALSE, warn=1)

dir.create("data/full",recursive=TRUE,showWarnings=FALSE)
dir.create("outputs/full",recursive=TRUE,showWarnings=FALSE)
log_step <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", paste0(..., collapse=""))
