# Install missing packages only when explicitly invoked with Rscript run.R install.
geo <- c("sf","ggplot2","data.table","systemfonts","ragg","scales")
packages <- unique(c(read.csv("data/reference/full/r_packages.csv")$package,
                     geo,"vctrs","lme4"))
if (mode == "maps") packages <- geo
missing_packages <- function() packages[!vapply(packages,function(p)
  nzchar(system.file(package=p)),logical(1))]
needed <- missing_packages()
if (length(needed) && mode == "install")
  install.packages(needed,repos="https://cloud.r-project.org")
needed <- missing_packages()
if (length(needed)) stop("Missing packages: ",paste(needed,collapse=", "),
                         ". Run Rscript run.R install")
