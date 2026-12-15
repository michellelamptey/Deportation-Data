source("code/full/initialize_analysis.R")
args <- commandArgs(TRUE)
stopifnot(args[1] %in% c("clean","admission"))
params <- list(dev_mode=FALSE,window=args[2])
tasks <- list.files(file.path("code",args[1]),pattern="^[0-9].*\\.R$",full.names=TRUE)
stopifnot(length(tasks)==if(args[1]=="clean") 23L else 15L)
for (task_file in sort(tasks,method="radix")) {
  log_step(task_file)
  source(task_file,encoding="UTF-8")
}
