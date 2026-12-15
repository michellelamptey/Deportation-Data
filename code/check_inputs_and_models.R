scripts <- list.files(".",pattern="\\.R$",recursive=TRUE,full.names=TRUE)
for (script in scripts) parse(file=script,encoding="UTF-8")
inputs <- read.csv("data/reference/full/inputs.csv")
source("code/restore_compressed_inputs.R")
for (i in seq_len(nrow(inputs))) restore_csv(inputs$file[i],inputs$md5[i])
stopifnot(nrow(inputs)==6L, all(file.size(inputs$file)==inputs$size),
          identical(unname(tools::md5sum(inputs$file)),inputs$md5))
source("code/full/initialize_analysis.R")
source("code/full/load_label_queries.R")
source("code/full/load_prediction_methods.R")
stopifnot(nzchar(ice_label_sql()),nzchar(FEATURE_SQL))
set.seed(812)
x <- tibble(origin_rate=runif(300), traffic=rpois(300,6), weekend=rbinom(300,1,.3))
y <- runif(300) < x$origin_rate
for (i in which(!duplicated(candidates$model))) {
  spec <- candidates[i,]
  fit <- fit_one(spec,x,y)
  p <- predict_one(spec,fit,x,x$origin_rate)
  stopifnot(length(p)==length(y),all(is.finite(p)),all(p>=0 & p<=1))
}
message(length(scripts)," scripts parsed, six checksums matched, eight model types passed.")

