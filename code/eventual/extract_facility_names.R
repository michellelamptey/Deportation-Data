library(data.table)
setDTthreads(5)
out <- commandArgs(TRUE)[1]
if(is.na(out))out <- "outputs/eventual"
dir.create(out,recursive=TRUE,showWarnings=FALSE)
q <- rbindlist(lapply(sprintf("data/processed/detention-stints-latest-%02d.csv",1:4),function(f){
x <- fread(f,select=c("detention_facility_code","detention_facility","city","state"),showProgress=FALSE)
x[, .N,by=.(code=detention_facility_code,name=detention_facility,city,state)]
}))
q <- q[,.(records=sum(N)),by=.(code,name,city,state)][order(-records,name)]
fwrite(q,file.path(out,"names.csv"))
