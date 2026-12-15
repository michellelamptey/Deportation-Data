library(data.table)
out <- commandArgs(TRUE)[1]
if(is.na(out))out <- "outputs/eventual"
key <- unique(fread(file.path(out,"names.csv")),by="code")
name_of <- function(x)key$name[match(x,key$code)]
for(file in list.files(out,pattern="_(routes|facilities)\\.csv$",full.names=TRUE)){
  x <- fread(file)
  if("moves" %in% names(x)){
    x[,":="(origin=name_of(from),destination=name_of(to),traffic_rank=frank(-moves,ties.method="min"),
      return_rank=frank(-eventual_returns_to_origin,ties.method="min"),long_rank=frank(-long_returns_to_origin,ties.method="min"))]
    setcolorder(x,c("from","origin","to","destination"))
  }else{
    x[,":="(facility=name_of(code),traffic_rank=frank(-visits,ties.method="min"),
      return_rank=frank(-returns,ties.method="min"),long_rank=frank(-long_returns,ties.method="min"))]
    setcolorder(x,c("code","facility"))
  }
  fwrite(x,file)
}
