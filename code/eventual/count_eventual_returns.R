# Run from the project root. Uses only existing project inputs.
library(data.table)
setDTthreads(6)
out <- commandArgs(TRUE)[1]
if (is.na(out)) out <- "outputs/eventual"
dir.create(out,recursive=TRUE,showWarnings=FALSE)
save_tab <- function(x,n) fwrite(x,file.path(out,paste0(n,".csv")))
p <- as.data.table(readRDS("data/full/paths.rds"))
boundary <- as.POSIXct("2026-08-05",tz="UTC")
p[,id:=.I]
p <- p[exact & partition!="later"]
p[, terminal_time:=pmin(boundary,last_reliable,na.rm=TRUE)]
p[,exit_ok:=verified_exit & !interrupted & !is.na(end) & end<boundary]
print(p[,.(N=.N,earliest=min(begin),latest=max(begin))])
s <- readRDS("data/full/stint_keys.rds")
v <- data.table(id=p$id[match(s$stay_ID,p$stay)],code=as.character(s$detention_facility_code),at=s$book_in_date_time)
rm(s);invisible(gc())
v <- v[!is.na(id)]
v <- v[at < p$terminal_time[match(id,p$id)]]
setorder(v,id,at)
stopifnot(!anyNA(v$code), !anyDuplicated(v[,.(id,at)]))
nm <- fread(file.path(out,"names.csv"))
staging <- unique(nm[grepl("STAGING",name),code])
for(scope in c("centers","allcodes","no_staging")){
 z <- if(scope=="centers") v[!grepl("HOLD|HUB",code)] else copy(v)
 if(scope=="no_staging") z <- v[!grepl("HOLD|HUB",code) & !code %in% staging]
 z <- z[!duplicated(rleid(id,code))]
 z[,pos:=seq_len(.N)]
 z[,prev:=shift(pos),by=.(id,code)]
 z[,from:=shift(code)]
 z[id!=shift(id,fill=-1L),from:=NA_character_]
 z[,later_return:=FALSE]
 z[z$prev[!is.na(z$prev)]+1L,later_return:=TRUE]
 z[,rtn:=!is.na(prev)]
 z[,long:=rtn & pos-prev>2L]
 z[,first:=FALSE]
 z[z[rtn==TRUE,.(k=min(pos)),by=id]$k,first:=TRUE]
 z[,test:=p$partition[match(id,p$id)]=="test"]
 z[,exit_ok:=p$exit_ok[match(id,p$id)]]
 z[,out_long:=FALSE]
 z[z$prev[z$long]+1L,out_long:=TRUE]
 # Observed loops start at the most recent visit to the same code.
 idx <- which(z$rtn)
 loops <- data.table(path=vapply(idx,function(i)paste(z$code[z$prev[i]:i],collapse=" > "),character(1)),stops=z$pos[idx]-z$prev[idx]-1L,id=z$id[idx],test=z$test[idx])
 for(period in c("full","test")){
   y <- if(period=="full") z else z[test==TRUE]
   a <- if(period=="full") p else p[partition=="test"]
   ev <- if(scope=="centers") a$nohub_at else a$any_at
   yes <- !is.na(ev)&ev<a$terminal_time
   if(scope=="no_staging") yes <- a$id %in% y[first==TRUE,id]
   stopifnot(identical(sort(a$id[yes]),sort(y[first==TRUE,id])),sum(y$rtn)==sum(y$later_return))
   summary <- data.table(eligible=nrow(a),resolved=sum(yes|a$exit_ok),return_stays=sum(yes),
        visits=nrow(y),legs=sum(!is.na(y$from)),returns=sum(y$rtn),long_returns=sum(y$long),
        long_stays=uniqueN(y[long==TRUE,id]),first_long=sum(y$long & y$first),multiple=sum(y$rtn)-sum(yes),
        people=uniqueN(a$person[yes]))
   if(period=="test" && scope!="no_staging")stopifnot(summary$resolved==if(scope=="centers")116507 else 117484,summary$return_stays==if(scope=="centers")4816 else 15123)
   fac <- y[,.(visits=.N,stays=uniqueN(id),transfer_ins=sum(!is.na(from)),returns=sum(rtn),return_stays=uniqueN(id[rtn]),first_returns=sum(first),long_returns=sum(long)),by=code]
   legs <- y[!is.na(from),.(moves=.N,stays=uniqueN(id),returns_into_destination=sum(rtn),first_returns=sum(first),long_returns_into_destination=sum(long),eventual_returns_to_origin=sum(later_return),long_returns_to_origin=sum(out_long),unresolved_origin=sum(!exit_ok & !later_return)),by=.(from,to=code)]
   tag <- paste(scope,period,sep="_")
   print(tag);print(summary)
   l <- if(period=="full")loops else loops[test==TRUE]
   save_tab(l[,.(returns=.N,stays=uniqueN(id)),by=stops][order(stops)],paste0(tag,"_distance"))
   save_tab(l[,.(returns=.N,stays=uniqueN(id)),by=.(path,stops)][stays>=5L][order(-returns,path)],paste0(tag,"_loops"))
   stopifnot(sum(fac$returns)==sum(legs$eventual_returns_to_origin),sum(fac$long_returns)==sum(legs$long_returns_to_origin),sum(fac$visits-fac$stays)==nrow(l))
   if(scope=="no_staging") summary[,resolved:=NULL]
   save_tab(summary,paste0(tag,"_summary"))
   save_tab(fac[order(-returns,code)],paste0(tag,"_facilities"))
   save_tab(legs[order(-eventual_returns_to_origin,from,to)],paste0(tag,"_routes"))
 }
}
