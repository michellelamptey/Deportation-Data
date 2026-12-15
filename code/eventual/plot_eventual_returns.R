library(ggplot2)
library(data.table)
source("code/full/research_palettes.R")
out <- commandArgs(TRUE)[1]
if(is.na(out))out <- "outputs/eventual"
f <- fread(file.path(out,"centers_full_facilities.csv"))
r <- fread(file.path(out,"centers_full_routes.csv"))
pal <- research_palettes$frequentist
font <- "Atkinson Hyperlegible Next"
lab <- c(JENATLA="Alexandria Staging",FSF="Florence Staging",PIC="Port Isabel SPC",MTGPCTX="Montgomery Processing",ADAMSMS="Adams County",PINEPLA="Pine Prairie",LAWINCI="Winn",FLO="Florence SPC",KRO="Krome North",JCRLYTX="Joe Corley",EROFCB="El Paso Camp East Montana", PRLDCTX="Prairieland",CCAFLAZ="Florence Correctional",BLBNATX="Bluebonnet",EAZ="Eloy",MSVPCPA="Moshannon Valley",MSF="Miami Staging",BOPMIM="Miami Federal",LIMESTX="Limestone",STCDFTX="South Texas",LSRDCTX="La Salle County",CCASDCA="Otay Mesa",SLRDCAZ="San Luis",FLDSSFS="Florida Soft-Sided South",EPC="El Paso SPC",JENADLA="Central Louisiana",DENICDF="Denver",POLKCTX="IAH Secure Adult")
nm <- function(x)ifelse(x %in% names(lab),lab[x],x)
f[,label:=paste0(nm(code),"  /  ",code)]
r[,label:=paste(nm(from),nm(to),sep="  ->  ")]
panel <- function(d,key,title,color,n=8){
 x <- copy(d)[order(-get(key),label)][1:n]
 x[,v:=get(key)]
 x[,label:=factor(label,levels=rev(label))]
 ggplot(x,aes(v,label))+
 geom_col(fill=color,width=.56)+
 geom_text(aes(label=scales::comma(v,accuracy=1)),hjust=-.14,size=4.2,family=font,colour=pal[6],fontface="bold")+
 scale_x_continuous(limits=c(0,max(x$v)*1.32),expand=c(0,0))+
 labs(title=title,x=NULL,y=NULL)+theme_minimal(base_family=font,base_size=13)+
 theme(panel.grid=element_blank(),axis.text.x=element_blank(),axis.text.y=element_text(colour=pal[6],size=12,margin=margin(r=7)),plot.title.position="plot",plot.title=element_text(size=16,face="bold",colour=pal[5],margin=margin(b=9)),plot.margin=margin(0,10,0,10))
}
draw <- function(file,title,subtitle,left,right,note){
 ragg::agg_png(file.path(out,paste0(file,".png")),width=15,height=7.2,units="in",res=180,background="white")
 grid::grid.newpage()
 line <- function(t,y,size,bold=FALSE,col=pal[6])grid::grid.text(t,x=.026,y=y,just="left",gp=grid::gpar(fontfamily=font,fontsize=size,col=col,fontface=if(bold)"bold" else "plain"))
 line(title,.928,25,TRUE);line(subtitle,.854,14,FALSE,pal[4])
 grid::grid.lines(x=c(.026,.974),y=c(.807,.807),gp=grid::gpar(col=pal[2]))
 print(left,vp=grid::viewport(x=.255,y=.454,width=.48,height=.62),newpage=FALSE)
 print(right,vp=grid::viewport(x=.745,y=.454,width=.48,height=.62),newpage=FALSE)
 line(note,.075,12,FALSE,pal[5])
 dev.off()
}
draw("Facility-returns","Alexandria Staging had the most visits. Florence Staging had the most returns.",
"Admissions from October 2022 through March 8, 2026   /   A return is a later visit to the same code during one stay.",
panel(f,"visits","Most visits, including first visits",pal[3]),panel(f,"returns","Most returns after an intervening stop",pal[5]),
"Visits are counted once per continuous stop. HOLD and HUB codes are excluded. The two rankings use separate scales.")
draw("Route-returns","Two routes out of Florence Staging led the return counts",
"Each route starts at the facility on the left. A return can follow any number of intervening stops during the stay.",
panel(r,"moves","Most outbound moves",pal[3]),panel(r,"eventual_returns_to_origin","Most moves followed by a return to origin",pal[5]),
"Arrows connect consecutive retained codes. Omitted HOLD or HUB stops may lie between them. Each panel has its own scale.")
draw("Longer-returns","Returns after two or more intervening stops",
"These counts exclude a reversal at the very next move. Each return is linked to the most recent departure from that facility.",
panel(f,"long_returns","Facilities visited again",pal[4]),panel(r,"long_returns_to_origin","First route out before the eventual return",pal[5]),
"Stops are counted after removing HOLD and HUB codes and combining adjacent repeats. Each panel has its own scale.")
lab <- c(lab,FIPCMGA="Folkston Main IPC",ELZICDF="Elizabeth",PIKCOPA="Pike County Jail",TOORANM="Torrance")
loops <- fread(file.path(out,"centers_full_loops.csv"))[stops>=2]
loops[,label:=vapply(strsplit(path," > ",fixed=TRUE),function(x)paste(nm(x),collapse="  ->  "),character(1))]
g <- panel(loops,"returns","",pal[5])+labs(title=NULL)+theme(plot.margin=margin(0,12,0,12))
ragg::agg_png(file.path(out,"Paths-returns.png"),width=15,height=7.2,units="in",res=180,background="white")
grid::grid.newpage()
line <- function(t,y,size,bold=FALSE,col=pal[6])grid::grid.text(t,x=.026,y=y,just="left",gp=grid::gpar(fontfamily=font,fontsize=size,col=col,fontface=if(bold)"bold" else "plain"))
line("The most common paths back after two or more stops",.928,25,TRUE)
line("Each row traces the entire sequence from departure to the next visit to the same facility code.",.854,14,FALSE,pal[4])
grid::grid.lines(x=c(.026,.974),y=c(.807,.807),gp=grid::gpar(col=pal[2]))
print(g,vp=grid::viewport(x=.5,y=.475,width=.97,height=.62),newpage=FALSE)
line("Counts include repeat trips. One stay can contribute to several paths, including overlapping sequences. HOLD and HUB codes are excluded.",.075,12,FALSE,pal[5])
dev.off()
