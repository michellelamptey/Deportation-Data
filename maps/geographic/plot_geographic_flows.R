# Run in the extracted folder with Rscript maps.R
library(data.table)
library(sf)
library(ggplot2)
library(grid)
source("research_palettes.R")
pal=research_palettes$frequentist
font=if ("Atkinson Hyperlegible Next" %in% systemfonts::system_fonts()$family) "Atkinson Hyperlegible Next" else "sans"
f=fread("Facilities.csv")[conus==TRUE & visits>=1000]
r=fread("Routes.csv")[conus==TRUE & moves>=1000]
usa=st_read("states/cb_2024_us_state_20m.shp",quiet=TRUE)
usa=st_transform(usa[usa$STUSPS %in% c(setdiff(state.abb,c("AK","HI")),"DC"),],5070)
xy=st_coordinates(st_transform(st_as_sf(f,coords=c("lon","lat"),crs=4326),5070))/1000
f[,":="(x=xy[,1],y=xy[,2],X=xy[,1],Y=xy[,2])]
# Use identical offsets on both maps. Prevent coincident facility codes from hiding one another.
f[,rad:=pmax(24,83*sqrt(visits/max(visits)),75*sqrt(fifelse(resolved>=1000,rate,0,na=0)/.24))]
set.seed(814)
x=f$x+rnorm(nrow(f));y=f$y+rnorm(nrow(f))
for(step in 1:300){
 dx=outer(x,x,"-");dy=outer(y,y,"-")
 d=sqrt(dx^2+dy^2)+1e-7
 repel=pmax(outer(f$rad,f$rad,"+")+8-d,0)/d
 x=x+.32*rowSums(repel*dx)+.012*(f$x-x)
 y=y+.32*rowSums(repel*dy)+.012*(f$y-y)
}
f$X=x;f$Y=y
r[f,on=c(from="code"),":="(x=i.X,y=i.Y)]
r[f,on=c(to="code"),":="(u=i.X,v=i.Y)]
stopifnot(!anyNA(r[,.(x,y,u,v)]))
labs=c(JENATLA="Alexandria Staging",FSF="Florence Staging",PIC="Port Isabel SPC",MTGPCTX="Montgomery Processing",ADAMSMS="Adams County",PINEPLA="Pine Prairie",LAWINCI="Winn",FLO="Florence SPC",KRO="Krome North",JCRLYTX="Joe Corley",CCAFLAZ="Florence Correctional",BLBNATX="Bluebonnet",EAZ="Eloy",MSVPCPA="Moshannon Valley",MSF="Miami Staging",BOPMIM="Miami Federal",LIMESTX="Limestone",STCDFTX="South Texas",LSRDCTX="La Salle County",CCASDCA="Otay Mesa",SLRDCAZ="San Luis",PRLDCTX="Prairieland",EPSSFTX="El Paso Soft Sided",CACTYCA="California City",EROFCB="Camp East Montana",BASILLA="South Louisiana")
fmt=function(v)formatC(v,format="f",digits=0,big.mark=",")
pct=function(v)sprintf("%.1f%%",100*v)
txt=function(x,y,s,sz=12,col=pal[6],bold=FALSE,just="left")grid.text(s,x,y,just=just,gp=gpar(fontfamily=font,fontsize=sz,col=col,fontface=if(bold)"bold" else "plain"))
ln=function(x,x2,y,y2=y,col=pal[1],w=1)grid.lines(c(x,x2),c(y,y2),gp=gpar(col=col,lwd=w,lineend="round"))
draw=function(relative=FALSE,dpi=200){
 a=copy(f); b=copy(r)
 if(relative){
 a=a[resolved>=1000];b=b[resolved>=1000]
 a[,value:=rate];b[,value:=rate]
 }else{a[,value:=visits];b[,value:=moves]}
 setorder(a,-value);setorder(b,-value)
 a[,rank:=.I];b[,id:=.I]
 a[,size:=13*sqrt(value/max(value))]
 b[,width:=.14+3.7*(value/max(value))^.68]
 b[,shade:=.28+.68*(value/max(value))^.36]
 # Curved, directed links, with a mid-route arrow so endpoints remain legible.
 z=b[order(-id)][,.(t=seq(0,1,length.out=61)),by=id]
 z=b[z,on="id"]
 z[,length_km:=sqrt((u-x)^2+(v-y)^2)]
 z[,bend:=pmax(.55,ifelse(id<=12,ifelse(from=="KRO" | from=="STCDFTX",1050,680),ifelse(id<=40,420,210))/length_km)]
 z[,":="(px=(x+(u-x)*t-bend*t*(1-t)*(v-y))*1000,py=(y+(v-y)*t+bend*t*(1-t)*(u-x))*1000)]
 p=ggplot()+geom_sf(data=usa,fill="#F6F5F7",colour="#CBC8CF",linewidth=.24)+
 geom_path(data=z,aes(px,py,group=-id,linewidth=width,alpha=shade),color=pal[5],lineend="round")+
 geom_path(data=z[id<=40 & t>=.50 & t<=.60],aes(px,py,group=-id),colour=pal[6],linewidth=.4,arrow=arrow(type="closed",length=unit(1.7,"mm")))+
 geom_point(data=f[code %in% b$to & !code %in% a$code],aes(X*1000,Y*1000),color=pal[3],shape=1,size=1.3)+
 geom_point(data=a,aes(X*1000,Y*1000,size=size,fill=value),shape=21,colour="white",stroke=.46)+
 geom_text(data=a[rank<=6],aes(X*1000,Y*1000,label=rank),family=font,col="white",fontface="bold",size=3.3)+
 scale_size_identity()+scale_linewidth_identity()+scale_alpha_identity()+
 scale_fill_gradientn(colours=pal[3:6],limits=c(0,max(a$value)),values=c(0,.10,.30,1),guide="none")+
 coord_sf(datum=NA,expand=FALSE,xlim=c(-2510000,2360000),ylim=c(50000,3230000))+
 theme_void()+theme(plot.background=element_rect(fill="white",color=NA))
 file=if(relative)"Return-rates" else "Admissions"
 if(dpi==0) cairo_pdf(paste0(file,'.pdf'),width=17,height=10,bg='white') else ragg::agg_png(paste0(file,if(dpi<100)"-proof" else "",".png"),width=17,height=10,units="in",res=dpi,background="white")
 grid.newpage()
 print(p,vp=viewport(x=.345,y=.518,width=.665,height=.70),newpage=FALSE)
 txt(.028,.954,if(relative)"How often did people return to the facility they left?" else "Admissions and transfers across U.S. detention facilities",27,bold=TRUE)
 txt(.028,.90,if(relative)"Each percentage is the share of departures followed by a return to the origin later in the same stay, after one or more stops." else "Circle area shows facility admissions. Line thickness shows transfer volume for each direction of travel.",15,pal[4])
 ln(.028,.974,.864);ln(.686,.686,.845,.17)
 txt(.707,.818,if(relative)"Highest facility return rates" else "Most facility admissions",17,pal[5],TRUE)
 txt(.707,.477,if(relative)"Highest route return rates" else "Most frequent routes",17,pal[5],TRUE)
 for(i in 1:6){
 yy=.766-(i-1)*.046
 ln(.707,.972,yy-.017,col="#EFEDF1",w=3);ln(.707,.707+.265*a$value[i]/max(a$value),yy-.017,col=pal[4],w=3)
 txt(.707,yy,as.character(i),12,pal[4],TRUE)
 txt(.725,yy,paste0(labs[a$code[i]],", ",a$state[i]),13)
 txt(.972,yy,if(relative)pct(a$value[i])else fmt(a$value[i]),13,pal[5],TRUE,"right")
 yy=.426-(i-1)*.046
 ln(.707,.972,yy-.017,col="#EFEDF1",w=3);ln(.707,.707+.265*b$value[i]/max(b$value),yy-.017,col=pal[4],w=3)
 txt(.707,yy,paste(labs[b$from[i]],labs[b$to[i]],sep=" -> "),12.2)
 txt(.972,yy,if(relative)pct(b$value[i])else fmt(b$value[i]),12.6,pal[5],TRUE,"right")
 }
 ln(.707,.972,.524)
 txt(.03,.144,if(relative)"Facility rate" else "Admissions",12,pal[5],TRUE)
 txt(.357,.144,if(relative)"Route rate" else "Transfers",12,pal[5],TRUE)
 av=if(relative)c(.02,.1,.2) else c(5000,40000,120000)
 bv=if(relative)c(.05,.3,.8) else c(1000,10000,35000)
 for(i in 1:3){
 xx=.118+(i-1)*.078
 grid.circle(xx,.144,r=unit(13*sqrt(av[i]/max(a$value))*.375,"mm"),gp=gpar(fill=pal[5],col=NA))
 txt(xx+.019,.144,if(relative)pct(av[i])else fmt(av[i]),11)
 xx=.428+(i-1)*.083
 ln(xx,xx+.027,.144,col=pal[5],w=(.14+3.7*(bv[i]/max(b$value))^.68)*2.845)
 txt(xx+.034,.144,if(relative)pct(bv[i])else fmt(bv[i]),11)
 }
 ln(.028,.974,.107)
 txt(.028,.078,if(relative)"At least 1,000 departures with known outcomes per facility or directed route. Unresolved departures are excluded. The full network return rate was 5.7%." else "At least 1,000 admissions per facility or 1,000 transfers per directed route. Each continuous visit counts once, including transfers in and repeat visits.",11.6,pal[5])
 txt(.028,.048,"Contiguous U.S.  |  Stays beginning Oct 1, 2022 - Mar 8, 2026  |  HOLD and HUB codes excluded. Nearby symbols are spread apart. Arrows highlight leading routes.",11,pal[4])
 txt(.028,.022,"Sources   ICE detention records, U.S. Census Bureau (2024), GeoNames   /   Lines connect recorded stops and do not trace travel paths.",10,pal[4])
 dev.off()
}
for(v in c(FALSE,TRUE))for(dpi in c(240,0))draw(v,dpi)
