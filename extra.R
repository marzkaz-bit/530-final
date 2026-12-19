##############################################################################
##############################################################################
##############################################################################
##############################################################################
## Replication code for:
## Zhukov, "Repression Works (just not in moderation)"
## Comparative Political Studies (conditionally accepted 11/2022)
## MAIN TEXT
##############################################################################
##############################################################################
##############################################################################
##############################################################################

# Print upon starting
print("**** Starting run2_main.R ****")


##############################################################################
##############################################################################
## Figure 2
## Geographic and temporal distribution of Chechnya data
##############################################################################
##############################################################################

##################################
# Lower pane: maps
##################################

# Clear workspace
rm(list=ls())
source("Code/functions.R")
out_dir <- "Output/"

# Units of analysis
geosetz <- c("GADM","PRIOGRID")
space.agg <- c("adm0","adm1","adm2","clea","prio","hex05")
space.ix <- c("ADM0_CODE","ADM1_CODE","ADM2_CODE","CLEA_CST","PRIO_CODE","HEX05_CODE")
time.agg <- c("year","month","week","day")
time.ix <- c("YEAR","YRMO","WID","TID")
cnt <- "RUS"
srz <- "yzCaucasus2000"

# Loop over geographic units
for(g0 in 1:length(geosetz)){
  
  # Select dataset
  geoset <- geosetz[g0]; print(geoset)
  if(geoset=="PRIOGRID"){a0 <- 5; space.agg[a0]; geoset_yr <- 2000}
  if(geoset%in%c("GADM")){a0 <- 3; space.agg[a0]; geoset_yr <- 2015}
  t0 <- 2; time.agg[t0]
  space.ixx <- space.ix[a0]
  time.ixx <- time.ix[t0]
  
  # Load data
  dat <- paste0("Data/EventData/xSub_",srz,"_",cnt,"_",geoset,geoset_yr,"_",toupper(space.agg[a0]),"_",toupper(time.agg[t0]),".RDS") %>% readRDS() %>% todt() %>% .[,eval(time.ix[t0]):=as.numeric(get(time.ix[t0]))] %>% .[,YEAR := get(time.ix[t0])%>%(function(x){floor(x/100)})] %>% .[,MONTH := get(time.ix[t0])%>%(function(x){ceiling(100*(x/100-floor(x/100)))})]
  newProj <- sf::st_crs("+proj=lcc +lat_1=30 +lat_2=62 +lat_0=0 +lon_0=45 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs ")
  map <- list.files(paste0("Data/Borders/"),full.names=TRUE) %>% grep(paste0(cnt,"_",geoset_yr,"_",toupper(space.agg[a0])),.,value=TRUE) %>% sf::st_read(quiet=TRUE) %>% sf::st_transform(newProj)
  map_ref <- list.files(paste0("Data/Borders/"),full.names=TRUE) %>% grep(paste0(cnt,"_2015_ADM1"),.,value=TRUE) %>% sf::st_read(quiet=TRUE) %>% todt() %>% .[ADM1_NAME%in%"Chechnya"] %>% sf::st_as_sf() %>% sf::st_transform(newProj)
  map <- map %>% sf::st_intersects(map_ref) %>% lengths() %>% (function(x){x>0}) %>% which() %>% map[.,]
  dat <- dat %>% .[get(space.ix[a0])%in%todt(map)[,space.ix[a0]%>%get()]]
  if(grepl("adm",space.agg[a0])){map <- map[map$ADM1_NAME%in%"Chechnya",]}
  
  # Untar and load world map
  list.files("Data/Borders",pattern="GADM_36_ADM0_wgs\\.tar",full.names=TRUE) %>% utils::untar(exdir=tempdir())
  wrld_gadm <- list.files(tempdir(),pattern="GADM_36_ADM0_wgs",full.names=TRUE) %>% sf::st_read(quiet=TRUE) %>% sf::st_transform(newProj)
  
  # Load country borders
  gadm0 <- list.files("Data/Borders",full.names=TRUE) %>% grep(paste0(cnt,"_",2015,"_ADM0"),.,value=TRUE) %>% sf::st_read(quiet=TRUE) %>% sf::st_transform(newProj)
  gadm1 <- list.files("Data/Borders",full.names=TRUE) %>% grep(paste0(cnt,"_",2015,"_ADM1"),.,value=TRUE) %>% sf::st_read(quiet=TRUE) %>% sf::st_transform(newProj)
  
  # Crop maps to Caucasus region
  reg.cauc <- c("Adyg","Chechnya","Dagestan","Ingush","Kabardin","Karachay","Krasnodar","North Ossetia","Stavropol")
  gadm1 <- gadm1[grepl(paste0(reg.cauc,collapse="|"),gadm1$ADM1_NAME),]
  gadm0 <- sf::st_crop(gadm0,sf::st_bbox(gadm1)%>%sf::st_as_sfc())
  
  # Date range
  drange <- dat[,paste0("(",min(YEAR),"-",max(YEAR),")")]
  if(dat[,YEAR%>%unique()%>%length()==1]){drange <- dat[,paste0("(",unique(YEAR),")")]}
  
  # Create map layers
  agg.data <- dat %>% .[,lapply(.SD,sum,na.rm=TRUE),.SDcols=c("SIDEA_ANY","SIDEB_ANY","ACTION_ANY"),by=c(space.ix[a0])]
  map <- merge(map,agg.data,by.x=space.ix[a0],by.y=space.ix[a0],all.x=T,all.y=F)
  bb <- sf::st_bbox(gadm1[gadm1$ADM1_NAME%in%"Chechnya",]); 
  bb_x2 <- (bb["xmax"]-bb["xmin"])/3; bb_y2 <- (bb["ymax"]-bb["ymin"])/3
  bb["xmin"] <- bb["xmin"]-bb_x2
  bb["xmax"] <- bb["xmax"]+bb_x2
  bb["ymin"] <- bb["ymin"]-bb_y2
  bb["ymax"] <- bb["ymax"]+bb_y2
  bb_proj <- bb%>%sf::st_as_sfc(crs=newProj)
  coords_wrld <- sf::st_centroid(wrld_gadm)%>%sf::st_coordinates()
  r <- which(wrld_gadm$NAME_0=="Russia")
  # r <- 1
  in_map <- c()
  for(r in 1:nrow(coords_wrld)){
    bb_1 <- sf::st_bbox(wrld_gadm[r,])
    bb_proj_1 <- bb_1%>%sf::st_as_sfc(crs=newProj)
    o_1 <- sf::st_intersects(bb_proj,bb_proj_1)%>%lengths()
    in_map <- c(in_map,ifelse(o_1==0,FALSE,TRUE))
  }
  
  # Subset world map
  cnt_in <- as.character(wrld_gadm$GID_0[in_map]) %>% .[!.%in%cnt]
  wrld_gadm <- wrld_gadm[wrld_gadm$GID_0%in%cnt_in,]
  basemap <- sf::st_crop(wrld_gadm%>%sf::st_buffer(0),y=bb_proj) %>% .[!.$GID_0%in%c("XCA","ATA"),]
  basemap_ru0 <- sf::st_crop(gadm0,y=bb_proj)
  basemap_ru1 <- sf::st_crop(gadm1,y=bb_proj)
  
  # Variables
  varz.list <- list(varz=c("ACTION_ANY","SIDEA_ANY","SIDEB_ANY"),labz=c("All violence","Govt. violence","Rebel violence"),palz=list(c("gray90","gray50","black"),c("gray90","gray50","black"),c("gray90","gray50","black")))
  
  # Loop over variables
  for(ll in 1:length(varz.list)){
    # Colors
    varz <- varz.list$varz[ll]
    labz <- varz.list$labz[ll]
    palz <- varz.list$palz[[ll]]
    if(space.agg[a0]=="prio"){
      v <- c(0, 10, 100, 1000, 10000, max(100000,max(as.data.frame(map)[,varz],na.rm=T)+1))
    }
    if(space.agg[a0]=="adm2"){
      v <- c(0, 100, 500, 1000, 5000, max(10000,max(as.data.frame(map)[,varz],na.rm=T)+1))    
    }
    res.palette <- grDevices::colorRampPalette(palz, alpha=.25)
    cols.pal <- res.palette(5)
    cols <- cols.pal[findInterval(as.data.frame(map)[,varz], v)]
    
    ###
    # Figure 2 (bottom)
    ###
    png(paste0(out_dir,"fig2_map_",space.agg[a0],"_",varz,".png"),height=4.8,width=7,units = "in",res=600)
    par(mar=c(0,0,0,0),xpd=NA)
    plot(bb_proj,border=NA)
    rect(xleft = bb["xmin"],xright = bb["xmax"],ybottom = bb["ymin"],ytop = bb["ymax"],border=NA,density=30,angle = 45,col = "grey80")
    rect(xleft = bb["xmin"],xright = bb["xmax"],ybottom = bb["ymin"],ytop = bb["ymax"],border=NA,density=30,angle = 315,col = "grey80")
    plot(basemap["geometry"],add=T,col="gray95",border="gray60",lwd=.5)
    plot(basemap_ru0["geometry"],add=T,col="gray95",border="gray60",lwd=.5)
    plot(map["geometry"],col=cols,add=T,border="white",lwd=ifelse(space.agg[a0]=="prio",1,1))
    plot(basemap_ru1["geometry"],col=NA,border=rgb(0.1,0.1,0.1,.25),lwd=2,add=T)
    leg.y <- seq(bb["ymin"],bb["ymax"],length.out = length(cols.pal)+1)
    lab.y <- leg.y[-1]-diff(leg.y)/2
    leg.x1 <- bb["xmax"]
    leg.x2 <- bb["xmax"]+(bb["xmax"]-bb["xmin"])/8
    cols.lab <- v[-1]-diff(v)
    cols.lab[1] <- paste0("<",cols.lab[2])
    cols.lab[-1] <- paste0(">",cols.lab[-1])
    for(l in 1:(length(leg.y)-1)){rect(xleft = leg.x1,xright = leg.x2,ybottom = leg.y[l],ytop = leg.y[l+1],border=NA,col=cols.pal[l])}
    text(x=leg.x2,y=lab.y,labels=cols.lab,pos=4,cex=2)
    ttl.x <- bb["xmin"]-(bb["xmax"]-bb["xmin"])/10
    ttl.y <- bb["ymin"]
    text(x=ttl.x,y=ttl.y,labels=labz,srt=90,pos=4,cex=4)
    dev.off()
  }
  
}


##################################
# Upper pane: timeplot
##################################

# Clear workspace
rm(list=ls())
source("Code/functions.R")
out_dir <- "Output/"

# Units of analysis
geosetz <- c("GADM","PRIOGRID")
space.agg <- c("adm0","adm1","adm2","clea","prio","hex05")
space.ix <- c("ADM0_CODE","ADM1_CODE","ADM2_CODE","CLEA_CST","PRIO_CODE","HEX05_CODE")
time.agg <- c("year","month","week","day")
time.ix <- c("YEAR","YRMO","WID","TID")
cnt <- "RUS"
srz <- "yzCaucasus2000"

# Ticker
ticker <- make_ticker(date_min=19910101)
ticker.labs <- rep("",nrow(ticker))
ticker.labs[grep("01$",ticker$DATE)] <- gsub("01$","",ticker[grep("01$",DATE),YRMO])
ticker.ticz <- which(ticker.labs!="")
ticker$LABS <- ticker.labs

# Import data
g0 <- 1; geoset <- geosetz[g0]
if(geoset%in%c("PRIOGRID")){a0 <- 5; space.agg[a0]; geoset_yr <- 2000}
if(geoset%in%c("GADM")){a0 <- 3; space.agg[a0]; geoset_yr <- 2015}
t0 <- 2; time.agg[t0]
data0 <- paste0("Data/EventData/xSub_",srz,"_",cnt,"_",geoset,geoset_yr,"_",toupper(space.agg[a0]),"_",toupper(time.agg[t0]),".RDS") %>% readRDS() %>% todt() %>% .[,eval(time.ix[t0]):=as.numeric(get(time.ix[t0]))] %>% .[,YEAR := get(time.ix[t0])%>%(function(x){floor(x/100)})] %>% .[,MONTH := get(time.ix[t0])%>%(function(x){ceiling(100*(x/100-floor(x/100)))})]
indata.t <- data0[,lapply(.SD,sum,na.rm=TRUE),.SDcols=c("ACTION_ANY","SIDEA_ANY","SIDEB_ANY"),by=c(time.ix[t0])] %>% merge(ticker,.,by=c(time.ix[t0]),all.x=TRUE)

# Date range
minyr <- as.numeric(as.character(indata.t[which(ACTION_ANY>0)[1],YEAR]))
dat.events <- which(indata.t$ACTION_ANY>0)
padz <- .66*c(1,12,52,365)[match(time.agg[t0],c("year","month","week","day"))]
X <- indata.t[YRMO>=YRMO[max(1,-padz+dat.events[1])]&YRMO<=YRMO[min(nrow(indata.t), padz+max(dat.events))],] %>% .[!duplicated(get(time.ix[t0]))] %>% .[,TID0 := .I]
if(nrow(na.omit(X))>0){ylimz <- range(X$SIDEA_ANY,na.rm=T); l.j <- pretty(range(X$SIDEA_ANY,na.rm=T))}

###
# Figure 2 (top)
###
png(paste0(out_dir,"fig2_time.png"),height=4,width=12,units="in",res=600)
par(mar=c(2,4,0.5,0))
plot(x=X$TID0,y=X$ACTION_ANY,ylim=ylimz,xaxt="n",yaxt="n",bty="n",col=NA,xlab="",ylab="")
axis(1,at =  which(grepl("01$",X$YRMO)&(!duplicated(X$YRMO,fromLast = FALSE))),labels=substr(X$YRMO,1,4)[which(grepl("01$",X$YRMO)&(!duplicated(X$YRMO,fromLast = FALSE)))],cex.axis=1.5)
axis(1,at=which(grepl("001$|501$",X$YRMO)&(!duplicated(X$YRMO,fromLast = FALSE))),labels=NA,lwd=0,lwd.ticks=2)
l.i <- pretty(which(X$LABS!=""))
l.i <- l.i[l.i<=nrow(X)]
l.j <- l.j[l.j%%1==0]
axis(2,at = l.j,las=1,cex.axis=1.5)
abline(h=l.j,col="black",lwd=.5,lty=3)
abline(h=l.j+diff(l.j)[1]/2,col="black",lwd=.5,lty=3)
abline(v=which(grepl("01$",X$YRMO)&(!duplicated(X$YRMO,fromLast = FALSE))),lwd=.5,col="black",lty=3)
rect(xleft = X$TID0+.1,xright = X$TID0+.45,ybottom = rep(0,nrow(X)),ytop = X$SIDEA_ANY,col="white",border="black")
rect(xleft = X$TID0+.55,xright = X$TID0+.9,ybottom = rep(0,nrow(X)),ytop = X$SIDEB_ANY,col="black",border="black")
legend(x="topleft",fill=c("white","grey20"),legend = c("Government violence","Rebel violence"),bty="n",border=c("black","black"),cex=1.75)
dev.off()



##############################################################################
##############################################################################
## Figure 3: Covariate imbalance
## Figure 4: Dose-response function, violence in Chechnya (district-month)
## Figure A1.1: Dose-response function, violence in Chechnya (grid cell-month)
##############################################################################
##############################################################################

# Clear workspace
rm(list=ls())
source("Code/functions.R")
out_dir <- "Output/"

# Units of analysis
geosetz <- c("GADM","PRIOGRID")
space.agg <- c("adm0","adm1","adm2","clea","prio","hex05")
space.ix <- c("ADM0_CODE","ADM1_CODE","ADM2_CODE","CLEA_CST","PRIO_CODE","HEX05_CODE")
time.agg <- c("year","month","week","day")
time.ix <- c("YEAR","YRMO","WID","TID")
cnt <- "RUS"
srz <- "yzCaucasus2000"

# Choose geographic units (change to g0 = 2 for PRIOGRID)
g0 <- 1

##################################
# 0. Load and pre-process data
##################################

# Select dataset
geoset <- geosetz[g0]; print(geoset)
if(geoset=="PRIOGRID"){a0 <- 5; space.agg[a0]; geoset_yr <- 2000}
if(geoset%in%c("GADM")){a0 <- 3; space.agg[a0]; geoset_yr <- 2015}
t0 <- 2; time.agg[t0]
space.ixx <- space.ix[a0]
time.ixx <- time.ix[t0]

# Time matrix
ticker <- make_ticker(date_min=20000101,date_max=20121231)
map <- list.files(paste0("Data/Borders/"),full.names=TRUE) %>% grep(paste0(cnt,"_",geoset_yr,"_",toupper(space.agg[a0])),.,value=TRUE) %>% sf::st_read(quiet=TRUE) 
ticker[,DATE%>%class()]

# Load data
events <- list.files("Data/EventData",pattern=paste0(srz,"_",cnt,"_event"),full.names=TRUE) %>% readRDS() %>% todt() %>% .[,SIDEA_IND_v2 := INITIATOR_SIDEA*apply(.SD,1,function(x){1*(sum(x))}),.SDcols=grep("AIRSTRIKE|ARREST|ARTILLERY|BOMB|ABUSE|DISPLACE|ROCKET|SIEGE",names(.),value=TRUE)] %>% .[,SIDEA_DIR_v2 := INITIATOR_SIDEA*apply(.SD,1,function(x){1*(sum(x))}),.SDcols=grep("AMBUSH|KIDNAP|PROPERTY|ARMOR|FIREFIGHT|KILLING|RAID",names(.),value=TRUE)] %>% merge(ticker,by="DATE",all.x=TRUE,all.y=FALSE)
dat <- events %>% sf::st_as_sf(coords=c("LONG","LAT"),crs=4326) %>% sf::st_intersects(map) %>% as.data.frame() %>% todt() %>% .[,eval(space.ixx) := col.id %>% todt(map)[.,get(space.ixx)]] %>% .[,eval(grep(paste0("^SIDE|",time.ixx),names(events),value=TRUE)) := row.id %>% events[.] %>%  .[,.SD,.SDcols=grep(paste0("^SIDE|",time.ixx),names(.),value=TRUE)]] %>% .[,lapply(.SD,sum,na.rm=TRUE),.SDcols=grep("^SIDE",names(.),value=TRUE),by=c(space.ixx,time.ixx)] %>% list(.,data.table::data.table(space=todt(map)[,get(space.ixx)%>%rep(each=length(ticker[,get(time.ixx)%>%unique()]))],time=ticker[,get(time.ixx)%>%unique()%>%rep(length(todt(map)[,get(space.ixx)]))]) %>% data.table::setnames(c(space.ixx,time.ixx))) %>% data.table::rbindlist(fill=TRUE) %>% .[!duplicated(paste0(get(space.ixx),"_",get(time.ixx)))] %>% .[,lapply(.SD,tidyr::replace_na,replace=0)] %>% .[order(get(space.ixx),get(time.ixx))] %>% .[,eval(time.ix[t0]):=as.numeric(get(time.ix[t0]))] %>% .[,YEAR := get(time.ix[t0])%>%(function(x){floor(x/100)})] %>% .[,MONTH := get(time.ix[t0])%>%(function(x){ceiling(100*(x/100-floor(x/100)))})]

# Subset
map_ref <- list.files(paste0("Data/Borders/"),full.names=TRUE) %>% grep(paste0(cnt,"_2015_ADM1"),.,value=TRUE) %>% sf::st_read(quiet=TRUE) %>% todt() %>% .[ADM1_NAME%in%"Chechnya"] %>% sf::st_as_sf() 
map <- map %>% sf::st_intersects(map_ref) %>% lengths() %>% (function(x){x>0}) %>% which() %>% map[.,]
dat <- dat %>% .[get(space.ix[a0])%in%todt(map)[,space.ix[a0]%>%get()]]

# Covariates
weather <- list.files(paste0("Data/Covariates/"),pattern=paste0("NOAAv501_",cnt,"_",geoset,geoset_yr),full.names=TRUE) %>% grep(toupper(space.agg[a0])%>%paste0("\\."),.,value=TRUE) %>% readRDS() %>% todt() %>% .[get(space.ix[a0])%in%dat[,space.ix[a0]%>%get()]&get(time.ix[t0])%in%dat[,get(time.ix[t0])]] %>% .[,.SD,.SDcols=c(space.ix[a0],time.ix[t0],"NOAA_TEMP","NOAA_RAIN")] %>% .[,eval(time.ix[t0]):=as.numeric(get(time.ix[t0]))]
elevation <- list.files(paste0("Data/Covariates/"),pattern=paste0("ETOPO1_",cnt,"_",geoset,geoset_yr),full.names=TRUE) %>% grep(toupper(space.agg[a0])%>%paste0("\\."),.,value=TRUE) %>% readRDS() %>% todt() %>% .[get(space.ix[a0])%in%dat[,space.ix[a0]%>%get()]] %>% .[,.SD,.SDcols=c(space.ix[a0],grep("ELEV|SLOPE",names(.),value=TRUE))]
pop_na <- data.table::data.table(space = dat[,space.ix[a0]%>%get()] %>% unique() %>% rep(length(1975:2020))) %>% .[,YEAR := (1975:2020) %>% rep(each=length(unique(space)))] %>% .[,c("GHS_POP_COUNT","GHS_POP_KM2","GHS_POP_COUNT_LI","GHS_POP_KM2_LI","GHS_POP_COUNT_MR","GHS_POP_KM2_MR"):=NA_real_] %>% data.table::setnames("space",space.ix[a0])
pop <- list.files(paste0("Data/Covariates/"),pattern=paste0("GHS_",cnt,"_",geoset,geoset_yr),full.names=TRUE) %>% grep(toupper(space.agg[a0])%>%paste0("\\."),.,value=TRUE); if(length(pop)>0){pop <- readRDS(pop) %>% todt() %>% .[get(space.ix[a0])%in%dat[,space.ix[a0]%>%get()]] %>% .[,.SD,.SDcols=c(space.ix[a0],"YEAR",grep("POP",names(.),value=TRUE))]} else {pop <- pop_na}
X_FE <- dat %>% .[,model.matrix(~as.factor(get(space.ix[a0])))] %>% .[,-1] %>% todt() %>% data.table::setnames(names(.)%>%stringr::str_split("\\)\\)",simplify=TRUE)%>% .[,2] %>% paste0("X_FE_",.))
X_YR <- dat %>% .[,model.matrix(~as.factor(YEAR))] %>% .[,-1] %>% todt() %>% data.table::setnames(names(.)%>%stringr::str_split("YEAR\\)",simplify=TRUE)%>% .[,2] %>% paste0("X_YR_",.))
X_MO <- dat %>% .[,model.matrix(~as.factor(MONTH))] %>% .[,-1] %>% todt() %>% data.table::setnames(names(.)%>%stringr::str_split("MONTH\\)",simplify=TRUE)%>% .[,2] %>% paste0("X_MO_",.))

# Merge, code variables, etc.
dat <- dat %>% 
  zmerge(weather,byz=c(space.ix[a0],time.ix[t0])) %>% 
  zmerge(elevation,byz=c(space.ix[a0])) %>% 
  zmerge(pop,byz=c(space.ix[a0],"YEAR")) %>% 
  .[order(get(space.ix[a0]),get(time.ix[t0]))] %>% 
  .[,Y :=SIDEB_ANY] %>% 
  .[,c("TREAT","TREAT_IND","TREAT_SEL","X_RAIN","X_TEMP","X_YLAG") := data.table::shift(.SD, 1, type="lag"),.SDcols=c("SIDEA_ANY","SIDEA_IND_v2","SIDEA_DIR_v2","NOAA_RAIN","NOAA_TEMP","Y"),by=get(space.ix[a0])] %>%
  .[,c("X_ELEV","X_POP") := .(ETOPO_ELEV_SD,GHS_POP_COUNT_MR)] %>% 
  dplyr::bind_cols(X_FE) %>% dplyr::bind_cols(X_YR) %>% dplyr::bind_cols(X_MO) %>% 
  .[,TIME := get(time.ix[t0])%>%as.factor()%>%as.numeric()] %>% 
  .[,xNA := apply(.SD,1,function(x){sum(is.na(x))==0}),.SDcols=grep("^Y$|^TREAT$|^X_*",names(.),value=TRUE)] %>% 
  .[,Y_bc := forecast::BoxCox(Y, forecast::BoxCox.lambda(Y)) %>% scale()] %>%
  .[,Y_bc_ := forecast::BoxCox(Y, forecast::BoxCox.lambda(Y))] %>% 
  .[,TREAT_bc := forecast::BoxCox(TREAT, forecast::BoxCox.lambda(TREAT)) %>% scale()] %>%
  .[,TREAT_bc_ := forecast::BoxCox(TREAT, forecast::BoxCox.lambda(TREAT))] %>%
  .[,Y_log := log(Y+1) %>% scale()] %>%
  .[,Y_log_ := log(Y+1)] %>%
  .[,TREAT_log := log(TREAT+1) %>% scale()] %>%
  .[,TREAT_log_ := log(TREAT+1)] %>% 
  .[,X_RAIN_SD := scale(X_RAIN),by=c(space.ix[a0],"MONTH")] %>%
  .[,X_TEMP_SD := scale(X_TEMP),by=c(space.ix[a0],"MONTH")] %>% 
  .[,TREAT_IND_bc := forecast::BoxCox(TREAT_IND, forecast::BoxCox.lambda(TREAT_IND)) %>% scale()] %>%
  .[,TREAT_IND_bc_ := forecast::BoxCox(TREAT_IND, forecast::BoxCox.lambda(TREAT_IND))] %>%
  .[,TREAT_IND_log := log(TREAT_IND+1) %>% scale()] %>%
  .[,TREAT_IND_log_ := log(TREAT_IND+1)] %>% 
  .[,TREAT_SEL_bc := forecast::BoxCox(TREAT_SEL, forecast::BoxCox.lambda(TREAT_SEL)) %>% scale()] %>%
  .[,TREAT_SEL_bc_ := forecast::BoxCox(TREAT_SEL, forecast::BoxCox.lambda(TREAT_SEL))] %>%
  .[,TREAT_SEL_log := log(TREAT_SEL+1) %>% scale()] %>%
  .[,TREAT_SEL_log_ := log(TREAT_SEL+1)] 
dat

# Check normality
vxx <- c("Y","TREAT","Y_bc","TREAT_bc","Y_bc_","TREAT_bc_","Y_log","TREAT_log","Y_log_","TREAT_log_"); for(v in seq_along(vxx)){ vx <- dat[,get(vxx[v])]; print(paste(vxx[v],"// Shapiro p",round(shapiro.test(sample(vx,1000,replace = TRUE))[[2]],2),paste(", Skew",round(moments::skewness(vx, na.rm = TRUE),2),", Kurt",round(moments::kurtosis(vx, na.rm = TRUE),2)),", Mean",round(mean(vx, na.rm = TRUE),2),", Var",round(var(vx, na.rm = TRUE),2)))}
# Box-Cox gives closest approximation to normality

##################################
# 1. Estimate GPS weights
##################################

# Select covariates
xvarz <- grep(pattern="^X_",names(dat),value=TRUE) %>% .[!.%in%c("X_POP","X_RAIN","X_TEMP","X_ELEV","X_YLAG")]
X <- dat %>% .[,.SD,.SDcols=c(space.ix[a0],time.ix[t0],grep("^Y|^TREAT",names(.),value=TRUE),xvarz,"YEAR","MONTH")] %>% na.omit()

# Hirano-Imbens 2004
tz <- X %>% .[,seq(min(TREAT,na.rm=TRUE),max(TREAT,na.rm=TRUE),length.out=100)]
tz_ind <- X %>% .[,seq(min(TREAT_IND,na.rm=TRUE),max(TREAT_IND,na.rm=TRUE),length.out=100)]
tz_sel <- X %>% .[,seq(min(TREAT_SEL,na.rm=TRUE),max(TREAT_SEL,na.rm=TRUE),length.out=100)]
hi_fit <- causaldrf::hi_est(Y = Y_log_,treat = TREAT,treat_formula = as.formula(paste("TREAT~",paste(xvarz,collapse="+"))),outcome_formula = Y_log_~TREAT+I(TREAT^2)+gps+I(gps^2)+TREAT*gps,data = X,grid_val = tz, treat_mod = "NegBinom")
hi_fit_ind <- causaldrf::hi_est(Y = Y_log_,treat = TREAT_IND,treat_formula = as.formula(paste("TREAT_IND~",paste(xvarz,collapse="+"))),outcome_formula = Y_log_~TREAT_IND+I(TREAT_IND^2)+gps+I(gps^2)+TREAT_IND*gps,data = X,grid_val = tz_ind, treat_mod = "NegBinom")
hi_fit_sel <- causaldrf::hi_est(Y = Y_log_,treat = TREAT_SEL,treat_formula = as.formula(paste("TREAT_SEL~",paste(xvarz,collapse="+"))),outcome_formula = Y_log_~TREAT_SEL+I(TREAT_SEL^2)+gps+I(gps^2)+TREAT_SEL*gps,data = X,grid_val = tz_sel, treat_mod = "NegBinom")
X <- X %>% .[,GPS_HI := hi_fit$t_mod$fitted.values] %>% .[,W_HI := 1/GPS_HI] %>% 
  .[,GPS_HI_IND := hi_fit_ind$t_mod$fitted.values] %>% .[,W_HI_IND := 1/GPS_HI_IND] %>%
  .[,GPS_HI_SEL := hi_fit_sel$t_mod$fitted.values] %>% .[,W_HI_SEL := 1/GPS_HI_SEL]

# CBPS
cbps_fit <- CBPS::CBPS(formula=as.formula(paste0("TREAT_bc~ ",paste(xvarz,collapse="+"))),data=X,ATT = 0,standardize = TRUE, method="exact")
cbps_fit_ind <- CBPS::CBPS(formula=as.formula(paste0("TREAT_IND_bc~ ",paste(xvarz,collapse="+"))),data=X,ATT = 0,standardize = TRUE, method="exact")
cbps_fit_sel <- CBPS::CBPS(formula=as.formula(paste0("TREAT_SEL_bc~ ",paste(xvarz,collapse="+"))),data=X,ATT = 0,standardize = TRUE, method="exact")
X <- X %>% .[,GPS_CBPS := cbps_fit$fitted.values] %>% .[,W_CBPS := cbps_fit$weights] %>% .[,GPS_CBPS_IND := cbps_fit_ind$fitted.values] %>% .[,W_CBPS_IND := cbps_fit_ind$weights] %>% .[,GPS_CBPS_SEL := cbps_fit_sel$fitted.values] %>% .[,W_CBPS_SEL := cbps_fit_sel$weights]

# npCBPS
npcbps_fit <- CBPS::npCBPS(formula=as.formula(paste0("TREAT_bc ~ YEAR + MONTH + X_RAIN_SD + X_TEMP_SD + ",paste0(xvarz[grep("X_FE",xvarz)],collapse=" + "))),data=X,ATT = 0,standardize = TRUE,print.level = 1,corprior = 1e-5)
npcbps_fit_ind <- CBPS::npCBPS(formula=as.formula(paste0("TREAT_IND_bc ~ YEAR + MONTH + X_RAIN_SD + X_TEMP_SD + ",paste0(xvarz[grep("X_FE",xvarz)],collapse=" + "))),data=X,ATT = 0,standardize = TRUE,print.level = 1,corprior = 1e-5)
npcbps_fit_sel <- CBPS::npCBPS(formula=as.formula(paste0("TREAT_SEL_bc ~ YEAR + MONTH + X_RAIN_SD + X_TEMP_SD + ",paste0(xvarz[grep("X_FE",xvarz)],collapse=" + "))),data=X,ATT = 0,standardize = TRUE,print.level = 1,corprior = 1e-5)
X <- X %>% .[,W_npCBPS := npcbps_fit$weights] %>% .[,W_npCBPS_IND := npcbps_fit_ind$weights] %>% .[,W_npCBPS_SEL := npcbps_fit_sel$weights]

# Common support
cs.restrict <- FALSE
nclaz <- 3
dat.o <- X
{
  dat.o <- causaldrf::overlap_fun(Y = Y_log_,treat = TREAT,treat_formula = as.formula(paste("TREAT~",paste(xvarz,collapse="+"))),data_set = X,n_class = nclaz,treat_mod = "Normal") %>% .$overlap_dataset
  dat.o_ind <- causaldrf::overlap_fun(Y = Y_log_,treat = TREAT_IND,treat_formula = as.formula(paste("TREAT_IND~",paste(xvarz,collapse="+"))),data_set = X,n_class = nclaz,treat_mod = "Normal") %>% .$overlap_dataset
  dat.o_sel <- causaldrf::overlap_fun(Y = Y_log_,treat = TREAT_SEL,treat_formula = as.formula(paste("TREAT_SEL~",paste(xvarz,collapse="+"))),data_set = X,n_class = nclaz,treat_mod = "Normal") %>% .$overlap_dataset
}
X %>% .[,common_support := paste(get(space.ix[a0]),get(time.ix[t0]))%in%dat.o[,paste(get(space.ix[a0]),get(time.ix[t0]))]] %>% 
  .[,common_support_ind := paste(get(space.ix[a0]),get(time.ix[t0]))%in%dat.o_ind[,paste(get(space.ix[a0]),get(time.ix[t0]))]] %>% 
  .[,common_support_sel := paste(get(space.ix[a0]),get(time.ix[t0]))%in%dat.o_sel[,paste(get(space.ix[a0]),get(time.ix[t0]))]]

###
# Figures 3 and A1.1: Balance boxplot
###
xvarz <- names(dat.o) %>% grep("^X_",.,value=TRUE) %>% .[!grepl("^X_YM",.)]
uw_cor <- stats::cov.wt(dat.o[,.SD,.SDcols=c("TREAT",xvarz)],wt=rep(1,nrow(dat.o))/nrow(dat.o),cor=TRUE,center = TRUE)
hi_cor <- stats::cov.wt(dat.o[,.SD,.SDcols=c("TREAT",xvarz)],wt = dat.o$W_HI,cor=TRUE,center = TRUE)
cbps_cor <- stats::cov.wt(dat.o[,.SD,.SDcols=c("TREAT",xvarz)],wt = dat.o$W_CBPS,cor=TRUE,center = TRUE)
npcbps_cor <- stats::cov.wt(dat.o[,.SD,.SDcols=c("TREAT",xvarz)],wt = dat.o$W_npCBPS,cor=TRUE,center = TRUE)
cor_gps <- data.table::data.table(X=xvarz) %>% 
  .[,unweighted := X %>% match(row.names(abs(CBPS::balance(cbps_fit)[[2]]))) %>% abs(CBPS::balance(cbps_fit)[[2]])[.]] %>%
  .[,GPS := X %>% match(names(abs(hi_cor$cor[-1,1]))) %>% abs(hi_cor$cor[-1,1])[.]] %>%
  .[,CBGPS := X %>% match(row.names(abs(CBPS::balance(cbps_fit)[[1]]))) %>% abs(CBPS::balance(cbps_fit)[[1]])[.]] %>%
  .[,npCBGPS := X %>% match(row.names(abs(CBPS::balance(npcbps_fit)[[1]]))) %>% abs(CBPS::balance(npcbps_fit)[[1]])[.]]
# Render Plot
png(paste0(out_dir,"fig",ifelse(space.agg[a0]=="adm2","3a","3b"),"_balance_boxplot_",space.agg[a0],".png"),width=6,height=4,res=600,units="in")
par(mar=c(2,4,0.5,0.5))
boxplot(cor_gps[,-1],names = c("unweighted","GPS","CBGPS","npCBGPS"),bty="n",ylab="Absolute Pearson Coefficients",cex.lab=1.4,outline=FALSE)
dev.off()


##################################
# 3. Estimate ATE
##################################

# Specify treatment variable
treatz <- "TREAT"

###
# Polynomial model
###

# Model spec
form.quad <- paste0("Y_log_ ~ X_RAIN_SD + X_TEMP_SD + ",treatz," + I(",treatz,"^2) | ",space.ix[a0]," + ",time.ix[t0]) %>% as.formula() %>% Formula::as.Formula()

# Common support
X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1]

# Unweighted
mod.quad.uw <- fixest::feols(form.quad,data=X_ ); summary(mod.quad.uw)
# Parametric CBPS
mod.quad.cbps <- fixest::feols(form.quad,data=X_ , weights=X_[,get(paste0("W_CBPS",gsub("TREAT","",treatz)))]); summary(mod.quad.cbps)
# Non-Parametric CBPS
mod.quad.npcbps <- fixest::feols(form.quad,data=X_ , weights=X_[,get(paste0("W_npCBPS",gsub("TREAT","",treatz)))]); summary(mod.quad.npcbps)
# HI
mod.quad.hi <- fixest::feols(form.quad,data=X_ , weights=X_[,get(paste0("W_HI",gsub("TREAT","",treatz)))]); summary(mod.quad.hi)

###
# Threshold regression
###

# Model spc
form.thres <- paste0("Y_log_ ~ X_RAIN_SD + X_TEMP_SD  + I_THRES + ",treatz," + X_I | ",space.ix[a0]," + ",time.ix[t0]) %>% as.formula() %>% Formula::as.Formula()
thres.vec <- dat[,seq(min(get(treatz),na.rm=T),max(get(treatz),na.rm=T),length.out = 1000)]

# Loop over potential threshold values
ssr.vec <- parallel::mclapply(1:length(thres.vec),function(i){print(paste0(i,"/",length(thres.vec)))
  thres <- thres.vec[i]
  X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% .[,I_THRES := 1*(get(treatz)>thres)] %>% .[,X_I := I_THRES*get(treatz)]
  mod.th.uw_ <- lfe::felm(form.thres,data=X_); summary(mod.th.uw_)
  mod.th.cbps_ <- lfe::felm(form.thres,data=X_ , weights=X_[,get(paste0("W_CBPS",gsub("TREAT","",treatz)))]); summary(mod.th.cbps_)
  mod.th.npcbps_ <- lfe::felm(form.thres,data=X_ , weights=X_[,get(paste0("W_npCBPS",gsub("TREAT","",treatz)))]); summary(mod.th.npcbps_)
  mod.th.hi_ <- lfe::felm(form.thres,data=X_ , weights=X_[,get(paste0("W_HI",gsub("TREAT","",treatz)))]); summary(mod.th.hi_)
  data.table::data.table(thres=thres,ssr_uw=sum(mod.th.uw_$residuals^2),ssr_cbps=sum(mod.th.cbps_$residuals^2),ssr_ncbps=sum(mod.th.npcbps_$residuals^2),ssr_hi=sum(mod.th.hi_$residuals^2),
                         sf_uw=(coefficients(mod.th.uw_)%>%.[c(treatz,"X_I")] %>% (function(x){c(x[1],x[1]+x[2])}) %>% sign() %>% sum(na.rm=TRUE))==0 & coefficients(mod.th.uw_)[treatz]>0,
                         sf_cbps=(coefficients(mod.th.cbps_)%>%.[c(treatz,"X_I")] %>% (function(x){c(x[1],x[1]+x[2])}) %>% sign() %>% sum(na.rm=TRUE))==0 & coefficients(mod.th.cbps_)[treatz]>0,
                         sf_ncbps=(coefficients(mod.th.npcbps_)%>%.[c(treatz,"X_I")] %>% (function(x){c(x[1],x[1]+x[2])}) %>% sign() %>% sum(na.rm=TRUE))==0& coefficients(mod.th.npcbps_)[treatz]>0,
                         sf_hi=(coefficients(mod.th.hi_)%>%.[c(treatz,"X_I")] %>% (function(x){c(x[1],x[1]+x[2])}) %>% sign() %>% sum(na.rm=TRUE))==0& coefficients(mod.th.hi_)[treatz]>0 )
},mc.preschedule = FALSE, mc.set.seed = TRUE,mc.silent = FALSE, mc.cores = parallel::detectCores()) %>% data.table::rbindlist()
# Unweighted
thres_uw <- ssr.vec %>% .[sf_uw==TRUE] %>% .[which.min(ssr_uw),thres]
if(length(thres_uw)==0){thres_uw <- ssr.vec[which.min(ssr_uw),thres]}
X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% .[,I_THRES := 1*(get(treatz)>thres_uw)] %>% .[,X_I := I_THRES*get(treatz)]
mod.th.uw <- fixest::feols(form.thres,data=X_ ); summary(mod.th.uw)
# CBPS
thres_cbps <- ssr.vec %>% .[sf_cbps==TRUE] %>% .[which.min(ssr_cbps),thres]
if(length(thres_cbps)==0){thres_cbps <- ssr.vec[which.min(ssr_cbps),thres]}
X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% .[,I_THRES := 1*(get(treatz)>thres_cbps)] %>% .[,X_I := I_THRES*get(treatz)]
mod.th.cbps <- fixest::feols(form.thres,data=X_ , weights=X_[,get(paste0("W_CBPS",gsub("TREAT","",treatz)))]); summary(mod.th.cbps)
# npCBPS
thres_ncbps <- ssr.vec %>% .[sf_ncbps==TRUE] %>% .[which.min(ssr_ncbps),thres]
if(length(thres_ncbps)==0){thres_ncbps <- ssr.vec[which.min(ssr_ncbps),thres]}
X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% .[,I_THRES := 1*(get(treatz)>thres_ncbps)] %>% .[,X_I := I_THRES*get(treatz)]
mod.th.npcbps <- fixest::feols(form.thres,data=X_ , weights=X_[,get(paste0("W_npCBPS",gsub("TREAT","",treatz)))]); summary(mod.th.npcbps)
# HI
thres_hi <- ssr.vec %>% .[sf_hi==TRUE] %>% .[which.min(ssr_hi),thres]
if(length(thres_hi)==0){thres_hi <- ssr.vec[which.min(ssr_hi),thres]}
X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% .[,I_THRES := 1*(get(treatz)>thres_hi)] %>% .[,X_I := I_THRES*get(treatz)]
mod.th.hi <- fixest::feols(form.thres,data=X_ , weights=X_[,get(paste0("W_HI",gsub("TREAT","",treatz)))]); summary(mod.th.hi)


##################################
# 4. Estimate DRF
##################################

X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1]

# FE: pick units with median Y values
fax <- data.table::data.table(
  space = X_  %>% .[,mean(Y),by=get(space.ix[a0])] %>% .[order(V1)] %>% .[floor(.N/2),1] %>% as.numeric(), 
  time = X_  %>% .[,mean(Y),by=get(time.ix[t0])] %>% .[order(V1)] %>% .[floor(.N/2),1] %>% as.numeric() 
) %>% data.table::setnames(c(space.ix[a0],time.ix[t0]))

# Model matrix
xz <- X_[,seq(0,max(get(treatz)),length.out=1000)]
new_X <- X_ %>% .[,.SD,.SDcols=form.quad %>% as.character() %>% stringr::str_split(" \\+ | \\| |\\^2|\\)|I\\(|\\(|\\~") %>% unlist() %>% unique() %>% .[nchar(.)>0]] %>% .[,lapply(.SD,median,na.rm=TRUE) ]%>% .[,c(space.ix[a0],time.ix[t0]) := fax] %>% .[rep(1,length(xz)),] %>% .[,eval(treatz) := xz]

# Parametric bootstrap
res_m <- function(mod){
  list(res_mean=mean(mod$residuals),res_sd=sd(mod$residuals),n_=length(mod$fitted.values),fvz=predict(mod))
}
n_boot <- 1000
set.seed(1); pboot_mat <- parallel::mclapply(1:n_boot,function(n0){
  print(paste0("Parametric bootstrap ",n0,"/",n_boot))
  
  ##
  # Polynomial
  ##
  X_ <- X %>% .[(get(paste0("common_support",gsub("TREAT","",treatz)%>%tolower()))^cs.restrict)==1] %>% data.table::copy() %>% .[,.SD,.SDcols=c(form.quad %>% as.character() %>% stringr::str_split(" \\+ | \\| |\\^2|\\)|I\\(|\\(|\\~") %>% unlist() %>% unique() %>% .[nchar(.)>0],paste0("W_CBPS",gsub("TREAT","",treatz)),paste0("W_npCBPS",gsub("TREAT","",treatz)),paste0("W_HI",gsub("TREAT","",treatz)))] 
  # Unweighted
  rez <- res_m(mod.quad.uw)
  mod.quad.uw_ <- fixest::feols(form.quad,data=X_ %>% .[,eval(form.quad %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],nthreads=1); summary(mod.quad.uw_)
  predz_quad_uw <- predict(mod.quad.uw_,new_X)
  # CBPS
  rez <- res_m(mod.quad.cbps)
  mod.quad.cbps_ <- fixest::feols(form.quad,data=X_  %>% .[,eval(form.quad %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_CBPS",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.quad.cbps_)
  predz_quad_cbps <- predict(mod.quad.cbps_,new_X)
  # npCBPS
  rez <- res_m(mod.quad.npcbps)
  mod.quad.npcbps_ <- fixest::feols(form.quad,data=X_ %>% .[,eval(form.quad %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_npCBPS",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.quad.npcbps_)
  predz_quad_ncbps <- predict(mod.quad.npcbps_,new_X)
  # HI
  rez <- res_m(mod.quad.hi)
  mod.quad.hi_ <- fixest::feols(form.quad,data=X_ %>% .[,eval(form.quad %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_HI",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.quad.hi_)
  predz_quad_hi <- predict(mod.quad.hi_,new_X)
  
  ##
  # Threshold
  ##
  X_ <- X %>% .[(common_support^cs.restrict)==1] %>% data.table::copy() %>% .[,.SD,.SDcols=c(form.quad %>% as.character() %>% stringr::str_split(" \\+ | \\| |\\^2|\\)|I\\(|\\(|\\~") %>% unlist() %>% unique() %>% .[nchar(.)>0],paste0("W_CBPS",gsub("TREAT","",treatz)),paste0("W_npCBPS",gsub("TREAT","",treatz)),paste0("W_HI",gsub("TREAT","",treatz)))] 
  # Unweighted
  X_ <- X_ %>% .[,I_THRES := 1*(get(treatz)>thres_uw)] %>% .[,X_I := I_THRES*get(treatz)]
  new_X <- new_X %>% .[,I_THRES := 1*(get(treatz)>thres_uw)] %>% .[,X_I := I_THRES*get(treatz)]
  rez <- res_m(mod.th.uw)
  mod.th.uw_ <- fixest::feols(form.thres,data=X_ %>% .[,eval(form.quad %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],nthreads=1); summary(mod.th.uw_)
  predz_th_uw <- predict(mod.th.uw_,new_X)
  # CBPS
  X_ <- X_ %>% .[,I_THRES := 1*(get(treatz)>thres_cbps)] %>% .[,X_I := I_THRES*get(treatz)]
  new_X <- new_X %>% .[,I_THRES := 1*(get(treatz)>thres_cbps)] %>% .[,X_I := I_THRES*get(treatz)]
  rez <- res_m(mod.th.cbps)
  mod.th.cbps_ <- fixest::feols(form.thres,data=X_ %>% .[,eval(form.thres %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_CBPS",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.th.cbps_)
  predz_th_cbps <- predict(mod.th.cbps_,new_X)
  # npCBPS
  X_ <- X_ %>% .[,I_THRES := 1*(get(treatz)>thres_ncbps)] %>% .[,X_I := I_THRES*get(treatz)]
  new_X <- new_X %>% .[,I_THRES := 1*(get(treatz)>thres_ncbps)] %>% .[,X_I := I_THRES*get(treatz)]
  rez <- res_m(mod.th.npcbps)
  mod.th.npcbps_ <- fixest::feols(form.thres,data=X_ %>% .[,eval(form.thres %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_npCBPS",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.th.npcbps_)
  predz_th_ncbps <- predict(mod.th.npcbps_,new_X)
  # HI
  X_ <- X_ %>% .[,I_THRES := 1*(get(treatz)>thres_hi)] %>% .[,X_I := I_THRES*get(treatz)]
  new_X <- new_X %>% .[,I_THRES := 1*(get(treatz)>thres_hi)] %>% .[,X_I := I_THRES*get(treatz)]
  rez <- res_m(mod.th.hi)
  mod.th.hi_ <- fixest::feols(form.thres,data=X_ %>% .[,eval(form.thres %>% as.character() %>% .[2]) := rez$fvz + rnorm(rez$n_,rez$res_mean,rez$res_sd)],weights=X_[,get(paste0("W_HI",gsub("TREAT","",treatz)))],nthreads=1); summary(mod.th.hi_)
  predz_th_hi <- predict(mod.th.hi_,new_X)
  
  # Save
  predz <- data.table::data.table(
    n0 = n0,
    treatment=treatz,
    treat = new_X[,get(treatz)],
    predz_quad_uw = predz_quad_uw, predz_quad_cbps = predz_quad_cbps, predz_quad_ncbps = predz_quad_ncbps, predz_quad_hi = predz_quad_hi,
    predz_th_uw = predz_th_uw, predz_th_cbps = predz_th_cbps, predz_th_ncbps = predz_th_ncbps, predz_th_hi = predz_th_hi
  )
  predz
},mc.cores=parallel::detectCores()-1) %>% data.table::rbindlist()

# Extract QOIs
pboot_ci <- pboot_mat %>% .[,lapply(.SD,mean),by=treat,.SDcols=grep("^predz",names(.),value=TRUE)] %>% 
  merge(
    pboot_mat %>% .[,lapply(.SD,function(x){quantile(x,.025)}),by=treat,.SDcols=grep("^predz",names(.),value=TRUE)] %>% data.table::setnames(grep("^predz",names(.),value=TRUE),grep("^predz",names(.),value=TRUE) %>% paste0("_L")),
    by="treat") %>% 
  merge(
    pboot_mat %>% .[,lapply(.SD,function(x){quantile(x,.975)}),by=treat,.SDcols=grep("^predz",names(.),value=TRUE)] %>% data.table::setnames(grep("^predz",names(.),value=TRUE),grep("^predz",names(.),value=TRUE) %>% paste0("_U")),
    by="treat") %>%
  .[,treat_log := log(treat+1)]

###
# Figure 3 and A1.1: DRF
###
paz <- grep("predz",names(pboot_mat),value=TRUE)
xlab <- "Government violence"
ylab <- "Rebel violence (t+1)"
for(p0 in seq_along(paz)){print(paz[p0])
  xlimz <- pboot_ci[,range(treat)]
  ylimz <- pboot_ci[,c(0,max(get(paste0(paz[p0],"_U"))))]
  ytix.lab <- pretty(exp(ylimz)-1)
  ytix <- log(ytix.lab+1)
  for(xx in 1:2){
    ytix.lab2 <- pretty(ytix.lab[1:2])[2:3]
    ytix2 <- log(ytix.lab2+1)
    ytix <- sort(unique(c(ytix,ytix2)))
    ytix.lab <- sort(unique(c(ytix.lab,ytix.lab2)))
  }
  png(paste0(out_dir,"fig",ifelse(space.agg[a0]=="adm2","4","A11"),"_drf_Chechnya_",gsub("predz_","",paz[p0]),"_",geoset,"_",space.agg[a0],".png"),width = 6,height = 4,units = "in",res=600)
  par(mar=c(4,4,.5,.5))
  par(xpd=F)
  plot(x=pboot_ci[,treat],y=pboot_ci[,get(paste0(paz[p0]))],type="l",xlim=xlimz,ylim=ylimz,bty="n",ylab=ylab,xlab=xlab,col=NA,cex.lab=1.4,yaxt="n",xaxt="n")
  segments(x0=-2*xlimz[2],x1 = 2*xlimz[2],y0=ytix,y1=ytix,col="black",lty=3,lwd=.5)
  segments(y0=-2*ylimz[2],y1 = 2*ylimz[2],x0=pretty(xlimz),x1=pretty(xlimz),col="black",lty=3,lwd=.5)
  polygon(x=c(pboot_ci[,treat],rev(pboot_ci[,treat])),c(pboot_ci[,get(paste0(paz[p0],"_L"))],rev(pboot_ci[,get(paste0(paz[p0],"_U"))])),border = NA,col=rgb(.25,.25,.25,.25))
  if(grepl("_th_",paz[p0])){
    lines(x=pboot_ci[,treat],y=pboot_ci[,get(paste0(paz[p0]))],col=rgb(0,0,0,.9),lty=3)
    thres_ <- gsub("predz_th_","thres_",paz[p0])%>%get()
    lines(x=pboot_ci[which(treat<thres_),treat],y=pboot_ci[which(treat<thres_),get(paste0(paz[p0]))],col=rgb(0,0,0),lty=1,lwd=2)
    lines(x=pboot_ci[which(treat>thres_),treat],y=pboot_ci[which(treat>thres_),get(paste0(paz[p0]))],col=rgb(0,0,0),lty=1,lwd=2)
  } else {
    lines(x=pboot_ci[,treat],y=pboot_ci[,get(paste0(paz[p0]))],col=rgb(0,0,0,.9),lwd=2)
  }
  polygon(x=c(-2*xlimz[2],xlimz[2]*2,xlimz[2]*2,-2*xlimz[2]),y=c(0,0,-100,-100),border=NA,col="white")
  axis(2,at = ytix,labels = ytix.lab)
  axis(1)
  rug(jitter(X[,get(treatz)]),col=rgb(0,0,0,.9))
  dev.off()
}

# Model performance statistics
mod_stats <- data.table::data.table(
  treatment = treatz,
  thres_uw = thres_uw,
  thres_cbps = thres_cbps,
  thres_ncbps = thres_ncbps,
  thres_hi = thres_hi,
  quad_uw_ssr = sum(mod.quad.uw$residuals^2),
  th_uw_ssr = sum(mod.th.uw$residuals^2),
  quad_uw_aic = stats::AIC(mod.quad.uw),
  th_uw_aic = stats::AIC(mod.th.uw),
  quad_cbps_ssr = sum(mod.quad.cbps$residuals^2),
  th_cbps_ssr = sum(mod.th.cbps$residuals^2),
  quad_cbps_aic = stats::AIC(mod.quad.cbps),
  th_cbps_aic = stats::AIC(mod.th.cbps),
  quad_npcbps_ssr = sum(mod.quad.npcbps$residuals^2),
  th_npcbps_ssr = sum(mod.th.npcbps$residuals^2),
  quad_npcbps_aic = stats::AIC(mod.quad.npcbps),
  th_npcbps_aic = stats::AIC(mod.th.npcbps),
  quad_hi_ssr = sum(mod.quad.hi$residuals^2),
  th_hi_ssr = sum(mod.th.hi$residuals^2),
  quad_hi_aic = stats::AIC(mod.quad.hi),
  th_hi_aic = stats::AIC(mod.th.hi)
)
saveRDS(mod_stats,file=paste0(out_dir,"Intermediate_Objects/stats_Chechnya_",space.agg[a0],"_",time.agg[t0],".RDS"))




##############################################################################
##############################################################################
## Figure 5: Geographic scope of data used in meta-analysis
##############################################################################
##############################################################################


# Clear workspace
rm(list=ls())
source("Code/functions.R")
out_dir <- "Output/"

# Units of analysis
geosetz <- c("GADM","PRIOGRID")
geosetyrz <- c(2018,2020)
space.agg <- c("adm0","adm1","adm2","clea","prio","hex05")
space.ix <- c("ADM0_CODE","ADM1_CODE","ADM2_CODE","CLEA_CST","PRIO_CODE","HEX05_CODE")
time.agg <- c("year","month","week","day")
time.ix <- c("YEAR","YRMO","WID","TID")
srzz <- c("ACLED","GED","PITF","SCAD")
g0 <- 1; geosetz[g0]
a0 <- 2; space.agg[a0]
if(grepl("PRIO",geosetz[g0])){a0 <- 5; space.agg[a0]}
t0 <- 1; time.agg[t0]

## Data list
filez <- list.files("Data/EventData",recursive=TRUE) %>% .[!grepl("_yz",.)] 

##################################
# Maps
##################################

# World map
map0 <- sf::st_read("Data/Borders/wrld_simpl.geojson",quiet=TRUE)

# Loop over sources
filez.list <- lapply(seq_along(srzz),function(s0){print(srzz[s0])
  
  ###
  # Figure 5
  ### 
  png(paste0(out_dir,"fig5_map_",srzz[s0],"_",space.agg[a0],".png"),width=8,height=3.5,units="in",res=300)
  
  # Base map
  par(mar=c(0,0,0,0))
  plot.new()
  plot.window(xlim=sf::st_bbox(map0)[c("xmin","xmax")],ylim=sf::st_bbox(map0)[c("ymin","ymax")])
  rect(xleft = sf::st_bbox(map0)["xmin"],xright = sf::st_bbox(map0)["xmax"],ybottom = sf::st_bbox(map0)["ymin"],ytop = sf::st_bbox(map0)["ymax"],border=NA,density=30,angle = 45,col = "grey80")
  rect(xleft = sf::st_bbox(map0)["xmin"],xright = sf::st_bbox(map0)["xmax"],ybottom = sf::st_bbox(map0)["ymin"],ytop = sf::st_bbox(map0)["ymax"],border=NA,density=30,angle = 315,col = "grey80")
  plot(map0["geometry"],border=NA,add=T,col="white")
  
  # Subset
  filez.sub <- filez[grepl(paste0(geosetz[g0],geosetyrz[g0]),filez)&grepl(paste0(srzz[s0]),filez)&grepl(space.agg[a0]%>%toupper(),filez)&grepl(time.agg[t0]%>%toupper(),filez)]
  f0 <- 2
  
  # Open loop
  for(f0 in seq_along(filez.sub)){
    
    # Load panel data
    p.data <- paste0("Data/EventData/",filez.sub[f0]) %>% readRDS() %>% todt() %>% .[,ACTION_AB:=SIDEA_ANY+SIDEB_ANY] %>% .[,sum(ACTION_AB,na.rm=TRUE),by=c(space.ix[a0])] %>% data.table::setnames("V1","ACTION_")
    p.data[ACTION_>0,]
    cnt <- sapply(strsplit(filez.sub[f0],"_"),"[",3)
    
    # Load map
    map1 <- list.files("Data/Borders",pattern=paste0(geosetz[g0],"_",cnt,"_",geosetyrz[g0],"_",space.agg[a0]%>%toupper()),full.names=TRUE) %>% sf::st_read(quiet=TRUE)
    
    # Merge
    p.data <- merge(map1,p.data,by=space.ix[a0],all.x=TRUE,all.y=FALSE)
    
    # Color ramp
    colz <- c("grey95","grey85","grey60","grey40","grey10")
    cutz <- c(-1,1,10,100,1000,10^6)
    p.data$colz <- colz[findInterval(p.data$ACTION_,cutz)]
    
    # Draw  
    plot(p.data["geometry"],col=p.data$colz,add=T,border=NA,lwd=.5)
    
    # Close loop
  }
  
  # Add country borders
  plot(map0["geometry"],add=T,border="black",lwd=.5)
  
  dev.off()
  
})


###
# Figure 5 legend
###

# Colors
colz <- c("grey95","grey85","grey60","grey40","grey10")
cutz <- c(-1,1,10,100,1000,10^6)
clabz <- format(cutz,scientific=FALSE,big.mark=",") %>% .[-c(1,length(.))] %>% paste0(">",.) %>% c(1,.) %>% stringr::str_squish()
# Render
png(paste0(out_dir,"fig5_map_meta_legend.png"),width=16,height=3.5/4,units="in",res=600)
par(mar=c(2,0,0,0))
plot(0,0,col=NA,xlim=c(0,length(colz)),ylim=0:1,bty="n",xaxt="n",yaxt="n",xlab="",ylab="",main="")
for(i in 1:length(colz)){
  rect(xleft=i-1,xright=i,ybottom=0,ytop=1,border=NA,col=colz[i])
}
axis(1,at=(1:length(colz))-.5,labels=clabz,tick=FALSE,line=FALSE,pos=0,cex.axis=2)
dev.off()

###
# Stats cited in Figure 5
###
xsub_stats <- parallel::mclapply(seq_along(srzz),function(s0){
  filez.sub <- filez[grepl(paste0(geosetz[g0],geosetyrz[g0]),filez)&grepl(paste0(srzz[s0]),filez)&grepl(space.agg[a0]%>%toupper(),filez)&grepl(time.agg[t0]%>%toupper(),filez)]
  # Open loop
  lapply(seq_along(filez.sub),function(f0){
    data.table::data.table(SOURCE=srzz[s0],ISO=sapply(strsplit(filez.sub[f0],"_"),"[",3)) %>% .[,c("N_EVENTS","YEAR_MIN","YEAR_MAX"):=paste0("Data/EventData/",filez.sub[f0]) %>% readRDS() %>% .[,.(sum(SIDEA_ANY+SIDEB_ANY),min(YEAR),max(YEAR))]]
  }) %>% data.table::rbindlist()
},mc.cores=parallel::detectCores()/2) %>% data.table::rbindlist()
# N events
xsub_stats %>% .[,sum(N_EVENTS),by=SOURCE]
# N countries
xsub_stats %>% .[,unique(ISO)%>%length(),by=SOURCE]
# Dates
xsub_stats %>% .[,.(min(YEAR_MIN),max(YEAR_MAX)),by=SOURCE]




##############################################################################


###
# Table A2.1: Secret police
###

# Monotonically increasing DRF
esvar <- "sp_agencies_d"; altz <- "greater"
mean_thres <- lapply(c("x_quad_mi","x_th_mi"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_sp","median_nsp"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_sp","x_sd_sp","x_mean_nsp","x_sd_nsp"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_sp-median_nsp]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c("x_quad_mi","x_th_mi"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_sp","median_nsp"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_sp","x_sd_sp","x_mean_nsp","x_sd_nsp"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_sp)&!is.na(median_nsp), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_sp-median_nsp]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_sp2 <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE)%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_sp,median_nsp,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\pi_{\\text{hi sp}}}$","$\\widehat{\\pi_{\\text{lo sp}}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Secret police agencies and probability of never reaching threshold}. $\\widehat{\\pi_{\\text{hi sp}}}$ ($\\widehat{\\pi_{\\text{lo sp}}}$) is the proportion of conflicts in which the estimated DRF is monotonically increasing, among countries with (without) a high number of secret police agencies.",label="tab:thresz_sp_1")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA21_thresz_sp_1.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)

###
# Table A2.5: Secret police
###

# Threshold estimates
esvar <- "sp_agencies_d"; altz <- "greater"
mean_thres <- lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_sp","median_nsp"):=data.fn %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_sp","x_sd_sp","x_mean_nsp","x_sd_nsp"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_sp-median_nsp]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%smart_round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_sp","median_nsp"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_sp","x_sd_sp","x_mean_nsp","x_sd_nsp"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_sp)&!is.na(median_nsp), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_sp-median_nsp]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%smart_round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_sp <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE) %>% .[!grepl("Natural",tvar)]%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_sp,median_nsp,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\tau_{\\text{sp}}}$","$\\widehat{\\tau_\\text{no sp}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Threshold level and secret police agencies}. $\\widehat{\\tau_{\\text{hi sp}}}$ ($\\widehat{\\tau_{\\text{lo sp}}}$) is the median estimated threshold for countries with (without) a high number of secret police agencies prior to the conflict. $z$-score standardization expresses threshold values as standard deviations above mean levels of repression per province-month. Min-Max standardization rescales threshold levels to the inverval of 0 and 1.",label="tab:thresz_sp_2")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA25_thresz_sp_2.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table A2.2: External support
###

# Monotonically increasing DRF
esvar <- "esd_es_r_ns"; altz <- "less"
mean_thres <- lapply(c("x_quad_mi","x_th_mi"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_es","median_nes"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_es","x_sd_es","x_mean_nes","x_sd_nes"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_es-median_nes]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(-0.1,.001,.01,.05,.1,1.1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c("x_quad_mi","x_th_mi"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_es","median_nes"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_es","x_sd_es","x_mean_nes","x_sd_nes"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_es)&!is.na(median_nes), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_es-median_nes]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(-0.1,.001,.01,.05,.1,1.1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_ext2 <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE)%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_es,median_nes,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\pi_{\\text{ext}}}$","$\\widehat{\\pi_{\\text{no ext}}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{External support for rebels and probability of never reaching threshold}. $\\widehat{\\pi_{\\text{ext}}}$ ($\\widehat{\\pi_{\\text{no ext}}}$) is the proportion of conflicts in which the estimated DRF is monotonically increasing, among countries where rebels did (not) receive external support.",label="tab:thresz_ext_1")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA22_thresz_ext_1.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table A2.6: External support
###

# Threshold estimates
esvar <- "esd_es_r_ns"; altz <- "less"
mean_thres <- lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_es","median_nes"):=data.fn %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_es","x_sd_es","x_mean_nes","x_sd_nes"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_es-median_nes]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_es","median_nes"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_es","x_sd_es","x_mean_nes","x_sd_nes"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(esvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_es)&!is.na(median_nes), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(esvar)==1],get(tvar)[treatment=="TREAT"&get(esvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_es-median_nes]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_ext <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE) %>% .[!grepl("Natural",tvar)]%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_es,median_nes,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\tau_{\\text{ext}}}$","$\\widehat{\\tau_\\text{no ext}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Threshold level and external support for rebels}. $\\widehat{\\tau_{\\text{ext}}}$ ($\\widehat{\\tau_{\\text{no ext}}}$) is the median estimated threshold in conflicts where rebels did (not) receive external support. $z$-score standardization expresses threshold values as standard deviations above mean levels of repression per province-month. Min-Max standardization rescales threshold levels to the inverval of 0 and 1.",label="tab:thresz_ext_2")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA26_thresz_ext_2.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table 2.3: Free discussion
###

# Monotonically increasing DRF
fdvar <- "vdem_v2xcl_disc_d"; altz <- "less"
mean_thres <- lapply(c("x_quad_mi","x_th_mi"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_nfd","median_fd"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_nfd","x_sd_nfd","x_mean_fd","x_sd_fd"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(fdvar)==0],get(tvar)[treatment=="TREAT"&get(fdvar)==1],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_fd-median_nfd]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c("x_quad_mi","x_th_mi"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_nfd","median_fd"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_nfd","x_sd_nfd","x_mean_fd","x_sd_fd"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_nfd)&!is.na(median_fd), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(fdvar)==0],get(tvar)[treatment=="TREAT"&get(fdvar)==1],exact=TRUE)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_fd-median_nfd]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_fd2 <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE)%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_fd,median_nfd,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\pi_{\\text{fd}}}$","$\\widehat{\\pi_{\\text{no fd}}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Freedom of discussion and probability of never reaching threshold}. $\\widehat{\\pi_{\\text{fd}}}$ ($\\widehat{\\pi_{\\text{no fd}}}$) is the proportion of conflicts in which the estimated DRF is monotonically increasing, among countries with (without) freedom of discussion.",label="tab:thresz_nfd_1")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA23_thresz_nfd_1.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table 2.7: Free discussion
###

# Table of differences in means (by censorship)
fdvar <- "vdem_v2xcl_disc_d"; altz <- "less"
mean_thres <- lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_nfd","median_fd"):=data.fn %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_nfd","x_sd_nfd","x_mean_fd","x_sd_fd"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(fdvar)==0],get(tvar)[treatment=="TREAT"&get(fdvar)==1],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_fd-median_nfd]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_nfd","median_fd"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_nfd","x_sd_nfd","x_mean_fd","x_sd_fd"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(fdvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_nfd)&!is.na(median_fd), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(fdvar)==0],get(tvar)[treatment=="TREAT"&get(fdvar)==1],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_fd-median_nfd]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_fd <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE) %>% .[!grepl("Natural",tvar)]%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_fd,median_nfd,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\tau_{\\text{fd}}}$","$\\widehat{\\tau_\\text{no fd}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Threshold level and freedom of discussion}. $\\widehat{\\tau_{\\text{fd}}}$ ($\\widehat{\\tau_{\\text{no fd}}}$) is the median estimated threshold in countries where freedom of discussion was unrestricted (restricted) when conflict began. $z$-score standardization expresses threshold values as standard deviations above mean levels of repression per province-month. Min-Max standardization rescales threshold levels to the inverval of 0 and 1.",label="tab:thresz_nfd_2")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA27_thresz_nfd_2.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table A2.4: Treaty ratification
###

# HR ratification and monotonically increasing DRF?
hrvar <- "hrt_iccpr"; altz <- "two.sided"
mean_thres <- lapply(c("x_quad_mi","x_th_mi"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_hr","median_nhr"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_hr","x_sd_hr","x_mean_nhr","x_sd_nhr"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(hrvar)==1],get(tvar)[treatment=="TREAT"&get(hrvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_hr-median_nhr]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%smart_round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c("x_quad_mi","x_th_mi"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_hr","median_nhr"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_hr","x_sd_hr","x_mean_nhr","x_sd_nhr"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_hr)&!is.na(median_nhr), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(hrvar)==1],get(tvar)[treatment=="TREAT"&get(hrvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_hr-median_nhr]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%smart_round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_hr2 <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE)%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_hr,median_nhr,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\pi_{\\text{hr}}}$","$\\widehat{\\pi_{\\text{no hr}}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{ICCPR ratification and probability of never reaching threshold}. $\\widehat{\\pi_{\\text{hr}}}$ ($\\widehat{\\pi_{\\text{no hr}}}$) is the proportion of conflicts in which the estimated DRF is monotonically increasing, among ratifying (non-ratifying) countries.",label="tab:thresz_iccpr_1")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA24_thresz_iccpr_1.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)


###
# Table A2.8: Treaty ratification
###

# Table of differences in means (by treaty membership)
hrvar <- "hrt_iccpr"; altz <- "two.sided"
mean_thres <- lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
  data.table::data.table(tvar=tvar,source="Combined")%>%
    .[,c("median_hr","median_nhr"):=data.fn %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("x_mean_hr","x_sd_hr","x_mean_nhr","x_sd_nhr"):=data.fn %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
    .[,c("ks_statistic","ks_pval"):=data.fn[,ks.test(get(tvar)[treatment=="TREAT"&get(hrvar)==1],get(tvar)[treatment=="TREAT"&get(hrvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_hr-median_nhr]
})%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
mean_thres
mean_thres_by <- lapply(srzz,function(sz0){print(sz0)
  lapply(c(yvarz%>%.[!grepl("over|ccv|cvx|mi$|md$",.)],"x_quad","x_th"),function(tvar){
    data.table::data.table(source=sz0,tvar=tvar)%>%
      .[,c("median_hr","median_nhr"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(median(x[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),median(x[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("x_mean_hr","x_sd_hr","x_mean_nhr","x_sd_nhr"):=data.fn %>% .[source%in%sz0] %>% .[,lapply(.SD,function(x){cbind(mean(x_mean[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==1],na.rm=TRUE),mean(x_mean[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE),mean(x_sd[treatment=="TREAT"&get(hrvar)==0],na.rm=TRUE))}),.SDcols=tvar]]%>%
      .[,c("ks_statistic","ks_pval"):=.(NA_real_,NA_real_)] %>% 
      .[!is.na(median_hr)&!is.na(median_nhr), c("ks_statistic","ks_pval"):=data.fn[source%in%sz0,ks.test(get(tvar)[treatment=="TREAT"&get(hrvar)==1],get(tvar)[treatment=="TREAT"&get(hrvar)==0],exact=TRUE,alternative=altz)%>%c(.$statistic,.$p.value)]%>%.[,1:2]] %>% .[,diff:=median_hr-median_nhr]
  })%>%data.table::rbindlist()%>% .[tvar!="x_th_ssr"]%>%.[,tvar := tvar %>% match(labmat[,varz])  %>% labmat[.,altlabz]] %>% .[!is.na(ks_statistic),ks_test:=paste0(ks_statistic%>%round(rnd),ks_pval%>%findInterval(c(0,.001,.01,.05,.1,1))%>%c("***","**","*","'","")[.])] %>% .[order(tvar)]
})%>%data.table::rbindlist()
mean_thres_hr <- mean_thres %>% data.table::copy() %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres <- list(mean_thres_by,mean_thres)%>%data.table::rbindlist(fill=TRUE) %>% .[!grepl("Natural",tvar)]%>%.[duplicated(source),source:=""] %>% .[,ks_test := ks_test %>% gsub("NA","",.)]
mean_thres
out_tab <- mean_thres %>% .[,.(source,tvar,diff,median_hr,median_nhr,ks_test)] %>% data.table::setnames(c("Source","Scale and Model","Difference","$\\widehat{\\tau_{\\text{hr}}}$","$\\widehat{\\tau_\\text{no hr}}$","K.S. Test")) 
out_tab %>% xtable::xtable(caption="\\textsc{Threshold level and ICCPR ratification}. $\\widehat{\\tau_{\\text{hr}}}$ ($\\widehat{\\tau_{\\text{no hr}}}$) is the median estimated threshold in countries that had (not) ratified the ICCPR before conflict began. $z$-score standardization expresses threshold values as standard deviations above mean levels of repression per province-month. Min-Max standardization rescales threshold levels to the inverval of 0 and 1.",label="tab:thresz_iccpr_2")%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,file=paste0(out_dir,"tabA28_thresz_iccpr_2.tex"),table.placement = "H",size="footnotesize",sanitize.text.function = identity)
###
# Figure 7a.1: Number of secret police agencies
###

# Fit model & bootstrap CI's
formz <- "sp_agencies~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="quasipoisson",vcov="HC1"); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
fixest::setFixest_nthreads(1)
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="quasipoisson",vcov="HC1",warn=FALSE,notes=FALSE,nthreads=1)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(mod$fml%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"fig7a_",as.character(mod$fml)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

###
# Figure 7a.2: Freedom of foreign movement
###

# Fit model & bootstrap CI's
formz <- "vdem_v2clfmove~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1")
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
fixest::setFixest_nthreads(1)
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(mod$fml%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"fig7a_",as.character(mod$fml)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()


###
# Figure 7a.3: Freedom of discussion
###

# Fit model & bootstrap CI's
formz <- "vdem_v2xcl_disc ~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1"); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
fixest::setFixest_nthreads(1)
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(mod$fml%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"fig7a_",as.character(mod$fml)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

###
# Figure 7a.4: Human rights treaties
###

# Fit model & bootstrap CI's
formz <- "n_hrt_party ~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1")
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
fixest::setFixest_nthreads(1)
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(mod$fml%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"fig7a_",as.character(mod$fml)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()


###
# Figure 7b.1: Regime survival / secret police
###

# Fit Cox model
x.var <- "sp_new_d"
varlabz <- c("No new\nsecret police","New secret police\nagency created")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"fig7b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=-2500,y=pretty(ylimz)[3],bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=-2500,y=pretty(ylimz)[3],bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


###
# Figure 7b.2: Foreign movement
###

# Fit Cox model
x.var <- "mvmt_frn_d"
varlabz <- c("Freedom of\nforeign movement","Restricted\nforeign movement")
ylimz <- c(0,1)
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
valz <- 0:1
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
png(paste0(out_dir,"fig7b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=95*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=95*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


###
# Figure 7b.3: Freedom of discussion
###

# Fit Cox model
x.var <- "vdem_v2xcl_disc_d"
varlabz <- c("Freedom\nof discussion","No freedom\nof discussion")
ylimz <- c(0,1)
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
valz <- 0:1
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
png(paste0(out_dir,"fig7b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=115*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=115*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


###
# Figure 7b.4: Regime survival / new HRT
###

# Fit Cox model
x.var <- "hrt_new_d"
varlabz <- c("No new\nHR treaty","New HR\ntreaty ratified")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"fig7b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=-2500,y=pretty(ylimz)[3],bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=-2500,y=pretty(ylimz)[3],bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


#####
## Figure A4.2: Surveillance
#####

# a.1 Pro govt militias
formz <- "pgm_total~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
valz <- 0:100
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA42a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.15)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

# a.2 Political killings
formz <- "vdem_v2clkill~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
valz <- 0:100
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA42a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

# b.1 Survival: Political killings
x.var <- "vdem_v2clkill_d"
varlabz <- c("Freedom from\npolitical killings","No freedom from\npolitical killings")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA42b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=95*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=95*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()

# b.2 Survival: PGM
x.var <- "pgm_total_d"
varlabz <- c("No militias","Pro-government\nmilitias active")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA42b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=-2500,y=.35,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.2)
legend(x=-2500,y=.35,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.2)
dev.off()




#####
## Figure A4.3: External support
#####

# a.1: Freedom of domestic movement (all)
formz <- "vdem_v2xcl_dmove~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA43a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

# a.2: Freedom of domestic movement (men)
formz <- "vdem_v2cldmovem_ord~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(formz%>%as.character()%>%.[2]%>%gsub("_ord","",.),dvz)]%>%gsub("domestic","dom.",.)%>%gsub(" for ",", ",.)
png(paste0(out_dir,"figA43a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

# a.3: Freedom of domestic movement (women)
formz <- "vdem_v2cldmovew_ord~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
valz <- 0:100
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
# Visualize
ylabz <- labz[match(formz%>%as.character()%>%.[2]%>%gsub("_ord","",.),dvz)]%>%gsub("domestic","dom.",.)%>%gsub("movement","mvmt.",.)%>%gsub(" for ",", ",.)
png(paste0(out_dir,"figA43a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()


# b.1 Survival: Domestic movement
x.var <- "mvmt_dom_d"
varlabz <- c("Freedom of\ndomestic movement","Restricted\ndomestic movement")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA43b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=85*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=85*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


# b.2 Survival: Domestic movement (men)
x.var <- "mvmt_domm_d"
varlabz <- c("Freedom of\ndom. mvmt. (men)","Restricted\ndom. mvmt. (men)")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA43b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=85*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=85*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


# b.3 Survival: Domestic movement (women)
x.var <- "mvmt_domw_d"
varlabz <- c("Freedom of\ndom. mvmt. (women)","Restricted\ndom. mvmt. (women)")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA43b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=85*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=85*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()




#####
## Figure A4.4: Censorship
#####

# a.1 Critical media
formz <- "vdem_v2mecrit~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
# Visualize
valz <- 0:100
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA44a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()

# a.2: Internet censorship
formz <- "vdem_v2mecenefi~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
# Visualize
valz <- 0:100
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA44a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()


# b.1 Survival: Media criticism
x.var <- "vdem_v2mecrit_d"
varlabz <- c("Critical print or\nbroadcast media","No critical print or\nbroadcast media")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA44b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=95*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=95*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()


# b.2 Survival: internet censorship
x.var <- "vdem_v2mecenefi_d"
varlabz <- c("Internet\ncensorship","No internet\ncensorship")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA44b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=95*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=95*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()



#####
## Figure A4.5: Autocracy
#####

# a: Polity score
formz <- "vdem_e_polity2~ cowi_peaceyr+cowi_peaceyr_2+cowi_peaceyr_3|stateabb+year"%>%as.formula()%>%Formula::as.Formula()
mod <- fixest::feglm(formz,data=data.cy,family="gaussian",vcov="HC1",nthreads=1)
# Visualize
valz <- 0:100
X <- data.table::data.table(stateabb="RUS", year=2010, cowi_peaceyr=valz) %>% .[,cowi_peaceyr_2:=cowi_peaceyr^2] %>% .[,cowi_peaceyr_3:=cowi_peaceyr^3]
predz_boot <- parallel::mclapply(1:1000,function(b0){set.seed(b0)
  predz_ <- fixest::feglm(formz,data=data.cy %>% .[sample(.N,replace=TRUE)],family="gaussian",vcov="HC1",warn=FALSE,notes=FALSE)%>%predict(newdata=X) %>% data.table::data.table(predz=.)%>%data.table::setnames(paste0("predz_",b0))
  predz_
},mc.cores=parallel::detectCores()-1)%>%dplyr::bind_cols()
predz <- data.table::data.table(y=predict(mod,newdata=X),lo=predz_boot%>%apply(1,function(x){quantile(x,.025)}),up=predz_boot%>%apply(1,function(x){quantile(x,.975)}))
ylabz <- labz[match(formz%>%as.character()%>%.[2],dvz)]
png(paste0(out_dir,"figA45a_",as.character(formz)[2],".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(x=valz,y=predz$y,type="l",ylim=range(c(predz$lo,predz$up)),ylab="",xlab="Years since conflict ended",bty="n",col=NA,main=ylabz,cex.lab=1.2,cex.main=1.2)
segments(x0=min(valz),x1=max(valz),y0=pretty(range(c(predz$lo,predz$up))),y1=pretty(range(c(predz$lo,predz$up))),col="black",lty=3,lwd=.5)
segments(x0=pretty(valz),x1=pretty(valz),y0=range(c(predz$lo,predz$up))[1],y1=range(c(predz$lo,predz$up))[2],col="black",lty=3,lwd=.5)
polygon(x=c(valz,rev(valz)),y=c(predz$lo,rev(predz$up)),border=NA,col=rgb(.5,.5,.5,.5))
lines(x=valz,y=predz$y,lwd=3)
dev.off()


# b Survival: Autocracy
x.var <- "polity2_aut_d"
varlabz <- c("More democratic\n(polity > 0)","More autocratic\n(polity < 0)")
valz <- 0:1
formz <- as.formula(paste0("Surv(time1, time2, surv_censor) ~ ",x.var," + cluster(ISO)"))
mod <- survival::coxph(formz, data=data.cy2); summary(mod)
X <- data.table::data.table(stateabb="RUS", year=2010, x_var=valz) %>% data.table::setnames("x_var",x.var)
s.fit <- mod%>%survival::survfit(newdata=X) %>% summary() %>% data.table::data.table(time=.$time,y_0=.$surv[,1],y_1=.$surv[,2],upper_0=.$upper[,1],upper_1=.$upper[,2],lower_0=.$lower[,1],lower_1=.$lower[,2]) %>% .[,-1]
# Visualize
xlabz <- pretty(seq(0,max(data.cy2$time2),by=365)/365)
xtix <- xlabz*365
xlimz <- range(xtix)
ylimz <- c(0,1)
png(paste0(out_dir,"figA45b_",x.var,".png"),width=3.5,height=3.5,units="in",res=300)
par(mar=c(4,2,2,0.5))
plot(0,0,col=NA,xaxt="n",ylab="",main="Proportion of regimes surviving",xlab="Years since conflict ended",bty="n",xlim=xlimz,ylim=ylimz,cex.lab=1.2)
segments(x0=min(xlimz),x1=max(xlimz),y0=pretty(ylimz),y1=pretty(ylimz),col="black",lty=3,lwd=.5)
segments(x0=xtix,x1=xtix,y0=ylimz[1],y1=ylimz[2],col="black",lty=3,lwd=.5)
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_0,rev(s.fit$upper_0)),border=NA,col=rgb(.75,.75,.75,.5))
polygon(x=c(s.fit$time,rev(s.fit$time)),y=c(s.fit$lower_1,rev(s.fit$upper_1)),border=NA,col=rgb(.25,.25,.25,.5))
lines(x=s.fit$time,y=s.fit$y_0,lwd=2)
lines(x=s.fit$time,y=s.fit$y_1,lwd=2,lty=2)
axis(1,at=xtix,labels=xlabz,cex.axis=1)
legend(x=100*365,y=1.05,bty="n",fill=c(rgb(.75,.75,.75,.5),rgb(.25,.25,.25,.5))[order(nchar(varlabz))],border=NA,legend=c(varlabz)[order(nchar(varlabz))],cex=.8,y.intersp = 1.625)
legend(x=100*365,y=1.05,bty="n",lty=c(1,2)[order(nchar(varlabz))],legend=c(varlabz)[order(nchar(varlabz))],cex=.8,seg.len=.8,y.intersp = 1.625)
dev.off()

