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
## Table 1: Variation in threshold levels
## Figure 7: Institutional legacies of repression, 1816-2016
## Table A2.1: Secret police agencies and probability of never reaching threshold
## Table A2.2: External support for rebels and probability of never reaching threshold
## Table A2.3: Freedom of discussion and probability of never reaching threshold
## Table A2.4: ICCPR ratification and probability of never reaching threshold
## Table A2.5: Threshold level and secret police agencies
## Table A2.6: Threshold level and external support for rebels
## Table A2.7: Threshold level and freedom of discussion
## Table A2.8: Threshold level and ICCPR ratification
## Figure A4.2: Alternative measures of surveillance capacity
## Figure A4.3: Alternative measures of mobility restrictions
## Figure A4.4: Alternative measures of censorship
## Figure A4.5: Autocratic entrenchment in post-conflict states
##############################################################################
##############################################################################


# Clear workspace
rm(list=ls())
setwd("C:/Users/marzk/Desktop/rep_final")
source("Code/run1_setup.R")
source("Code/functions.R")
out_dir <- "Output/"
rnd <- 1


##################################
## Data setup & variable labels
##################################

# Load main data file, add peace year polynomials
data.cy <- readRDS("Data/CrossNational/cy_data.RDS") %>% .[,cowi_peaceyr_2 := cowi_peaceyr^2] %>% .[,cowi_peaceyr_3 := cowi_peaceyr^3]

###
# Labels
###
#install.packages("remotes")
#remotes::install_github("xmarquez/vdem")
library(vdem)

head(vdem::vdem_codebook)
# HR
varz.hr <- c("n_hrt_party","hrt_new_d","hrt_iccpr")
labz.hr <- c("Human rights treaties ratified","New human rights treaty","Ratification of ICCPR")
# External support
varz.es <- c("esd_es","esd_es_g","esd_es_r","esd_es_g_s","esd_es_r_s","esd_es_g_ns","esd_es_r_ns","esd_es_gr")
labz.es <- c("External support","External support for government","External support for opposition","External state support for government","External state support for opposition","External non-state support for government","External non-state support for opposition","External support for both sides")
# Secret police
varz.sp <- c("sp_new","sp_end","sp_agencies")
labz.sp <- c("New secret police agency","Closing of secret police agency","Number of secret police agencies")
# VDEM
varz.vdem <- names(data.cy)[grepl("^vdem_",names(data.cy))&(!grepl("vdem_e_migdppcln|vdem_e_mirailpa|vdem_e_mirafrto",names(data.cy)))] %>% .[sapply(data.cy[,.SD,.SDcols=.],class)%in%c("numeric","integer")] %>% (function(x){match(x%>%gsub("^vdem_","",.),vdem::vdem_codebook$name)%>%vdem::vdem_codebook$name[.]%>%.[!is.na(.)]%>%paste0("vdem_",.)})
labz.vdem <- match(gsub("^vdem_","",varz.vdem),vdem::vdem_codebook$name) %>% vdem::vdem_codebook$label[.]
# Gun policy
labz.gun <- c("Civilian Firearm Possession per 100 Population","Government Firearm Possession per 100 Population","Civilian - Government Possession Rate","Government - Civilian Possession Rate","Routine Arming of Police","Gun Ownership and Possession","Licensing Records","Firearm Registration","Open Carry Prohibition","Concealed Carry Prohibition")
varz.gun <- c("gun_civ_arms100","gun_gov_arms100","gun_civgov_arms","gun_govciv_arms","gun_pol_arms_desc_q","gun_reg_gunown_q","gun_reg_licrec_q","gun_reg_regist_q","gun_reg_ocarry_q","gun_reg_ccarry_q")
# PGM
varz.pgm <- c("pgm_total")
labz.pgm <- c("Number of pro-government militias")
# Combine labels
dvz <- c(varz.sp,varz.es,varz.pgm,varz.vdem,varz.gun,varz.hr)
labz <- c(labz.sp,labz.es,labz.pgm,labz.vdem,labz.gun,labz.hr)
xvarz <- c("cowi_decs","cowi_peaceyr","cowi_25plus","cowi_50plus","cowi_100plus")[1:2]
xlabz <- c("Decades since conflict","Years since conflict","25+ years since conflict","50+ years since conflict","100+ years since conflict")[1:2]


###
# Data preprocessing
###

# Survival data setup
disag <- data.cy[,sort(unique(ISO))]
data.cy2 <- lapply(seq_along(disag),function(i){#print(i)
  data.sub <- data.cy %>% .[ISO%in%disag[i]&cowi_peaceyr>0&year<2016]
  if(nrow(data.sub)>0){
    row.names(data.sub) <- 1:nrow(data.sub)
    day0 <- as.Date(paste0(min(data.sub$year,na.rm=T),"/01/01"))
    regime.dif <- diff(data.sub$vdem_e_polity2)
    data.sub <- data.sub %>% .[,regime_collapse :=  1*(((is.na(vdem_e_polity2))&(!is.na(c(NA,vdem_e_polity2[-.N]))))|c(FALSE,abs(regime.dif)>sd(regime.dif,na.rm=T)&(!is.na(regime.dif))))]
    t.end <- data.sub[,which(regime_collapse==1)] %>% c(.,nrow(data.sub))
    t.start <- c(1,t.end+1)%>%.[-length(.)]
    if(tail(t.start,1)>nrow(data.sub)){t.start <- t.start[-length(t.start)];t.end <- t.end[-length(t.end)];}
    t <- 1
    surv.mat <- lapply(1:length(t.start),function(t){#print(t)
      data.t <- data.sub %>% .[t.start[t]:t.end[t],] %>% 
        .[,day_start := year%>%dplyr::first()%>%paste0(.,"/01/01")%>%as.Date()] %>%
        .[,day_end := year%>%dplyr::last()%>%paste0(.,"/01/01")%>%as.Date()] %>%
        .[,day_start_n := seq(day0,day_start[1],by="day")%>%length()] %>%
        .[,day_end_n := seq(day_start[1],day_end[1],by="day")%>%length()%>%(function(x){day_start_n+x-1})] %>% 
        .[,sp_new_d := max(sp_new,na.rm=T)] %>% 
        .[,hrt_new_d := 1*(max(diff(n_hrt_party))>0)] %>% .[is.na(hrt_new_d),hrt_new_d:=0] %>%
        .[,gun_gov_arms100 := mean(gun_gov_arms100,na.rm=T)] %>%
        .[,gun_civ_arms100 := mean(gun_civ_arms100,na.rm=T)] %>% 
        .[,gun_civgov_arms := mean(gun_civgov_arms,na.rm=T)] %>% 
        .[,c("time1","time2","time1d","time2d"):=.(day_start_n,day_end_n,day_start,day_end)] %>%
        dplyr::select(time1,time2,time1d,time2d,dplyr::everything()) %>%
        .[.N]
      data.t
    }) %>% data.table::rbindlist() %>% .[,surv_censor := 0] %>% .[year%in%max(year,na.rm=T),surv_censor:=1-regime_collapse[year%in%max(year,na.rm=T)]]
    # tail(surv.mat[,.(year,ISO,vdem_e_polity2,regime_collapse,time1,time2,surv_censor)])
    surv.mat
  }
}) %>% data.table::rbindlist() %>% 
	.[,sp_agencies_d := 1*(sp_agencies>mean(sp_agencies,na.rm=T))] %>% 
	.[,mvmt_frn_d := 1*(vdem_v2clfmove<mean(vdem_v2clfmove,na.rm=T))] %>% 
	.[,mvmt_dom_d := 1*(vdem_v2xcl_dmove<mean(vdem_v2xcl_dmove,na.rm=T))] %>% 
	.[,mvmt_domm_d := 1*(vdem_v2cldmovem_ord<mean(vdem_v2cldmovem_ord,na.rm=T))] %>% 
	.[,mvmt_domw_d := 1*(vdem_v2cldmovew_ord<mean(vdem_v2cldmovew_ord,na.rm=T))] %>% 
	.[,pgm_total_d := 1*(pgm_total>mean(pgm_total,na.rm=T))] %>% 
	.[,vdem_e_autoc_d := 1*(vdem_e_autoc>mean(vdem_e_autoc,na.rm=T)&(!vdem_e_autoc%in%c(-66,-77,-88)))] %>% 
	.[,polity2_aut_d := 1*(vdem_e_polity2<(0))] %>% 
	.[,vdem_v2mecrit_d := 1*(vdem_v2mecrit<mean(vdem_v2mecrit,na.rm=T))] %>% 
	.[,vdem_v2clkill_d := 1*(vdem_v2clkill<mean(vdem_v2clkill,na.rm=T))] %>% 
	.[,vdem_v2xcl_disc_d := 1*(vdem_v2xcl_disc<mean(vdem_v2xcl_disc,na.rm=T))] %>% 
	.[,gun_gov_arms100_d := 1*(gun_gov_arms100>mean(gun_gov_arms100,na.rm=T))] %>% 
	.[,gun_civ_arms100_d := 1*(gun_civ_arms100>mean(gun_gov_arms100,na.rm=T))] %>% 
	.[,gun_civgov_arms_d := 1*(gun_civgov_arms>mean(gun_civgov_arms,na.rm=T))] %>% 
	.[,vdem_v2mecenefi_d := 1*(vdem_v2mecenefi>mean(vdem_v2mecenefi,na.rm=T))]

# Load predicted values from RE model
predz_meta <- lapply(list.files(paste0(out_dir,"Intermediate_Objects/"),pattern="adm1_month_TREAT",full.names=TRUE)%>%grep("predz_",.,value=TRUE),function(i){readRDS(i)%>%.[,source:=i%>%stringr::str_split("predz_|_adm")%>%sapply("[",2)]})%>%data.table::rbindlist()

# xSub files
geosetz <- c("GADM","PRIOGRID")
geosetyrz <- c(2018,2020)
space.agg <- c("adm0","adm1","adm2","clea","prio","hex05")
space.ix <- c("ADM0_CODE","ADM1_CODE","ADM2_CODE","CLEA_CST","PRIO_CODE","HEX05_CODE")
time.agg <- c("year","month","week","day")
time.ix <- c("YEAR","YRMO","WID","TID")
srzz <- c("ACLED","GED","PITF","SCAD")
g0 <- 1; a0 <- 2; t0 <- 2	# Change to g0 = 2, a0 = 5 for PRIOGRID
# Labels
xvarz <- c("sp_agencies_d", "mvmt_frn_d", "vdem_v2xcl_disc_d","vdem_v2mecrit_d","polity2_aut_d")
labmat <- data.table::data.table(varz=c("x_quad","x_th","x_quad_over","x_th_over","x_quad_std","x_th_std","x_quad_mm","x_th_mm","x_quad_ccv","x_quad_cvx","x_quad_mi","x_quad_md","x_th_ccv","x_th_cvx","x_th_mi","x_th_md","x_th_ssr"),labz=c("Threshold (PR)","Threshold (TR)","Threshold $$>$$ max (PR)","Threshold $$>$$ max (TR)","Threshold z-score (PR)","Threshold z-score (TR)","Threshold min-max (PR)","Threshold min-max (TR)","Concave (PR)","Convex (PR)","Monotonically increasing (PR)","Monotonically decreasing (PR)","Concave (TR)","Convex (TR)","Monotonically increasing (TR)","Monotonically decreasing (TR)","Threshold z-score (TR-alt)"),altlabz=c("Natural scale (Polynomial)","Natural scale (Threshold)","Threshold $$>$$ max (Polynomial)","Threshold $$>$$ max (Threshold)","z-score (Polynomial)","z-score (Threshold)","Min-Max (Polynomial)","Min-Max (Threshold)","Concave (Polynomial)","Convex (Polynomial)","Monotonically increasing (Polynomial)","Monotonically decreasing (Polynomial)","Concave (Threshold)","Convex (Threshold)","Monotonically increasing (Threshold)","Monotonically decreasing (Threshold)","z-score (Threshold-alt)"))%>%.[,altlabz:=factor(altlabz,levels=unique(altlabz))]
yvarz <- c("x_quad_over","x_th_over","x_quad_std","x_th_std","x_quad_mm","x_th_mm","x_quad_ccv","x_quad_cvx","x_quad_mi","x_quad_md","x_th_ccv","x_th_cvx","x_th_mi","x_th_md","x_th_ssr")
# Data list
filez <- list.files("Data/EventData",recursive=TRUE) %>% .[!grepl("_yz",.)]  %>% grep(paste0(geosetz[g0],geosetyrz[g0]),.,value=TRUE) %>% grep(paste0(srzz,collapse="|"),.,value=TRUE) %>% grep(paste0(space.agg[a0],"_",time.agg[t0])%>%toupper(),.,value=TRUE) %>% data.table::data.table(fn=.) %>% .[,fn := paste0("Data/EventData/",fn)] %>% .[,source:=fn%>%stringr::str_split("_")%>%sapply("[",2)]%>%.[,unit:=fn%>%stringr::str_split("_")%>%sapply("[",3)] %>% .[,c("x_mean","x_med","x_sd","x_min","x_max","x_mean_ind","x_med_ind","x_sd_ind","x_min_ind","x_max_ind","x_mean_sel","x_med_sel","x_sd_sel","x_min_sel","x_max_sel","YRMO_MIN","YRMO_MAX"):=fn%>%readRDS()%>%.[,.(mean(SIDEA_ANY,na.rm=TRUE),median(SIDEA_ANY,na.rm=TRUE),sd(SIDEA_ANY,na.rm=TRUE),min(SIDEA_ANY,na.rm=TRUE),max(SIDEA_ANY,na.rm=TRUE),mean(SIDEA_IND,na.rm=TRUE),median(SIDEA_IND,na.rm=TRUE),sd(SIDEA_IND,na.rm=TRUE),min(SIDEA_IND,na.rm=TRUE),max(SIDEA_IND,na.rm=TRUE),mean(SIDEA_DIR,na.rm=TRUE),median(SIDEA_DIR,na.rm=TRUE),sd(SIDEA_DIR,na.rm=TRUE),min(SIDEA_DIR,na.rm=TRUE),max(SIDEA_DIR,na.rm=TRUE),min(YRMO[ACTION_ANY>0],na.rm=TRUE),max(YRMO[ACTION_ANY>0],na.rm=TRUE))],by=fn] %>% .[,fn:=NULL]
# Add info to model predictions
predz_meta <- predz_meta %>% merge(filez,by=c("source","unit"))

# Find thresholds
data.fn <- lapply(c("TREAT","TREAT_SEL","TREAT_IND"),function(treatz){#print(treatz)
  # Non-Monotonic
  x_quad_nm <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*all(c(-1, 1) %in% sign(diff(y_quad))),by=c("source","unit")] %>% data.table::setnames("V1","x_quad_nm")
  x_th_nm <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*all(c(-1, 1) %in% sign(diff(y_th))),by=c("source","unit")] %>% data.table::setnames("V1","x_th_nm")
  # Monotonically increasing
  x_quad_mi <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_quad%>%diff()%>%sign())>0)),by=c("source","unit")] %>% data.table::setnames("V1","x_quad_mi")
  x_th_mi <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_th%>%diff()%>%sign())>0)),by=c("source","unit")] %>% data.table::setnames("V1","x_th_mi")
  # Monotonically decreasing
  x_quad_md <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_quad%>%diff()%>%sign())<0)),by=c("source","unit")] %>% data.table::setnames("V1","x_quad_md")
  x_th_md <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_th%>%diff()%>%sign())<0)),by=c("source","unit")] %>% data.table::setnames("V1","x_th_md")
  # Concave
  x_quad_ccv <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_quad%>%diff()%>%diff()%>%sign())<0)),by=c("source","unit")] %>% data.table::setnames("V1","x_quad_ccv")
  x_th_ccv <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_th%>%diff()%>%diff()%>%sign())<0)),by=c("source","unit")] %>% data.table::setnames("V1","x_th_ccv")
  # Convex
  x_quad_cvx <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_quad%>%diff()%>%diff()%>%sign())>0)),by=c("source","unit")] %>% data.table::setnames("V1","x_quad_cvx")
  x_th_cvx <- predz_meta %>% .[treatment%in%treatz] %>% .[,1*(all((y_th%>%diff()%>%diff()%>%sign())>0)),by=c("source","unit")] %>% data.table::setnames("V1","x_th_cvx")
  # Value of threshold
  x_quad <- predz_meta %>% .[treatment%in%treatz] %>% .[,x[which({y_quad%>%diff()%>%sign()%>%diff()}<0)],by=c("source","unit")] %>% data.table::setnames("V1","x_quad")
  x_quad_std <- predz_meta %>% .[treatment%in%treatz] %>% .[,(x[which({y_quad%>%diff()%>%sign()%>%diff()}<0)]-x_mean)/x_sd,by=c("source","unit")] %>% unique() %>% data.table::setnames("V1","x_quad_std")
  x_quad_mm <- predz_meta %>% .[treatment%in%treatz] %>% .[,(x[which({y_quad%>%diff()%>%sign()%>%diff()}<0)]-x_min)/(x_max-x_min),by=c("source","unit")] %>% unique() %>% data.table::setnames("V1","x_quad_mm")
  x_th <- predz_meta %>% .[treatment%in%treatz] %>% .[,x[which({y_th%>%diff()%>%sign()%>%diff()}<0)],by=c("source","unit")] %>% data.table::setnames("V1","x_th")
  x_th_std <- predz_meta %>% .[treatment%in%treatz] %>% .[,(x[which({y_th%>%diff()%>%sign()%>%diff()}<0)]-x_mean)/x_sd,by=c("source","unit")] %>% unique() %>% data.table::setnames("V1","x_th_std")
  x_th_mm <- predz_meta %>% .[treatment%in%treatz] %>% .[,(x[which({y_th%>%diff()%>%sign()%>%diff()}<0)]-x_min)/(x_max-x_min),by=c("source","unit")] %>% unique() %>% data.table::setnames("V1","x_th_mm")
  x_th_ssr <- predz_meta %>% .[treatment%in%treatz] %>% .[,(thres_-x_mean)/x_sd,by=c("source","unit")] %>% unique() %>% data.table::setnames("V1","x_th_ssr")
  # Combine into dt
  data.fn_ <- filez %>% merge(x_quad_nm,by=c("source","unit"),all=TRUE)  %>% merge(x_quad_mi,by=c("source","unit"),all=TRUE) %>% merge(x_quad_md,by=c("source","unit"),all=TRUE) %>% merge(x_quad_ccv,by=c("source","unit"),all=TRUE) %>% merge(x_quad_cvx,by=c("source","unit"),all=TRUE)%>% merge(x_th_nm,by=c("source","unit"),all=TRUE)  %>% merge(x_th_mi,by=c("source","unit"),all=TRUE) %>% merge(x_th_md,by=c("source","unit"),all=TRUE) %>% merge(x_th_ccv,by=c("source","unit"),all=TRUE) %>% merge(x_th_cvx,by=c("source","unit"),all=TRUE) %>% merge(x_quad,by=c("source","unit"),all=TRUE) %>% merge(x_quad_std,by=c("source","unit"),all=TRUE) %>% merge(x_quad_mm,by=c("source","unit"),all=TRUE) %>% merge(x_th,by=c("source","unit"),all=TRUE) %>% merge(x_th_std,by=c("source","unit"),all=TRUE) %>% merge(x_th_mm,by=c("source","unit"),all=TRUE) %>% merge(x_th_ssr,by=c("source","unit"),all=TRUE) %>% .[,year_t1 := round(as.numeric(YRMO_MIN)/100,1)-1] %>% .[,year_tT := round(as.numeric(YRMO_MAX)/100,1)-1] %>% 
    merge(data.cy %>% 
    .[,sp_agencies_d := 1*sp_agencies>quantile(sp_agencies,.9,na.rm=TRUE)] %>% 
    .[,n_hrt_party_d := 1*(n_hrt_party>mean(n_hrt_party,na.rm=T))] %>%
    .[,mvmt_frn_d := 1*(vdem_v2clfmove<mean(vdem_v2clfmove,na.rm=T))] %>% 
    .[,mvmt_dom_d := 1*(vdem_v2xcl_dmove<mean(vdem_v2xcl_dmove,na.rm=T))] %>% 
    .[,mvmt_domm_d := 1*(vdem_v2cldmovem_ord<mean(vdem_v2cldmovem_ord,na.rm=T))] %>% 
    .[,mvmt_domw_d := 1*(vdem_v2cldmovew_ord<mean(vdem_v2cldmovew_ord,na.rm=T))] %>% 
    .[,pgm_total_d := 1*(pgm_total>mean(pgm_total,na.rm=T))] %>% 
    .[,vdem_e_autoc_d := 1*(vdem_e_autoc>mean(vdem_e_autoc,na.rm=T)&(!vdem_e_autoc%in%c(-66,-77,-88)))] %>% 
    .[,polity2_aut_d := 1*(vdem_e_polity2<(0))] %>% 
    .[,vdem_v2mecrit_d := 1*(vdem_v2mecrit<mean(vdem_v2mecrit,na.rm=T))] %>% 
    .[,vdem_v2clkill_d := 1*(vdem_v2clkill<mean(vdem_v2clkill,na.rm=T))] %>% 
    .[,vdem_v2xcl_disc_d := 1*(vdem_v2xcl_disc<mean(vdem_v2xcl_disc,na.rm=T))] %>% 
    .[,gun_gov_arms100_d := 1*(gun_gov_arms100>mean(gun_gov_arms100,na.rm=T))] %>% 
    .[,gun_civ_arms100_d := 1*(gun_civ_arms100>mean(gun_gov_arms100,na.rm=T))] %>% 
    .[,gun_civgov_arms_d := 1*(gun_civgov_arms>mean(gun_civgov_arms,na.rm=T))] %>% 
    .[,vdem_v2mecenefi_d := 1*(vdem_v2mecenefi>mean(vdem_v2mecenefi,na.rm=T))],by.x=c("unit","year_t1"),by.y=c("ISO","year")) %>%
    .[,x_quad_over := 1*(x_quad>x_max)] %>%
    .[,x_th_over := 1*(x_th>x_max)] %>%
    .[,treatment := treatz]
  data.fn_
}) %>% data.table::rbindlist()
data.fn



##################################
# Render figures and tables
##################################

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
# Table 1: Combined table (4 cols) threshold levels
###

# Lower part
mean_thres_combo <- list(mean_thres_sp%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_sp","ks_test_sp")),mean_thres_ext%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_es","ks_test_es")),mean_thres_fd%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_fd","ks_test_fd")),mean_thres_hr%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_hr","ks_test_hr")))%>%cbind_dupnames()%>%.[,scale:=tvar%>%stringr::str_split(" \\(|\\)")%>%sapply("[",1)]%>%.[!grepl("Natural",scale)]%>%.[duplicated(scale),scale:=""]%>% .[,scale:=scale%>%gsub(" scale$","",.)]%>%.[,model:=tvar%>%stringr::str_split(" \\(|\\)")%>%sapply("[",2)]%>%.[,.SD,.SDcols=grep("scale|model|median|diff_|ks_test_",names(.),value=TRUE)]
out_tab_ <- mean_thres_combo %>% .[,.(scale,model,median_sp,median_nsp,ks_test_sp,median_es,median_nes,ks_test_es,median_fd,median_nfd,ks_test_fd,median_hr,median_nhr,ks_test_hr)] %>% data.table::setnames(c("Scale of $\\widehat{\\tau}$","Model","$\\widehat{\\tau_\\text{hi sp}}$","$\\widehat{\\tau_{\\text{lo sp}}}$","K.S.","$\\widehat{\\tau_{\\text{es}}}$","$\\widehat{\\tau_\\text{no es}}$","K.S. ","$\\widehat{\\tau_{\\text{fd}}}$","$\\widehat{\\tau_\\text{no fd}}$","K.S.  ","$\\widehat{\\tau_{\\text{hr}}}$","$\\widehat{\\tau_\\text{no hr}}$","K.S.   "))
names_th <- names(out_tab_)

# Upper part
mean_thres_combo_mi <- list(mean_thres_sp2%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_sp","ks_test_sp")),mean_thres_ext2%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_es","ks_test_es")),mean_thres_fd2%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_fd","ks_test_fd")),mean_thres_hr2%>%data.table::copy()%>%data.table::setnames(c("diff","ks_test"),c("diff_hr","ks_test_hr")))%>%cbind_dupnames()%>%.[,scale:=""]%>%.[duplicated(scale),scale:=""]%>%.[,model:=tvar%>%stringr::str_split(" \\(|\\)")%>%sapply("[",2)]%>%.[,.SD,.SDcols=grep("scale|model|median|diff_|ks_test_",names(.),value=TRUE)]
out_tab_mi <- mean_thres_combo_mi %>% .[,.(scale,model,median_sp,median_nsp,ks_test_sp,median_es,median_nes,ks_test_es,median_fd,median_nfd,ks_test_fd,median_hr,median_nhr,ks_test_hr)] %>% data.table::setnames(c(" ","Model","$\\widehat{\\pi_\\text{hi sp}}$","$\\widehat{\\pi_{\\text{lo sp}}}$","K.S.","$\\widehat{\\pi_{\\text{es}}}$","$\\widehat{\\pi_\\text{no es}}$","K.S. ","$\\widehat{\\pi_{\\text{fd}}}$","$\\widehat{\\pi_\\text{no fd}}$","K.S.  ","$\\widehat{\\pi_{\\text{hr}}}$","$\\widehat{\\pi_\\text{no hr}}$","K.S.   ")) 

# Combine
out_tab <- out_tab_mi %>% dplyr::bind_rows(out_tab_ %>% data.table::copy() %>% data.table::setnames(names(out_tab_mi)))
out_tab %>% xtable::xtable(caption="\\textsc{Variation in threshold levels}. $\\pi$ is the proportion of countries for which the DRF is /-shaped (monotonically increasing). $\\widehat{\\tau}$ is the median estimated threshold for countries with a $\\wedge$-shaped DRF. ``hi sp'' (``lo sp'') denotes governments with (without) a high number of secret police agencies prior to the conflict (90th percentile). ``es'' (``no es'') denotes governments whose challengers did (not) receive external support. ``fd'' (``no fd'') denotes countries where freedom of discussion was unrestricted (restricted) when conflict began. ``hr'' (``no hr'') denotes countries that had (not) ratified the ICCPR before the conflict began. ``K.S.'' is Kolmogorov-Smirnov test statistic and significance level (***$p<0.001$, ***$p<0.01$, *$p<0.05$, '$p<0.1$). $z$-score standardization expresses threshold values as standard deviations above mean levels of repression per province-month. Min-Max standardization rescales threshold levels to the inverval of 0 and 1.",label="tab:thresz_combo",align="rrr|lll|lll|lll|lll",digits=2)%>%xtable::print.xtable(booktabs=TRUE,include.rownames=FALSE,file=paste0(out_dir,"tab1_thresz_combo.tex"),table.placement = "H",size="scriptsize",sanitize.text.function = identity, add.to.row=list(pos=list(-1,2),command=c("\\multicolumn{1}{c}{}&\\multicolumn{1}{c}{}&\\multicolumn{3}{c}{(a) Information}&\\multicolumn{3}{c}{(b) External support}&\\multicolumn{3}{c}{(c) Free discussion}&\\multicolumn{3}{c}{(d) Legal constraints} \\\\[1ex]",names_th%>%paste0(collapse="&")%>%paste0("\\\\")%>%paste0("[1ex]\\toprule ",.))),hline.after=c(-1,0,2,nrow(.)))

#printing replicated Table 1
library(knitr)
install.packages("kableExtra")
library(kableExtra)

out_tab %>%
  kable(
    format = "latex",
    booktabs = TRUE,
    digits = 3,
    caption = "Replication of Table 1",
    col.names = c(
      "Model",
      "$\\widehat{\\pi}_{\\text{hi sp}}$",
      "$\\widehat{\\pi}_{\\text{lo sp}}$",
      "K-S"
    ),
    escape = FALSE,
    align = c("l", "c", "c", "c")
  ) %>%
  kable_styling(
    latex_options = c("hold_position"),
    font_size = 10
  )
#### extension

library(data.table)
library(stringr)

# Locate the existing prediction files
pred_files <- list.files(
  "Output/Intermediate_Objects/",
  pattern = "predz_.*_adm1_month_TREAT",
  full.names = TRUE
)

# Check that files were found
print(basename(pred_files))

# Read and combine prediction files
predz_list <- lapply(pred_files, function(f) {
  
  x <- as.data.table(readRDS(f))
  
  # Extract source name from filename
  x[, source := sub(
    "^predz_(.*)_adm1_month_TREAT.*$",
    "\\1",
    basename(f)
  )]
  
  return(x)
})

predz_meta <- rbindlist(
  predz_list,
  fill = TRUE
)

# Check available variables
names(predz_meta)

# Count countries by source
country_coverage <- predz_meta[
  ,
  .(
    countries = uniqueN(unit),
    country_codes = paste(
      sort(unique(unit)),
      collapse = ", "
    )
  ),
  by = source
]

print(country_coverage)

# Total unique countries
cat(
  "\nTotal unique countries:",
  uniqueN(predz_meta$unit)
) # = 71, like original

event_files <- list.files(
  "Data/EventData/",
  recursive = TRUE,
  full.names = TRUE
)

event_files <- event_files[
  grepl("GADM2018", event_files) &
    grepl("ACLED|GED|PITF|SCAD", event_files) &
    grepl("ADM1_MONTH", event_files)
]

event_coverage <- data.table(
  file = basename(event_files)
)

print(event_coverage)


# Extract country codes and sources from filenames
event_coverage <- data.table(
  filename = basename(event_files)
)

event_coverage[
  ,
  c("source", "country") := tstrsplit(
    filename,
    "_",
    fixed = TRUE
  )[2:3]
]

# Unique countries in the event data
event_countries <- sort(unique(event_coverage$country))

# Countries in the original prediction files
original_countries <- sort(unique(predz_meta$unit))

# Countries available but not included in original predictions
additional_countries <- setdiff(
  event_countries,
  original_countries
)

cat("Countries in event files:", length(event_countries), "\n")
cat("Countries in original predictions:", length(original_countries), "\n")
cat("Additional available countries:", length(additional_countries), "\n")

print(additional_countries)

# Country coverage by source
source_coverage <- event_coverage[
  ,
  .(
    total_countries = uniqueN(country),
    original_countries = length(
      intersect(unique(country), original_countries)
    ),
    additional_countries = length(
      setdiff(unique(country), original_countries)
    ),
    additional_codes = paste(
      sort(setdiff(unique(country), original_countries)),
      collapse = ", "
    )
  ),
  by = source
]

print(source_coverage)

additional_coverage <- copy(event_coverage[
  country %in% additional_countries
])

additional_coverage[, file_path := file.path(
  "Data/EventData",
  filename
)]

treatment_coverage <- rbindlist(
  lapply(seq_len(nrow(additional_coverage)), function(i) {
    
    dat <- readRDS(additional_coverage$file_path[i])
    
    data.table(
      source = additional_coverage$source[i],
      country = additional_coverage$country[i],
      unique_treat = uniqueN(dat$SIDEA_ANY)
    )
  })
)

# Apply  original source-specific criteria
treatment_coverage[, eligible := fifelse(
  source %in% c("ACLED", "GED"),
  unique_treat >= 10,
  fifelse(
    source == "SCAD",
    unique_treat >= 5,
    unique_treat >= 3
  )
)]

# Summarize eligible additional countries by source
treatment_coverage[
  ,
  .(
    countries_available = .N,
    eligible_countries = sum(eligible),
    ineligible_countries = sum(!eligible)
  ),
  by = source
]

# List eligible countries
treatment_coverage[eligible == TRUE]

# Load cross-national data
cy <- as.data.table(
  readRDS("Data/CrossNational/cy_data.RDS")
)

# Keep eligible additional country-source combinations
eligible_files <- copy(
  treatment_coverage[eligible == TRUE]
)

# Attach the corresponding xSub file paths
eligible_files <- merge(
  eligible_files,
  additional_coverage[, .(source, country, file_path)],
  by = c("source", "country"),
  all.x = TRUE
)

# Calculate the event-data period and check covariate availability
covariate_coverage <- rbindlist(
  lapply(seq_len(nrow(eligible_files)), function(i) {
    
    dat <- readRDS(eligible_files$file_path[i])
    
    event_year_start <- round(
      as.numeric(min(dat$YRMO[dat$ACTION_ANY > 0], na.rm = TRUE)) / 100,
      1
    ) - 1
    
    event_year_end <- round(
      as.numeric(max(dat$YRMO[dat$ACTION_ANY > 0], na.rm = TRUE)) / 100,
      1
    ) - 1
    
    country_data <- cy[ISO == eligible_files$country[i]]
    
    data.table(
      source = eligible_files$source[i],
      country = eligible_files$country[i],
      event_start = event_year_start,
      event_end = event_year_end,
      in_cy_data = nrow(country_data) > 0,
      has_start_year = any(
        country_data$year == event_year_start,
        na.rm = TRUE
      ),
      available_years = uniqueN(country_data$year)
    )
  })
)

print(covariate_coverage)

# Summary by event source
covariate_coverage[
  ,
  .(
    eligible_combinations = .N,
    countries_in_cy_data = sum(in_cy_data),
    countries_with_start_year = sum(has_start_year)
  ),
  by = source
]

covariate_coverage[
  in_cy_data == FALSE | has_start_year == FALSE,
  .(
    source,
    country,
    event_start,
    event_end,
    in_cy_data,
    has_start_year,
    available_years
  )
]

covariate_coverage[
  in_cy_data == TRUE & has_start_year == TRUE,
  .(source, country, event_start, event_end)
]


exact_eligibility <- rbindlist(
  lapply(seq_len(nrow(eligible_files)), function(i) {
    
    dat <- as.data.table(
      readRDS(eligible_files$file_path[i])
    )
    
    # Reproduce the original ordering and variable construction
    setorderv(dat, c("ADM1_CODE", "YRMO"))
    
    dat[, Y := SIDEA_ANY]
    dat[, TREAT := shift(SIDEA_ANY, 1), by = ADM1_CODE]
    
    n_treat <- uniqueN(dat$TREAT, na.rm = TRUE)
    n_outcome <- uniqueN(dat$Y, na.rm = TRUE)
    
    source <- eligible_files$source[i]
    
    eligible <- switch(
      source,
      ACLED = n_treat >= 10 && n_outcome >= 10,
      GED   = n_treat >= 10 && n_outcome >= 10,
      PITF  = n_treat > 3 && n_outcome > 2,
      SCAD  = n_treat > 5 && n_outcome > 2
    )
    
    data.table(
      source = source,
      country = eligible_files$country[i],
      unique_treatment = n_treat,
      unique_outcome = n_outcome,
      eligible = eligible
    )
  })
)

print(exact_eligibility)

# Keep combinations that pass the exact original eligibility
# criteria and have a matching country-year observation
extension_sample <- merge(
  exact_eligibility[eligible == TRUE],
  covariate_coverage[
    in_cy_data == TRUE & has_start_year == TRUE
  ],
  by = c("source", "country")
)

# Calculate the same cutoff used in the original Table 1 code
discussion_cutoff <- mean(
  cy$vdem_v2xcl_disc,
  na.rm = TRUE
)

# Attach the country-year discussion measure
extension_fd <- merge(
  extension_sample,
  cy[, .(ISO, year, vdem_v2xcl_disc)],
  by.x = c("country", "event_start"),
  by.y = c("ISO", "year"),
  all.x = TRUE
)

# Reproduce the original binary classification
extension_fd[, discussion_group :=
               as.integer(vdem_v2xcl_disc < discussion_cutoff)
]

extension_fd[, .(
  source,
  country,
  event_start,
  vdem_v2xcl_disc,
  discussion_group
)]

# Check coverage and group distribution
extension_fd[, .(
  combinations = .N,
  nonmissing_discussion = sum(!is.na(vdem_v2xcl_disc)),
  missing_discussion = sum(is.na(vdem_v2xcl_disc))
)]

extension_fd[
  ,
  .N,
  by = discussion_group
]

extension_fd_unique <- unique(
  extension_fd,
  by = c("source", "country", "event_start")
)

# Confirm the unique sample
extension_fd_unique[
  ,
  .(source, country, event_start,
    vdem_v2xcl_disc, discussion_group)
]

# Recheck group distribution
extension_fd_unique[
  ,
  .N,
  by = discussion_group
]


# ============================================================
# GEOGRAPHIC EXTENSION: FREE-DISCUSSION PANEL OF TABLE 1
# Yuri Zhukov (2023), "Repression Works (Just Not in Moderation)"
# ============================================================

library(lme4)
library(lfe)
library(Formula)
library(forecast)


# ------------------------------------------------------------
# 1. Set directories and identify the existing xSub files
# ------------------------------------------------------------

out_dir <- "Output/"
ext_dir <- "Output/Extension_FreeDiscussion/"
ext_intermediate <- file.path(ext_dir, "Intermediate_Objects")

dir.create(ext_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(ext_intermediate, recursive = TRUE, showWarnings = FALSE)

sources_to_refit <- c("ACLED", "GED")

# Original geographic and temporal unit
geoset <- "GADM2018"
space_agg <- "adm1"
space_ix <- "ADM1_CODE"
time_agg <- "month"
time_ix <- "YRMO"

all_event_files <- list.files(
  "Data/EventData",
  recursive = TRUE,
  full.names = TRUE
)

all_event_files <- all_event_files[
  !grepl("_yz", basename(all_event_files))
]

# Keep GADM 2018, ADM1, monthly files
event_files <- all_event_files[
  grepl("GADM2018", basename(all_event_files)) &
    grepl("ADM1_MONTH", basename(all_event_files))
]

# Extract source and country ISO from filenames:
# xSub_SOURCE_ISO_GADM2018_ADM1_MONTH.RDS
get_file_info <- function(f) {
  parts <- strsplit(basename(f), "_")[[1]]
  
  data.table(
    file = f,
    source = parts[2],
    unit = parts[3]
  )
}

event_file_info <- rbindlist(
  lapply(event_files, get_file_info)
)

# ------------------------------------------------------------
# 2. Function to prepare the source-specific event data
# ------------------------------------------------------------
library(data.table)
prepare_source_data <- function(src) {
  
  files_src <- event_file_info[
    source == src,
    file
  ]
  
  if (length(files_src) == 0) {
    stop(paste("No event files found for", src))
  }
  
  source_data <- rbindlist(
    lapply(files_src, function(f) {
      
      iso <- get_file_info(f)$unit
      
      dat <- as.data.table(readRDS(f))
      
      dat[, (time_ix) := as.numeric(get(time_ix))]
      
      setorderv(dat, c(space_ix, time_ix))
      
      # Outcome: rebel violence
      dat[, Y := SIDEB_ANY]
      
      # Lagged government violence measures
      dat[, c("TREAT", "TREAT_IND", "TREAT_SEL", "X_YLAG") :=
            shift(
              .SD,
              1,
              type = "lag"
            ),
          .SDcols = c(
            "SIDEA_ANY",
            "SIDEA_IND",
            "SIDEA_DIR",
            "Y"
          ),
          by = space_ix
      ]
      
      # Year and month
      dat[, YEAR := floor(get(time_ix) / 100)]
      
      dat[, MONTH :=
            ceiling(
              100 * (
                get(time_ix) / 100 -
                  floor(get(time_ix) / 100)
              )
            )
      ]
      
      # Country identifier
      dat[, ISO := iso]
      
      # Original outcome transformation
      dat[, Y_log_ := log(Y + 1)]
      
      dat
      
    }),
    fill = TRUE
  )
  
  source_data
}

# ------------------------------------------------------------
# 3. Estimate models for one source
# ------------------------------------------------------------

fit_source_extension <- function(src) {
  
  cat("\n====================================\n")
  cat("Estimating expanded sample:", src, "\n")
  cat("====================================\n")
  
  dir.create(
    ext_intermediate,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  data0 <- as.data.table(prepare_source_data(src))
  
  # ----------------------------------------------------------
  # 1. Determine country eligibility
  # ----------------------------------------------------------
  
  eligibility <- data0[
    ,
    .(
      unique_treatment = uniqueN(TREAT, na.rm = TRUE),
      unique_outcome = uniqueN(Y, na.rm = TRUE)
    ),
    by = ISO
  ]
  
  eligible_countries <- eligibility[
    unique_treatment >= 10 &
      unique_outcome >= 10,
    ISO
  ]
  
  cat("\nEligible countries:\n")
  print(eligible_countries)
  
  cat(
    "\nNumber of eligible countries:",
    length(eligible_countries),
    "\n"
  )
  
  if (length(eligible_countries) == 0) {
    stop("No eligible countries found for ", src)
  }
  
  # Keep original and newly eligible countries
  X <- copy(data0[ISO %in% eligible_countries])
  
  # Save eligibility results
  saveRDS(
    eligibility,
    file.path(
      ext_intermediate,
      paste0("eligibility_", src, ".RDS")
    )
  )
  
  # ----------------------------------------------------------
  # 3a. Estimate country-specific thresholds
  # ----------------------------------------------------------
  
  form_thres <- as.formula(
    paste0(
      "Y_log_ ~ 1 + I_THRES + TREAT + X_I | ",
      space_ix,
      " + ",
      time_ix
    )
  )
  
  form_thres <- Formula::as.Formula(form_thres)
  
  cat("\nThreshold regression formula:\n")
  print(form_thres)
  
  # Identify variables required for estimation
  required_vars <- setdiff(
    all.vars(form_thres),
    c("I_THRES", "X_I")
  )
  
  cat("\nRequired regression variables:\n")
  print(required_vars)
  
  # Check whether required variables exist
  missing_vars <- setdiff(
    required_vars,
    names(X)
  )
  
  if (length(missing_vars) > 0) {
    stop(
      "Missing regression variables: ",
      paste(missing_vars, collapse = ", ")
    )
  }
  
  # Identify complete observations
  valid_rows <- complete.cases(
    X[, ..required_vars]
  )
  
  # Exclude infinite numeric values
  for (v in required_vars) {
    
    if (is.numeric(X[[v]])) {
      
      valid_rows <- valid_rows &
        is.finite(X[[v]])
      
    }
  }
  
  # Examine usable observations by country
  X[, valid_regression_row := valid_rows]
  
  diagnostics <- X[
    ,
    .(
      total_obs = .N,
      valid_obs = sum(valid_regression_row),
      invalid_obs = sum(!valid_regression_row),
      unique_treat = uniqueN(
        TREAT,
        na.rm = TRUE
      ),
      unique_y = uniqueN(
        Y,
        na.rm = TRUE
      )
    ),
    by = ISO
  ]
  
  cat("\nRegression data diagnostics:\n")
  print(diagnostics)
  
  saveRDS(
    diagnostics,
    file.path(
      ext_intermediate,
      paste0("diagnostics_", src, ".RDS")
    )
  )
  
  # Stop if a country has no valid observations
  if (any(diagnostics$valid_obs == 0)) {
    
    cat("\nCountries with no valid observations:\n")
    
    print(
      diagnostics[valid_obs == 0]
    )
    
    stop(
      "Some countries have no valid regression observations."
    )
  }
  
  # Construct threshold grid using observed treatment values
  thres_vec <- X[
    valid_regression_row == TRUE,
    .(V1 = sort(unique(TREAT))),
    by = ISO
  ]
  
  setorder(thres_vec, ISO, V1)
  
  cat("\nThreshold candidates by country:\n")
  
  print(
    thres_vec[, .N, by = ISO]
  )
  
  cat(
    "\nTotal threshold candidates:",
    nrow(thres_vec),
    "\n"
  )
  
  if (nrow(thres_vec) == 0) {
    stop("No valid threshold candidates.")
  }
  
  # Estimate each candidate threshold
  ssr_vec <- rbindlist(
    
    lapply(seq_len(nrow(thres_vec)), function(i) {
      
      iso_i <- thres_vec[i, ISO]
      thres_i <- thres_vec[i, V1]
      
      if (i %% 100 == 0 || i == 1) {
        
        cat(
          "Candidate", i,
          "of", nrow(thres_vec),
          "| Country:", iso_i,
          "| Threshold:", thres_i,
          "\n"
        )
      }
      
      # Select valid observations for this country
      X_i <- copy(
        X[
          ISO == iso_i &
            valid_regression_row == TRUE
        ]
      )
      
      # Construct threshold variables
      X_i[
        ,
        I_THRES := as.integer(TREAT > thres_i)
      ]
      
      X_i[
        ,
        X_I := I_THRES * TREAT
      ]
      
      # Estimate threshold regression
      model_i <- tryCatch(
        
        lfe::felm(
          form_thres,
          data = X_i
        ),
        
        error = function(e) {
          
          cat(
            "\nFAILED:",
            iso_i,
            "| Threshold:", thres_i,
            "| Error:", conditionMessage(e),
            "\n"
          )
          
          return(NULL)
        }
      )
      
      # Calculate sum of squared residuals
      ssr_i <- NA_real_
      
      if (!is.null(model_i)) {
        
        residuals_i <- model_i$residuals
        
        if (
          length(residuals_i) > 0 &&
          all(is.finite(residuals_i))
        ) {
          
          ssr_i <- sum(residuals_i^2)
          
        }
      }
      
      data.table(
        iso = iso_i,
        thres = thres_i,
        ssr_uw = ssr_i
      )
      
    }),
    
    fill = TRUE
  )
  
  # ----------------------------------------------------------
  # Threshold estimation diagnostics
  # ----------------------------------------------------------
  
  threshold_diagnostics <- ssr_vec[
    ,
    .(
      candidates = .N,
      successful = sum(is.finite(ssr_uw)),
      failed = sum(!is.finite(ssr_uw))
    ),
    by = iso
  ]
  
  cat("\nThreshold estimation diagnostics:\n")
  print(threshold_diagnostics)
  
  # Save intermediate threshold results
  saveRDS(
    ssr_vec,
    file.path(
      ext_intermediate,
      paste0("ssr_", src, ".RDS")
    )
  )
  
  saveRDS(
    threshold_diagnostics,
    file.path(
      ext_intermediate,
      paste0(
        "threshold_diagnostics_",
        src,
        ".RDS"
      )
    )
  )
  
  # Stop if any country has no successful estimates
  if (any(threshold_diagnostics$successful == 0)) {
    
    cat("\nCountries with failed threshold estimation:\n")
    
    print(
      threshold_diagnostics[successful == 0]
    )
    
    stop(
      "Threshold estimation failed for one or more countries."
    )
  }
  
  # Select threshold with smallest SSR
  # Retain largest threshold in the event of a tie
  thres_uw <- ssr_vec[
    is.finite(ssr_uw),
    .(
      V1 = max(
        thres[ssr_uw == min(ssr_uw)]
      )
    ),
    by = iso
  ]
  
  cat("\nEstimated country-specific thresholds:\n")
  print(thres_uw)
  
  saveRDS(
    thres_uw,
    file.path(
      ext_intermediate,
      paste0("thresholds_", src, ".RDS")
    )
  )
  
  # Attach estimated thresholds to each country
  X[
    ,
    thres_ := thres_uw$V1[
      match(ISO, thres_uw$iso)
    ]
  ]
  
  # Check for missing thresholds
  if (anyNA(X$thres_)) {
    stop("Missing country-specific thresholds.")
  }
  
  # Construct model variables
  X[, I_THRES := as.integer(TREAT > thres_)]
  X[, X_I := I_THRES * TREAT]
  X[, TREAT2 := TREAT^2]
  
  # Remove temporary diagnostic variable
  X[, valid_regression_row := NULL]
  
  # ----------------------------------------------------------
  # 3b. Quadratic random-effects model
  # ----------------------------------------------------------
  
  cat("\nEstimating quadratic random-effects model...\n")
  
  form_quad <- as.formula(
    paste0(
      "Y_log_ ~ 1 + ",
      "(1 + TREAT + TREAT2 | ISO) + ",
      "(1 | YEAR) + ",
      "(1 | MONTH)"
    )
  )
  
  mod_re_quad <- lme4::lmer(
    
    form_quad,
    
    data = X,
    
    control = lme4::lmerControl(
      optimizer = "nloptwrap",
      optCtrl = list(
        maxeval = 200000
      )
    ),
    
    REML = FALSE
  )
  
  print(summary(mod_re_quad))
  
  # Save quadratic model immediately
  saveRDS(
    mod_re_quad,
    file.path(
      ext_intermediate,
      paste0("model_quadratic_", src, ".RDS")
    )
  )
  
  cat(
    "\nQuadratic model singular:",
    lme4::isSingular(mod_re_quad),
    "\n"
  )
  
  # ----------------------------------------------------------
  # 3c. Threshold random-effects model
  # ----------------------------------------------------------
  
  cat("\nEstimating threshold random-effects model...\n")
  
  form_re_th <- as.formula(
    paste0(
      "Y_log_ ~ 1 + ",
      "(1 + TREAT + I_THRES + X_I | ISO) + ",
      "(1 | YEAR) + ",
      "(1 | MONTH)"
    )
  )
  
  mod_re_th <- lme4::lmer(
    
    form_re_th,
    
    data = X,
    
    control = lme4::lmerControl(
      optimizer = "nloptwrap",
      optCtrl = list(
        maxeval = 200000
      )
    ),
    
    REML = FALSE
  )
  
  print(summary(mod_re_th))
  
  # Save threshold model immediately
  saveRDS(
    mod_re_th,
    file.path(
      ext_intermediate,
      paste0("model_threshold_", src, ".RDS")
    )
  )
  
  cat(
    "\nThreshold model singular:",
    lme4::isSingular(mod_re_th),
    "\n"
  )
  
  # ----------------------------------------------------------
  # 3d. Generate country-specific predictions
  # ----------------------------------------------------------
  
  cat("\nGenerating quadratic predictions...\n")
  
  predz_quad <- predman_re(
    
    mod = mod_re_quad,
    
    X = X,
    
    re = "ISO",
    
    varx = "TREAT",
    
    condz = list(
      TREAT2 = "TREAT^2"
    )
  )
  
  cat("\nGenerating threshold predictions...\n")
  assign("thres_uw", thres_uw, envir = .GlobalEnv)
  predz_th <- predman_re(
    
    mod = mod_re_th,
    
    X = X,
    
    re = "ISO",
    
    varx = "TREAT",
    
    condz = list(
      thres_ = "thres_uw[iso==row.names(re.beta)[j],V1]",
      I_THRES = "1*(TREAT>thres_)",
      X_I = "I_THRES*TREAT",
      thres_ = "NULL"
    )
  )
  
  # Convert predictions to data.tables
  predz_quad <- as.data.table(predz_quad)
  predz_th <- as.data.table(predz_th)
  
  # Attach country-specific thresholds
  predz_th[
    ,
    thres_ := thres_uw$V1[
      match(unit, thres_uw$iso)
    ]
  ]
  
  # Rename prediction variables
  setnames(
    predz_quad,
    "y",
    "y_quad"
  )
  
  setnames(
    predz_th,
    "y",
    "y_th"
  )
  
  # Combine polynomial and threshold predictions
  predz_out <- merge(
    predz_quad,
    predz_th,
    by = c("unit", "x")
  )
  
  predz_out[, treatment := "TREAT"]
  
  if (nrow(predz_out) == 0) {
    stop("Merged prediction dataset is empty.")
  }
  
  # ----------------------------------------------------------
  # 3e. Save predictions and model objects
  # ----------------------------------------------------------
  
  saveRDS(
    
    predz_out,
    
    file.path(
      ext_intermediate,
      paste0(
        "predz_",
        src,
        "_adm1_month_TREAT.RDS"
      )
    )
  )
  
  saveRDS(
    
    list(
      model_quadratic = mod_re_quad,
      model_threshold = mod_re_th,
      country_thresholds = thres_uw,
      eligibility = eligibility,
      diagnostics = diagnostics,
      threshold_diagnostics = threshold_diagnostics,
      estimation_data = X
    ),
    
    file.path(
      ext_intermediate,
      paste0("models_", src, ".RDS")
    )
  )
  
  cat("\n====================================\n")
  cat("Finished:", src, "\n")
  
  cat(
    "Countries in prepared sample:",
    uniqueN(X$ISO),
    "\n"
  )
  
  cat(
    "Countries with predictions:",
    uniqueN(predz_out$unit),
    "\n"
  )
  
  cat(
    "Total predictions:",
    nrow(predz_out),
    "\n"
  )
  
  cat("====================================\n")
  
  return(predz_out)
}
options(error = NULL)
# ------------------------------------------------------------
# 4. Run the expanded ACLED and GED models
# ------------------------------------------------------------

predz_acled <- fit_source_extension("ACLED")
predz_ged <- fit_source_extension("GED")


#double check

dim(predz_acled)
head(predz_acled)
names(predz_acled)
summary(predz_acled)
predz_acled[, .N, by = unit]

predz_acled[, .(
  invalid_quad = sum(!is.finite(y_quad)),
  invalid_th = sum(!is.finite(y_th)),
  invalid_threshold = sum(!is.finite(thres_))
)]

src <- "GED"

thres_uw <- readRDS(
  file.path(ext_intermediate, "thresholds_GED.RDS")
)

eligibility <- readRDS(
  file.path(ext_intermediate, "eligibility_GED.RDS")
)

mod_re_quad <- readRDS(
  file.path(ext_intermediate, "model_quadratic_GED.RDS")
)

eligible_countries <- eligibility[
  unique_treatment >= 10 &
    unique_outcome >= 10,
  ISO
]

X <- as.data.table(prepare_source_data("GED"))

X <- X[ISO %in% eligible_countries]

X[, thres_ := thres_uw$V1[
  match(ISO, thres_uw$iso)
]]

X[, I_THRES := as.integer(TREAT > thres_)]
X[, X_I := I_THRES * TREAT]
X[, TREAT2 := TREAT^2]

mod_re_th <- lme4::lmer(
  Y_log_ ~ 1 +
    (1 + TREAT + I_THRES + X_I | ISO) +
    (1 | YEAR) +
    (1 | MONTH),
  
  data = X,
  
  control = lme4::lmerControl(
    optimizer = "nloptwrap",
    optCtrl = list(
      maxeval = 20000
    )
  ),
  
  REML = FALSE,
  verbose = 1
)

saveRDS(
  mod_re_th,
  file.path(
    ext_intermediate,
    "model_threshold_GED.RDS"
  )
)

summary(mod_re_th)

lme4::isSingular(mod_re_th)

mod_re_th@optinfo$conv

predz_acled <- readRDS(
  file.path(
    ext_intermediate,
    "predz_ACLED_adm1_month_TREAT.RDS"
  )
)

predz_ged <- readRDS(
  file.path(
    ext_intermediate,
    "predz_GED_adm1_month_TREAT.RDS"
  )
)

predz_new_list <- list(
  ACLED = predz_acled,
  GED = predz_ged
)
names(predz_new_list) <- sources_to_refit

predz_new <- rbindlist(
  lapply(names(predz_new_list), function(src) {
    z <- copy(predz_new_list[[src]])
    z[, source := src]
    z
  }),
  fill = TRUE
)

saveRDS(
  predz_new,
  file.path(ext_intermediate, "predictions_ACLED_GED_extended.RDS")
)

# Save a copy of the exact additional-country eligibility results
# for documentation.
cat("\nACLED and GED estimation completed.\n")


# ============================================================
# 5. Load original predictions and combine samples
# ============================================================

original_pred_dir <- "Output/Intermediate_Objects/"

original_pred_files <- list.files(
  original_pred_dir,
  pattern = "^predz_(ACLED|GED|PITF|SCAD)_adm1_month_TREAT\\.RDS$",
  full.names = TRUE
)

read_prediction_file <- function(f) {
  
  z <- as.data.table(readRDS(f))
  
  src <- sub(
    "^predz_([^_]+)_.*$",
    "\\1",
    basename(f)
  )
  
  z[, source := src]
  
  z
}

original_predictions <- rbindlist(
  lapply(original_pred_files, read_prediction_file),
  fill = TRUE
)

# Original full sample
predz_original <- copy(original_predictions)

# Extended sample:
# - New ACLED predictions
# - New GED predictions
# - Original PITF predictions
# - Original SCAD predictions

predz_extended <- rbindlist(
  list(
    predz_new,
    original_predictions[
      source %in% c("PITF", "SCAD")
    ]
  ),
  fill = TRUE
)

# Save both prediction sets
saveRDS(
  predz_original,
  file.path(ext_intermediate, "predictions_original_all_sources.RDS")
)

saveRDS(
  predz_extended,
  file.path(ext_intermediate, "predictions_extended_all_sources.RDS")
)

cat("\nOriginal prediction countries by source:\n")
print(predz_original[, uniqueN(unit), by = source])

cat("\nExtended prediction countries by source:\n")
print(predz_extended[, uniqueN(unit), by = source])


# ============================================================
# 6. Load event-file metadata and cross-national data
# ============================================================

# Event-file metadata, calculated in the same way as the
# original Table 1 code.

file_meta <- rbindlist(
  lapply(event_files, function(f) {
    
    info <- get_file_info(f)
    dat <- as.data.table(readRDS(f))
    
    data.table(
      source = info$source,
      unit = info$unit,
      
      x_mean = mean(dat$SIDEA_ANY, na.rm = TRUE),
      x_med = median(dat$SIDEA_ANY, na.rm = TRUE),
      x_sd = sd(dat$SIDEA_ANY, na.rm = TRUE),
      x_min = min(dat$SIDEA_ANY, na.rm = TRUE),
      x_max = max(dat$SIDEA_ANY, na.rm = TRUE),
      
      YRMO_MIN = min(
        dat$YRMO[dat$ACTION_ANY > 0],
        na.rm = TRUE
      ),
      
      YRMO_MAX = max(
        dat$YRMO[dat$ACTION_ANY > 0],
        na.rm = TRUE
      )
    )
  }),
  fill = TRUE
)

# Cross-national country-year data
data.cy <- as.data.table(
  readRDS("Data/CrossNational/cy_data.RDS")
)

# Original global mean cutoff
discussion_cutoff <- mean(
  data.cy$vdem_v2xcl_disc,
  na.rm = TRUE
)

# Original binary classification
data.cy[
  ,
  vdem_v2xcl_disc_d :=
    as.integer(vdem_v2xcl_disc < discussion_cutoff)
]

# Keep the country-year discussion measure
cy_disc <- unique(
  data.cy[
    ,
    .(ISO, year, vdem_v2xcl_disc, vdem_v2xcl_disc_d)
  ],
  by = c("ISO", "year")
)

# ============================================================
# 7. Function to derive country-level results from predictions
# ============================================================

# Inflection point used in the original Table 1 calculations
curve_turn <- function(y, x) {
  
  idx <- which(
    diff(sign(diff(y))) < 0
  )
  
  if (length(idx) == 0) {
    return(NA_real_)
  }
  
  x[idx[1]]
}

summarize_predictions <- function(predictions) {
  
  pred <- copy(as.data.table(predictions))
  
  setorderv(pred, c("source", "unit", "x"))
  
  pred_summary <- pred[
    ,
    {
      quad_turn <- curve_turn(y_quad, x)
      th_turn <- curve_turn(y_th, x)
      
      alt_threshold <- unique(thres_)
      alt_threshold <- alt_threshold[!is.na(alt_threshold)]
      
      if (length(alt_threshold) == 0) {
        alt_threshold <- NA_real_
      } else {
        alt_threshold <- alt_threshold[1]
      }
      
      .(
        # Monotonicity
        x_quad_mi = as.integer(all(diff(y_quad) > 0)),
        x_th_mi = as.integer(all(diff(y_th) > 0)),
        
        # Other curve shapes
        x_quad_ccv = as.integer(all(diff(diff(y_quad)) < 0)),
        x_quad_cvx = as.integer(all(diff(diff(y_quad)) > 0)),
        x_quad_md = as.integer(all(diff(y_quad) < 0)),
        
        x_th_ccv = as.integer(all(diff(diff(y_th)) < 0)),
        x_th_cvx = as.integer(all(diff(diff(y_th)) > 0)),
        x_th_md = as.integer(all(diff(y_th) < 0)),
        
        # Natural-scale thresholds
        x_quad = quad_turn,
        x_th = th_turn,
        
        # Alternative threshold from the country-level SSR search
        x_th_ssr = alt_threshold
      )
    },
    by = .(source, unit)
  ]
  
  # Attach the original event-file metadata
  result <- merge(
    pred_summary,
    file_meta,
    by = c("source", "unit"),
    all = FALSE
  )
  
  # Original Table 1 timing:
  # use the year immediately before the first action year.
  result[
    ,
    year_t1 := round(as.numeric(YRMO_MIN) / 100, 1) - 1
  ]
  
  # Standardized and min-max threshold measures
  result[
    ,
    x_quad_std := (x_quad - x_mean) / x_sd
  ]
  
  result[
    ,
    x_th_std := (x_th - x_mean) / x_sd
  ]
  
  result[
    ,
    x_quad_mm := (x_quad - x_min) / (x_max - x_min)
  ]
  
  result[
    ,
    x_th_mm := (x_th - x_min) / (x_max - x_min)
  ]
  
  result[
    ,
    x_th_ssr := (x_th_ssr - x_mean) / x_sd
  ]
  
  # Threshold above maximum observed government violence
  result[
    ,
    x_quad_over := as.integer(x_quad > x_max)
  ]
  
  result[
    ,
    x_th_over := as.integer(x_th > x_max)
  ]
  
  # Merge with the original country-year discussion measure
  result <- merge(
    result,
    cy_disc,
    by.x = c("unit", "year_t1"),
    by.y = c("ISO", "year"),
    all = FALSE
  )
  
  result
}

# ============================================================
# 8. Create original and extended analysis datasets
# ============================================================

analysis_original <- summarize_predictions(
  predz_original
)

analysis_extended <- summarize_predictions(
  predz_extended
)

# Save both datasets
saveRDS(
  analysis_original,
  file.path(ext_intermediate, "analysis_original.RDS")
)

saveRDS(
  analysis_extended,
  file.path(ext_intermediate, "analysis_extended.RDS")
)

# Check the final group counts
cat("\nOriginal sample group counts:\n")

print(
  analysis_original[
    ,
    .(
      countries = uniqueN(unit),
      source_country_rows = .N
    ),
    by = vdem_v2xcl_disc_d
  ]
)

cat("\nExtended sample group counts:\n")

print(
  analysis_extended[
    ,
    .(
      countries = uniqueN(unit),
      source_country_rows = .N
    ),
    by = vdem_v2xcl_disc_d
  ]
)

# Source-specific group counts
print(
  analysis_extended[
    ,
    .(
      countries = uniqueN(unit),
      rows = .N
    ),
    by = .(source, vdem_v2xcl_disc_d)
  ]
)


# ============================================================
# 9. Calculate the free-discussion panel
# ============================================================

# Group coding:
# 0 = higher freedom of discussion
# 1 = lower freedom of discussion

# Upper panel: proportion with monotonically increasing DRF
upper_vars <- c(
  "x_quad_mi",
  "x_th_mi"
)

# Lower panel: threshold estimates and transformations
lower_vars <- c(
  "x_quad_over",
  "x_th_over",
  "x_quad_std",
  "x_th_std",
  "x_quad_mm",
  "x_th_mm",
  "x_quad_ccv",
  "x_quad_cvx",
  "x_quad_mi",
  "x_quad_md",
  "x_th_ccv",
  "x_th_cvx",
  "x_th_mi",
  "x_th_md",
  "x_th_ssr",
  "x_quad",
  "x_th"
)

# ------------------------------------------------------------
# Helper for the Kolmogorov-Smirnov test
# ------------------------------------------------------------

get_ks <- function(fd, nfd) {

  fd <- fd[!is.na(fd)]
  nfd <- nfd[!is.na(nfd)]

  if (length(fd) == 0 || length(nfd) == 0) {
    return(
      list(
        statistic = NA_real_,
        p_value = NA_real_
      )
    )
  }

  test <- tryCatch(
    suppressWarnings(
      ks.test(
        fd,
        nfd,
        exact = TRUE,
        alternative = "less"
      )
    ),
    error = function(e) NULL
  )

  if (is.null(test)) {
    return(
      list(
        statistic = NA_real_,
        p_value = NA_real_
      )
    )
  }

  list(
    statistic = unname(test$statistic),
    p_value = test$p.value
  )
}

# ------------------------------------------------------------
# Calculate results for one sample
# ------------------------------------------------------------

calculate_free_discussion_panel <- function(dat, sample_name) {

  dat <- copy(dat)

  # Add combined results alongside source-specific results
  combined <- copy(dat)
  combined[, source := "Combined"]

  dat <- rbindlist(
    list(dat, combined),
    fill = TRUE
  )

  dat[, sample := sample_name]

  sources <- unique(dat$source)

  # ----------------------------------------------------------
  # Upper part: monotonicity proportions
  # ----------------------------------------------------------

  upper_results <- rbindlist(
    lapply(sources, function(src) {

      source_data <- dat[source == src]

      rbindlist(
        lapply(upper_vars, function(v) {

          fd <- source_data[
            vdem_v2xcl_disc_d == 0,
            get(v)
          ]

          nfd <- source_data[
            vdem_v2xcl_disc_d == 1,
            get(v)
          ]

          fd <- fd[!is.na(fd)]
          nfd <- nfd[!is.na(nfd)]

          ks <- get_ks(fd, nfd)

          data.table(
            sample = sample_name,
            source = src,
            model = v,

            n_fd = length(fd),
            n_nfd = length(nfd),

            pi_fd = if (length(fd) > 0) mean(fd) else NA_real_,
            pi_nfd = if (length(nfd) > 0) mean(nfd) else NA_real_,

            difference =
              if (length(fd) > 0 && length(nfd) > 0) {
                mean(fd) - mean(nfd)
              } else {
                NA_real_
              },

            ks_statistic = ks$statistic,
            ks_p_value = ks$p_value
          )
        })
      )
    }),
    fill = TRUE
  )

  # ----------------------------------------------------------
  # Lower part: median threshold estimates
  # ----------------------------------------------------------

  lower_results <- rbindlist(
    lapply(sources, function(src) {

      source_data <- dat[source == src]

      rbindlist(
        lapply(lower_vars, function(v) {

          fd <- source_data[
            vdem_v2xcl_disc_d == 0,
            get(v)
          ]

          nfd <- source_data[
            vdem_v2xcl_disc_d == 1,
            get(v)
          ]

          fd <- fd[!is.na(fd)]
          nfd <- nfd[!is.na(nfd)]

          ks <- get_ks(fd, nfd)

          median_fd <- if (length(fd) > 0) {
            median(fd)
          } else {
            NA_real_
          }

          median_nfd <- if (length(nfd) > 0) {
            median(nfd)
          } else {
            NA_real_
          }

          data.table(
            sample = sample_name,
            source = src,
            measure = v,

            n_fd = length(fd),
            n_nfd = length(nfd),

            median_fd = median_fd,
            median_nfd = median_nfd,

            difference = median_fd - median_nfd,

            ks_statistic = ks$statistic,
            ks_p_value = ks$p_value
          )
        })
      )
    }),
    fill = TRUE
  )

  list(
    upper = upper_results,
    lower = lower_results
  )
}

# ------------------------------------------------------------
# Calculate original and extended results
# ------------------------------------------------------------

results_original <- calculate_free_discussion_panel(
  analysis_original,
  "Original"
)

results_extended <- calculate_free_discussion_panel(
  analysis_extended,
  "Extended"
)

# ------------------------------------------------------------
# Compare original and extended results
# ------------------------------------------------------------

upper_comparison <- merge(
  results_original$upper,
  results_extended$upper,
  by = c("source", "model"),
  suffixes = c("_original", "_extended")
)

lower_comparison <- merge(
  results_original$lower,
  results_extended$lower,
  by = c("source", "measure"),
  suffixes = c("_original", "_extended")
)

# Changes in the upper panel
upper_comparison[
  ,
  change_pi_fd :=
    pi_fd_extended - pi_fd_original
]

upper_comparison[
  ,
  change_pi_nfd :=
    pi_nfd_extended - pi_nfd_original
]

# Changes in the lower panel
lower_comparison[
  ,
  change_median_fd :=
    median_fd_extended - median_fd_original
]

lower_comparison[
  ,
  change_median_nfd :=
    median_nfd_extended - median_nfd_original
]

# ------------------------------------------------------------
# Save final outputs
# ------------------------------------------------------------

write.csv(
  results_original$upper,
  file.path(ext_dir, "original_free_discussion_upper.csv"),
  row.names = FALSE
)

write.csv(
  results_original$lower,
  file.path(ext_dir, "original_free_discussion_lower.csv"),
  row.names = FALSE
)

write.csv(
  results_extended$upper,
  file.path(ext_dir, "extended_free_discussion_upper.csv"),
  row.names = FALSE
)

write.csv(
  results_extended$lower,
  file.path(ext_dir, "extended_free_discussion_lower.csv"),
  row.names = FALSE
)

write.csv(
  upper_comparison,
  file.path(ext_dir, "comparison_upper_panel.csv"),
  row.names = FALSE
)

write.csv(
  lower_comparison,
  file.path(ext_dir, "comparison_lower_panel.csv"),
  row.names = FALSE
)

saveRDS(
  list(
    original = results_original,
    extended = results_extended,
    upper_comparison = upper_comparison,
    lower_comparison = lower_comparison
  ),
  file.path(ext_dir, "final_free_discussion_results.RDS")
)

# Display final results
cat("\n====================================\n")
cat("ORIGINAL UPPER PANEL\n")
cat("====================================\n")
print(results_original$upper)

cat("\n====================================\n")
cat("EXTENDED UPPER PANEL\n")
cat("====================================\n")
print(results_extended$upper)

cat("\n====================================\n")
cat("ORIGINAL LOWER PANEL\n")
cat("====================================\n")
print(results_original$lower)

cat("\n====================================\n")
cat("EXTENDED LOWER PANEL\n")
cat("====================================\n")
print(results_extended$lower)

cat("\n====================================\n")
cat("UPPER PANEL COMPARISON\n")
cat("====================================\n")
print(upper_comparison)

cat("\n====================================\n")
cat("LOWER PANEL COMPARISON\n")
cat("====================================\n")
print(lower_comparison)

cat("\nAll extension results saved in:", ext_dir, "\n")

##double check
extra_acled <- c(
  "AZE", "ERI", "MOZ", "SAU"
)

extra_ged <- c(
  "AZE", "GEO", "GTM", "HRV",
  "MOZ", "PNG", "TJK", "VEN"
)

coverage_check <- rbindlist(list(
  
  data.table(
    source = "ACLED",
    ISO = extra_acled,
    included = extra_acled %in% predz_acled$unit
  ),
  
  data.table(
    source = "GED",
    ISO = extra_ged,
    included = extra_ged %in% predz_ged$unit
  )
  
))

print(coverage_check)
print(prepare_source_data)

names(event_file_info)

head(event_file_info)

event_file_info[, .N, by = source]

file_inventory_check <- rbindlist(
  lapply(seq_len(nrow(event_file_info)), function(i) {
    
    data.table(
      source = event_file_info$source[i],
      ISO = get_file_info(
        event_file_info$file[i]
      )$unit,
      file = event_file_info$file[i]
    )
    
  })
)

file_inventory_check[
  (source == "ACLED" & ISO %in% extra_acled) |
    (source == "GED" & ISO %in% extra_ged)
]

additional_check <- file_inventory_check[
  (source == "ACLED" & ISO %in% extra_acled) |
    (source == "GED" & ISO %in% extra_ged)
]

additional_eligibility <- rbindlist(
  lapply(seq_len(nrow(additional_check)), function(i) {
    
    dat <- as.data.table(
      readRDS(additional_check$file[i])
    )
    
    dat[, (time_ix) := as.numeric(get(time_ix))]
    
    setorderv(dat, c(space_ix, time_ix))
    
    dat[, Y := SIDEB_ANY]
    
    dat[, TREAT := shift(
      SIDEA_ANY,
      1,
      type = "lag"
    ), by = space_ix]
    
    data.table(
      source = additional_check$source[i],
      ISO = additional_check$ISO[i],
      observations = nrow(dat),
      unique_raw_treatment = uniqueN(
        dat$SIDEA_ANY, na.rm = TRUE
      ),
      unique_lagged_treatment = uniqueN(
        dat$TREAT, na.rm = TRUE
      ),
      unique_outcome = uniqueN(
        dat$Y, na.rm = TRUE
      ),
      nonmissing_treatment = sum(!is.na(dat$TREAT)),
      nonmissing_outcome = sum(!is.na(dat$Y))
    )
    
  })
)

additional_eligibility[
  ,
  eligible := unique_lagged_treatment >= 10 &
    unique_outcome >= 10
]

print(additional_eligibility)

fwrite(
  additional_eligibility,
  file.path(
    ext_intermediate,
    "additional_country_eligibility.csv"
  )
)
