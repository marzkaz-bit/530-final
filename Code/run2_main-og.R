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
install.packages("remotes")
remotes::install_github("xmarquez/vdem")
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

##############################################################################
## Figure 6: Country-specific dose-response functions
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

## Data list
filez <- list.files("Data/EventData",recursive=TRUE) %>% .[!grepl("_yz",.)] 

# Choose geographic units (change to g0 = 2 for PRIOGRID)
g0 <- 1
a0 <- 2; space.agg[a0]
if(grepl("PRIO",geosetz[g0])){a0 <- 5; space.agg[a0]}
t0 <- 2; time.agg[t0]

# Loop over data sources
s0 <- 1
for(s0 in seq_along(srzz)){print(srzz[s0])
  time1 <- Sys.time()
  
  # Subset
  filez.sub <- filez[grepl(paste0(geosetz[g0],geosetyrz[g0]),filez)&grepl(srzz[s0],filez)&grepl(space.agg[a0]%>%toupper(),filez)&grepl(time.agg[t0]%>%toupper(),filez)]
  
  f0 <- 2
  
  # Merge datasets
  data0 <- parallel::mclapply(seq_along(filez.sub),function(f0){
    print(paste0("Combining xSub files ",f0,"/",length(filez.sub)))
    # Load
    geoset <- geosetz[g0]
    geoset_yr <- geosetyrz[g0]
    srz <- srzz[s0]
    cnt <- filez.sub[f0]%>%stringr::str_split("_")%>%sapply("[",3)
    # xSub
    dat <- paste0("Data/EventData/",filez.sub[f0]) %>% readRDS() %>% todt() %>% .[,eval(time.ix[t0]):=as.numeric(get(time.ix[t0]))] %>% .[,YEAR := get(time.ix[t0])%>%(function(x){floor(x/100)})] %>% .[,MONTH := get(time.ix[t0])%>%(function(x){ceiling(100*(x/100-floor(x/100)))})]
    # Merge
    indata <- dat %>% 
      .[order(get(space.ix[a0]),get(time.ix[t0]))] %>% 
      .[,Y :=SIDEB_ANY] %>% 
      .[,c("TREAT","TREAT_IND","TREAT_SEL","X_YLAG") := data.table::shift(.SD, 1, type="lag"),.SDcols=c("SIDEA_ANY","SIDEA_IND","SIDEA_DIR","Y"),by=get(space.ix[a0])] %>%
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
      .[,ISO := cnt] %>% 
      .[,TREAT_IND_bc := forecast::BoxCox(TREAT_IND, forecast::BoxCox.lambda(TREAT_IND)) %>% scale()] %>%
      .[,TREAT_IND_bc_ := forecast::BoxCox(TREAT_IND, forecast::BoxCox.lambda(TREAT_IND))] %>%
      .[,TREAT_IND_log := log(TREAT_IND+1) %>% scale()] %>%
      .[,TREAT_IND_log_ := log(TREAT_IND+1)] %>% 
      .[,TREAT_SEL_bc := forecast::BoxCox(TREAT_SEL, forecast::BoxCox.lambda(TREAT_SEL)) %>% scale()] %>%
      .[,TREAT_SEL_bc_ := forecast::BoxCox(TREAT_SEL, forecast::BoxCox.lambda(TREAT_SEL))] %>%
      .[,TREAT_SEL_log := log(TREAT_SEL+1) %>% scale()] %>%
      .[,TREAT_SEL_log_ := log(TREAT_SEL+1)] 
    indata        
  },mc.cores = parallel::detectCores()-2) %>% .[sapply(., function(x){"data.table"%in%class(x)})] %>% data.table::rbindlist(fill=TRUE)
  
  # Loop over treatments
  treatz <- c("TREAT","TREAT_IND","TREAT_SEL")
  for(tr0 in treatz){print(tr0)
    # Drop countries w/ less variation in treatment
    if(srzz[s0]%in%c("ACLED","GED")){
      X <- data0[!ISO%in%{data0 %>% .[,get(tr0)%>%unique()%>%length(),by=ISO] %>% .[V1<10,ISO]}&!ISO%in%{data0 %>% .[,Y%>%unique()%>%length(),by=ISO] %>% .[V1<10,ISO]},]
    }
    if(srzz[s0]%in%c("PITF")){
      X <- data0[ISO%in%{data0 %>% .[,get(tr0)%>%unique()%>%length(),by=ISO] %>% .[V1>3,ISO]}&ISO%in%{data0 %>% .[,Y%>%unique()%>%length(),by=ISO] %>% .[V1>2,ISO]},]
    }
    if(srzz[s0]%in%c("SCAD")){
      X <- data0[ISO%in%{data0 %>% .[,get(tr0)%>%unique()%>%length(),by=ISO] %>% .[V1>5,ISO]}&ISO%in%{data0 %>% .[,Y%>%unique()%>%length(),by=ISO] %>% .[V1>2,ISO]},]
    }
    X %>% .[!is.na(get(tr0))] %>% .[,lapply(.SD,function(x){x%>%unique()%>%length()}),.SDcols=c("Y",tr0),by=ISO]%>%as.data.frame()
    
    # Country-specific threshold
    form.thres <- paste0("Y_log_ ~ 1  + I_THRES + ",tr0," + X_I | ",space.ix[a0]," + ",time.ix[t0]) %>% as.formula() %>% Formula::as.Formula()
    thres.vec <- X[,seq(min(TREAT,na.rm=T),max(TREAT,na.rm=T),length.out = 100),by=ISO]
    ssr.vec <- parallel::mclapply(1:nrow(thres.vec),function(i){
      print(paste0("Searching for optimal threshold ",i,"/",nrow(thres.vec)))
      thres <- thres.vec[i,V1]
      X_ <- X %>% data.table::copy() %>% .[ISO%in%thres.vec[i,ISO]] %>% .[,I_THRES := 1*(get(tr0)>thres)] %>% .[,X_I := I_THRES*get(tr0)]
      mod.th.uw_ <- lfe::felm(form.thres,data=X_); summary(mod.th.uw_)
      data.table::data.table(iso=thres.vec[i,ISO],thres=thres,ssr_uw=sum(mod.th.uw_$residuals^2), sf_uw=(coefficients(mod.th.uw_)%>%.[c(tr0,"X_I")] %>% (function(x){c(x[1],x[1]+x[2])}) %>% sign() %>% sum(na.rm=TRUE))==0)
    },mc.preschedule = FALSE, mc.set.seed = TRUE,mc.silent = FALSE, mc.cores = parallel::detectCores()-2) %>% data.table::rbindlist()
    # Apply threshold
    thres_uw <- ssr.vec %>% .[,.(thres[ssr_uw==min(ssr_uw)],min(ssr_uw)),by=iso] %>% .[,max(V1),by=iso]
    X %>% .[,thres_ := ISO %>% match(thres_uw[,iso]) %>% thres_uw[.,V1]] %>% .[,I_THRES := 1*(get(tr0)>thres_)] %>% .[,X_I := I_THRES*get(tr0)] %>% .[,TREAT2 := get(tr0)^2]
    
    # Quadratic model
    form.xre <- paste0("+ (1 + ",tr0," + TREAT2 |ISO) + (1|YEAR) + (1|MONTH)")
    mod.re_quad <- lme4::lmer(as.formula(paste("Y_log_ ~ 1 ",form.xre)), data = X, control = lme4::lmerControl(optimizer ='optimx', optCtrl=list(method='nlminb')), REML = FALSE); summary(mod.re_quad)   
    with(mod.re_quad@optinfo$derivs,solve(Hessian,gradient))%>%abs()%>%max()
    
    # Threshold model
    form.xre <- paste0("+ (1 + ",tr0," + I_THRES + X_I |ISO) + (1|YEAR) + (1|MONTH)")
    mod.re_th <- lme4::lmer(as.formula(paste("Y_log_ ~ 1 + ",form.xre)), data = X, control = lme4::lmerControl(optimizer ='optimx', optCtrl=list(method='nlminb')), REML = FALSE); summary(mod.re_th)
    with(mod.re_th@optinfo$derivs,solve(Hessian,gradient))%>%abs()%>%max()
    
    # Predictions
    predz_quad <- predman_re(mod=mod.re_quad,X=X,re="ISO",varx=tr0,condz=list(TREAT2=paste0(tr0,"^2")))
    predz_th <- predman_re(mod=mod.re_th,X=X,re="ISO",varx=tr0,condz=list(thres_ = "thres_uw[iso==row.names(re.beta)[j],V1]",I_THRES = paste0("1*(",tr0,">thres_)"),X_I =paste0("I_THRES*",tr0),thres_="NULL")) %>% .[,thres_ := unit %>% match(thres_uw[,iso]) %>% thres_uw[.,V1]]
    
    # Export 
    predz_out <- predz_quad %>% data.table::copy() %>% data.table::setnames("y","y_quad") %>% merge(predz_th %>% data.table::copy() %>% data.table::setnames("y","y_th"), by=c("unit","x")) %>% .[,treatment := tr0] %>% dplyr::select(treatment,dplyr::everything())
    saveRDS(predz_out,file=paste0(out_dir,"Intermediate_Objects/predz_",srzz[s0],"_",space.agg[a0],"_",time.agg[t0],"_",tr0,".RDS"))
    
    # Stats
    re <- "ISO"
    mod_stats <- data.table::data.table(
      source = srzz[s0],
      treatment = tr0,
      pudu_quad = paste0(round(mean(coef(mod.re_quad)[[re]][,tr0]>0&coef(mod.re_quad)[[re]][,"TREAT2"]<0),2)*100,"%"),
      ppos_quad = paste0(round(mean(coef(mod.re_quad)[[re]][,tr0]>0&coef(mod.re_quad)[[re]][,"TREAT2"]>0),2)*100,"%"),
      pneg_quad = paste0(round(mean(coef(mod.re_quad)[[re]][,tr0]<0&coef(mod.re_quad)[[re]][,"TREAT2"]<0),2)*100,"%"),
      poth_quad = paste0(round(mean(coef(mod.re_quad)[[re]][,tr0]<0&coef(mod.re_quad)[[re]][,"TREAT2"]>0),2)*100,"%"),
      gradient_quad = with(mod.re_quad@optinfo$derivs,solve(Hessian,gradient))%>%abs()%>%max(),
      aic_quad = stats::AIC(mod.re_quad),
      reml_quad = lme4::REMLcrit(mod.re_quad),
      ll_quad = stats::logLik(mod.re_quad)%>%as.numeric(),
      df_quad = stats::logLik(mod.re_quad)%>%capture.output()%>%stringr::str_split("df\\=|\\)")%>%sapply("[",2)%>%as.numeric(),
      n_quad = stats::nobs(mod.re_quad),
      n_iso_quad = as.numeric(ngrps(mod.re_quad)[1]),
      n_yr_quad = as.numeric(ngrps(mod.re_quad)[2]),
      pudu_th = paste0(round(mean(coef(mod.re_th)[[re]][,tr0]>0&(coef(mod.re_th)[[re]][,"X_I"])<0),2)*100,"%"),
      ppos_th = paste0(round(mean(coef(mod.re_th)[[re]][,tr0]>0&(coef(mod.re_th)[[re]][,"X_I"])>0),2)*100,"%"),
      pneg_th = paste0(round(mean(coef(mod.re_th)[[re]][,tr0]<0&(coef(mod.re_th)[[re]][,"X_I"])<0),2)*100,"%"),
      poth_th = paste0(round(mean(coef(mod.re_th)[[re]][,tr0]<0&(coef(mod.re_th)[[re]][,"X_I"])>0),2)*100,"%"),
      drop_th = predz_th[,{y[which(x<thres_)%>%dplyr::last()]-y[which(x>thres_)%>%dplyr::first()]}>0,by=unit] %>% .[,paste0(round(mean(V1,na.rm=TRUE),2)*100,"%")],
      rise_th = predz_th[,{y[which(x<thres_)%>%dplyr::last()]-y[which(x>thres_)%>%dplyr::first()]}<0,by=unit] %>% .[,paste0(round(mean(V1,na.rm=TRUE),2)*100,"%")],
      gradient_th = with(mod.re_th@optinfo$derivs,solve(Hessian,gradient))%>%abs()%>%max(),
      aic_th = stats::AIC(mod.re_th),
      reml_th = lme4::REMLcrit(mod.re_th),
      ll_th = stats::logLik(mod.re_th)%>%as.numeric(),
      df_th = stats::logLik(mod.re_th)%>%capture.output()%>%stringr::str_split("df\\=|\\)")%>%sapply("[",2)%>%as.numeric(),
      n_th = stats::nobs(mod.re_th),
      n_iso_th = as.numeric(ngrps(mod.re_th)[1]),
      n_yr_th = as.numeric(ngrps(mod.re_th)[2])
    )
    mod_stats
    saveRDS(mod_stats,file=paste0(out_dir,"Intermediate_Objects/stats_",srzz[s0],"_",space.agg[a0],"_",time.agg[t0],"_",tr0,".RDS"))
    
    # Close tr0 loop
  }
  
  # Close s0 loop
} 




##################################
# Figure 6
##################################

# Set parameters
g0 <- 1; geosetz[g0]
a0 <- 2; space.agg[a0]
t0 <- 2; time.agg[t0]
s0 <- 2; srzz[s0]
if(grepl("PRIO",geosetz[g0])){a0 <- 5; space.agg[a0]}

# Loop over sources
for(s0 in seq_along(srzz)){print(srzz[s0])
  
  # Load predictions
  predz_out <- paste0(out_dir,"Intermediate_Objects/predz_",srzz[s0],"_",space.agg[a0],"_",time.agg[t0],"_TREAT.RDS") %>% readRDS()
  predz_quad <- predz_out %>% data.table::copy() %>% .[,y:=y_quad]
  predz_th <- predz_out %>% data.table::copy() %>% .[,y:=y_th]
  
  # Labels
  xlab <- "Government violence"
  ylab <- "Rebel violence (t+1)"
  
  ###
  # Quad model
  ###
  predz <- predz_quad[x<101]
  if(srzz[s0]=="PITF"){predz <- predz_quad[x<11]}
  if(srzz[s0]=="SCAD"){predz <- predz_quad[x<51]}
  xlimz <- c(0,predz[,max(x)])
  ylimz <- c(0,min(30,quantile(exp(predz[,y])-1,1)))
  if(srzz[s0]=="PITF"){ylimz <- c(0,min(2.5,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="SCAD"){ylimz <- c(0,min(11,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="GED"){ylimz <- c(0,min(15,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="ACLED"){ylimz <- c(0,min(110,quantile(exp(predz[,y])-1,1)))}
  png(paste0(out_dir,"fig6_xsub_",srzz[s0],"_",space.agg[a0],"_",time.agg[t0],"_quad.png"),width=4.4,height=4.4*.618,units="in",res=300)
  par(mar=c(4,4.1,.5,.5))
  plot(x=0,y=0,col=NA,xlim=xlimz,ylim=ylimz,bty="n",ylab=ylab,xlab=xlab,cex.lab=1.4,xaxt="n",yaxt="n")
  for(j in unique(predz[,unit])){
    lines(x=predz[unit==j,x],y=predz[unit==j,exp(y)-1],col=rgb(0,0,0,.5))
  }
  polygon(x=c(-2*xlimz[2],xlimz[2]*2,xlimz[2]*2,-2*xlimz[2]),y=c(0,0,-100,-100),border=NA,col="white")
  rug(jitter(model.frame(mod.re_quad)[,tr0]),col=rgb(0,0,0,.3))
  axis(1)
  axis(2,las=1)
  dev.off()
  
  ###
  # Threshold
  ###
  predz <- predz_th[x<101]
  if(srzz[s0]=="PITF"){predz <- predz_th[x<11]}
  if(srzz[s0]=="SCAD"){predz <- predz_th[x<51]}
  xlimz <- c(0,predz[,max(x)])
  ylimz <- c(0,min(30,quantile(exp(predz[,y])-1,1)))
  if(srzz[s0]=="PITF"){ylimz <- c(0,min(2.5,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="SCAD"){ylimz <- c(0,min(17,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="GED"){ylimz <- c(0,min(25,quantile(exp(predz[,y])-1,1)))}
  if(srzz[s0]=="ACLED"){ylimz <- c(0,min(110,quantile(exp(predz[,y])-1,1)))}
  png(paste0(out_dir,"fig6_xsub_",srzz[s0],"_",space.agg[a0],"_",time.agg[t0],"_th.png"),width=4.4,height=4.4*.618,units="in",res=300)
  par(mar=c(4,4.1,.5,.5))
  plot(x=0,y=0,col=NA,xlim=xlimz,ylim=ylimz,bty="n",ylab=ylab,xlab=xlab,cex.lab=1.4,xaxt="n",yaxt="n")
  for(j in unique(predz[,unit])){
    segments(x0=predz[which(unit==j&x<thres_)%>%dplyr::last(),x],y0=predz[which(unit==j&x<thres_)%>%dplyr::last(),exp(y)-1],x1=predz[which(unit==j&x>thres_)%>%dplyr::first(),x],y1=predz[which(unit==j&x>thres_)%>%dplyr::first(),exp(y)-1],col=rgb(0,0,0,.5), lty=3)
    lines(x=predz[unit==j&x<thres_,x],y=predz[unit==j&x<thres_,exp(y)-1],col=rgb(0,0,0,.5))
    lines(x=predz[unit==j&x>thres_,x],y=predz[unit==j&x>thres_,exp(y)-1],col=rgb(0,0,0,.5))
  }
  polygon(x=c(-2*xlimz[2],xlimz[2]*2,xlimz[2]*2,-2*xlimz[2]),y=c(0,0,-100,-100),border=NA,col="white")
  rug(jitter(model.frame(mod.re_th)[,tr0]),col=rgb(0,0,0,.3))
  axis(1)
  axis(2,las=1)
  dev.off()
  
  # Close s0 loop
}


##################################
# Stats cited in Figure 6
##################################

stats_meta <- lapply(list.files(paste0(out_dir,"Intermediate_Objects/"),pattern="adm1_month_TREAT\\.RDS",full.names=TRUE)%>%grep("stats_",.,value=TRUE),readRDS)%>%data.table::rbindlist()
stats_meta_sel <- lapply(list.files(paste0(out_dir,"Intermediate_Objects/"),pattern="adm1_month_TREAT_SEL\\.RDS",full.names=TRUE)%>%grep("stats_",.,value=TRUE),readRDS)%>%data.table::rbindlist()
stats_meta_ind <- lapply(list.files(paste0(out_dir,"Intermediate_Objects/"),pattern="adm1_month_TREAT_IND\\.RDS",full.names=TRUE)%>%grep("stats_",.,value=TRUE),readRDS)%>%data.table::rbindlist()
stats_meta %>% .[,.(source,paste0("N = ",format(n_quad,big.mark=","),", ",n_iso_quad," countries, ",n_yr_quad," years"),paste0(pudu_quad%>%gsub("\\%","\\\\%",.)," $\\wedge$-shaped, AIC = ",round(aic_quad)),paste0(pudu_th%>%gsub("\\%","\\\\%",.)," $\\wedge$-shaped, AIC = ",round(aic_th)))] %>% data.table::setnames(c("Source","N","Polynomial regression","Threshold regression")) %>%xtable::xtable(caption=paste0("Summary statistics for meta-analyses."),label=paste0("tab:meta_detail"))%>%xtable::print.xtable(booktabs=TRUE,hline.after=c(-1,0,nrow(.)),include.rownames=FALSE,table.placement = "H",file=paste0(out_dir,"fig6_meta_stats.tex"),size="footnotesize",sanitize.text.function = identity)

## extension

library(xSub)
