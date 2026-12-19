
# Date ticker
make_ticker <- function(date_min=15000101,date_max=as.numeric(gsub("-","",as.Date(Sys.Date())))){
  require(dplyr); require(data.table)
  date_max_ <- paste0(substr(date_max,1,4),"-",substr(date_max,5,6),"-",substr(date_max,7,8))
  ticker <- data.table(DATE =  seq(as.Date("1900-01-01"), as.Date(date_max_), by="days") %>% gsub("-","",.)) %>% 
    .[,TID:=1:.N] %>% 
    .[,WID:=rep(1:.N,each=7)[1:.N]] %>% 
    .[,YRMO:=substr(gsub("-","",DATE),1,6)] %>% 
    .[,MID:=as.factor(YRMO) %>% as.numeric()] %>% 
    .[,YEAR:=substr(gsub("-","",DATE),1,4)]
  ticker2 <- data.table(DATE =  seq(as.Date("1500-01-01"), as.Date("1899-12-31"), by="days") %>% gsub("-","",.)) %>% 
    .[,TID:=1-(.N:1)] %>% 
    .[,WID:=1-rev(rep(1:.N,each=7)[1:.N])] %>% 
    .[,YRMO:=substr(gsub("-","",DATE),1,6)] %>% 
    .[,MID:=1-factor(YRMO,levels=rev(unique(YRMO))) %>% as.numeric()] %>% 
    .[,YEAR:=substr(gsub("-","",DATE),1,4)]
  ticker <- data.table::as.data.table(rbind(ticker2,ticker)) %>% .[,lapply(.SD,as.numeric)]
  ticker <- ticker[DATE>=date_min&DATE<=date_max]
  rm(ticker2)
  ticker <- ticker %>% .[,unique(YEAR),by=WID] %>% data.table::setnames("V1","YEAR") %>% .[!duplicated(WID,fromLast=TRUE)] %>% .[, YRWK := match(WID, unique(WID)) + (YEAR*1e3), by=YEAR] %>% .[,YEAR := NULL] %>% merge(ticker,.,by="WID")
  return(ticker)
}


###
# Custom merge function
###
zmerge <- function(xz,yz,byz,yvarz=NULL){
  if(is.null(yvarz)){yvarz <- names(yz)[!names(yz)%in%byz]}
  if(!"data.table"%in%class(xz)){xz <- data.table::as.data.table(xz)}
  if(!"data.table"%in%class(yz)){yz <- data.table::as.data.table(yz)}
  if(length(byz)==1){
    out <- xz %>% .[,eval(yvarz) := get(byz) %>% match(yz[,get(byz)]) %>% yz[.,.SD,.SDcols=yvarz]]
  }
  if(length(byz)>1){
    xz %>% .[,byz := apply(.SD,1,function(x){paste0(x,collapse="_")}),.SDcols=byz]
    yz %>% .[,byz := apply(.SD,1,function(x){paste0(x,collapse="_")}),.SDcols=byz]
    out <- xz %>% .[,eval(yvarz) := byz %>% match(yz[,byz]) %>% yz[.,.SD,.SDcols=yvarz]]
    out %>% .[,byz := NULL]
  }
  return(out)
}


###
# Convert to dr
###
todt <- data.table::as.data.table


###
# Function to cbind list, deleting duplicate column names
###
cbind_dupnames <- function(lst) {
  while(length(lst) > 1) {
    idxlst <- seq(from=1, to=length(lst), by=2)
    lst <- lapply(idxlst, function(i) {
      if(i==length(lst)) { return(lst[[i]]) }
      return(cbind(lst[[i]], lst[[i+1]]) %>% data.table::as.data.table() %>% .[,.SD,.SDcols=unique(names(.))])
    })
  }
  lst[[1]]
}

###
# RE prediction function
###
predman_re <- function(mod,X,varx,re=1,vals=NULL,condz=NULL){
  # Extract coefficients
  re.beta <- coefficients(mod)[[re]]
  # Construct model matrix
  if(length(vals)==0){
    vals <- seq(X[,min(get(varx),na.rm=TRUE)],X[,max(get(varx),na.rm=TRUE)],length.out = 1000)
  }
  vars <- names(re.beta)
  vars. <- vars[!(grepl("as.factor",vars,fixed=T)|grepl("Intercept",vars,fixed=T))]
  n <- length(vals)
  X_ <- X %>% data.table::copy() %>% .[,lapply(.SD,median,na.rm=TRUE),.SDcols=vars.] %>% .[rep(1,n)] %>% .[,eval("(Intercept)") := 1] %>% dplyr::select(dplyr::all_of(vars)) %>% .[,eval(varx) := vals]
  unit.preds <- lapply(1:nrow(re.beta),function(j){
    # Adjust for quadrtic, etc
    if(length(condz)>0){
      for(c0 in 1:length(condz)){
        X_ <- X_ %>% .[,eval(names(condz)[c0]):=eval(parse(text=condz[[c0]]))]
      }
    }
    # Predict
    mu <- as.matrix(re.beta[j,])%*%t(X_) %>% as.numeric()
    data.table::data.table(unit=row.names(re.beta)[j],y=mu,x=X_[,get(varx)])
  }) %>% data.table::rbindlist(fill=TRUE)
  return(unit.preds)
}


###
# Smart round
###
smart_round <- function(x,rnd=2){
  x_ <- x
  x_[abs(round(x,rnd))<(1*10^(0-rnd))] <- signif(x[abs(round(x,rnd))<(1*10^(0-rnd))],1)
  x_[abs(round(x,rnd))>=(1*10^(0-rnd))] <- round(x[abs(round(x,rnd))>=(1*10^(0-rnd))],rnd)
  x_[abs(round(x_,rnd+1))>=(1*10^(0-(rnd+1)))] <- round(x_[abs(round(x_,rnd+1))>=(1*10^(0-(rnd+1)))],rnd+1)
  return(as.character(x_))
}