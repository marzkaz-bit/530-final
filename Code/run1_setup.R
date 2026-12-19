##############################################################################
##############################################################################
##############################################################################
##############################################################################
## Code to install R packages and dependencies used by:
## Zhukov, "Repression Works (just not in moderation)"
## Comparative Political Studies (conditionally accepted 11/2022)
##############################################################################
##############################################################################
##############################################################################
##############################################################################

# Print upon starting
print("**** Starting run1_setup.R ****")

## Detach non-essential packages
detachAllPackages <- function() {
  basic.packages <- c("package:stats","package:graphics","package:grDevices","package:utils","package:datasets","package:methods","package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:",search()))==1,TRUE,FALSE)]
  package.list <- setdiff(package.list,basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package, character.only=TRUE)
}
detachAllPackages()
rm(detachAllPackages)

## Install and load packages
list.of.packages <- c("data.table","dplyr","xtable","Matching","mvtnorm","lme4","parallel","countrycode","survival","boot","sf","xSub","CBPS")
# list.of.packages <- c("mgcv","xtable","Matching","MatchIt","stargazer","mvtnorm","maptools","rgeos","raster","lme4","PBSmapping","classInt","parallel","MASS","pdR","countrycode","survival","lme4","boot","xtable","sp","MAd","xSub","dplyr","CBPS","moments","forecast","causaldrf","psych")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]; if(length(new.packages)){install.packages(new.packages,dependencies=TRUE)}
loaded.packages <- lapply(list.of.packages, require, character.only = TRUE)
rm(list.of.packages,new.packages,loaded.packages)

# Turn off s2 processing
suppressMessages({
  sf::sf_use_s2(FALSE)
})

# Print upon finishing
print("**** Finished run1_setup.R ****")

