################################################################################
##  11_updating_Nfixer.R: Fixing N-fixer column.
##
##  Authors: Kimberly Komatsu
##  Date created: December 18, 2026
################################################################################

#### Set up working space ####

# rm(list=ls()) clean up workspace
library(readxl)
library(WorldFlora)
library(data.table)
library(PerformanceAnalytics)
library(scales)
library(ggpubr)
library(tidyverse)


#kim's laptop
setwd('C:\\Users\\kjkomatsu\\OneDrive - UNCG\\manuscripts\\1_first author\\2024_corre traits_Nature Scientific Data\\with BIEN and TIPleaf\\trait data for EDI\\v4')

##### CoRRE Traits v3 from EDI #####

myEDIAccessKey="PASTE-KEY-HERE"

correTraitsCategorical <- read.csv(paste0('https://pasta.lternet.edu/package/data/eml/edi/1533/3/5ebbc389897a6a65dd0865094a8d0ffd',
                                             "?key=", myEDIAccessKey))

speciesList <- correTraitsCategorical %>% 
  select(family, species) %>% 
  unique()

GRIN <- read.csv("GRIN_nodulation_reports.csv") %>% 
  mutate(species=paste(Genus, Species, sep=' '))

#making the conspecifics list for the GRIN database
gn<-unique(GRIN$Genus)
conspp<-NULL
for(i in 1:length(gn)){
  print(i)
  pass<-GRIN[GRIN$Genus==gn[i],]
  pass$Conspecs<-(sum(pass$fixer)/nrow(pass))
  conspp<-rbind(conspp,pass)
}
grin<-conspp
#Making the fixer/non-fixer column for GRIN
fixcut <- 0.6
grin$conspp.fixer<-ifelse(grin$Conspecs>=fixcut, 1,0)
grin$fix.lib<-ifelse(grin$fixer+grin$conspp.fixer<1, 0, 1)
grin.lib<-grin[,c("scientific_name", "fix.lib")]

################################################################################
### WERNER ET AL. 2014 DATABASE ####
wern<-read.csv("Werner_Nfix.csv")
wern<-wern[,c(1,3,6,12)]
colnames(wern)<-c("scientific_name","Legume","fixer","genus")
wern<-wern[!duplicated(wern$scientific_name),]
wern$fixer<-ifelse(wern$fixer=="Yes", 1,0)
wern$Legume<-ifelse(wern$Legume=="Yes", 1,0)

################################################################################
### Isolating Lists of N-fixer Species names from each database ###
grn.fix.nms<-as.factor(as.character(unique(grin[grin$fixer==1,]$scientific_name)))
grn.fix.nms.lib<-as.factor(as.character(unique(grin[grin$fixer==1,]$scientific_name)))
wern.fix.nms<-as.factor(as.character(unique(wern[wern$fixer==1,]$scientific_name)))
wern.act.nms<-as.factor(as.character(unique(wern[wern$fixer==1&wern$Legume==0,]$scientific_name)))

################################################################################
### CONCATENATED LIST OF ALL N-FIXING SPECIES (MOST LIBERAL DEFINITION) ###
fix.nms<-sort(unique(c(as.character(grn.fix.nms),as.character(grn.fix.nms.lib), 
                       as.character(wern.fix.nms))))

################################################################################
### Adding N-fixer columns to CoRRE-TRY Database ###
ct_orig$fixer<-ifelse(ct_orig$species_matched%in%fix.nms, yes=1,no=0) #Includes a 1 for all N-fixers from both sources                          
ct_orig$act<-ifelse(ct_orig$species_matched%in%wern.act.nms, yes=1,no=0) #Includes a 1 for actinorhizal N-fixers
ct_orig$grin<-ifelse(ct_orig$species_matched%in%grn.fix.nms, yes=1,no=0) #Includes a 1 for N-fixers from GRIN
ct_orig$wern<-ifelse(ct_orig$species_matched%in%wern.fix.nms, yes=1,no=0) #Includes a 1 for N-fixers from WERNER

write.csv(ct_orig, file="CoRRE_TRY_species_list_N-fixers.csv", row.names=F) #write file to .csv

#find just new species from 2021 update to CoRRE 2.0

new<-read.csv("CoRRE_new spp_2021add.csv")%>%
  select(species_matched)%>%
  mutate(version=2)%>%
  full_join(ct_orig)%>%
  filter(version==2)
write.csv(new, file="CoRRE_TRY_species_list_N-fixers_2021add.csv", row.names=F)


################################################################################
### Simple Summary Stats ###
sum(ct_orig$fixer) #446 total N-fixers in the CoRRE-TRY database
sum(ct_orig$act) #22 actinorhizal N-fixers in the CoRRE-TRY database
sum(ct_orig$grin) #422 of the N-fixers were reported in the GRIN database
sum(ct_orig$wern) #435 of the N-fixers were reported in the WERNER 2014 database

#Species named as fixers in GRIN but not in WERNER 2014
grin.not.wern<-ct_orig[ct_orig$grin==1&ct_orig$wern==0,]

#Species named as fixers in WERNER 2014 but not in GRIN
wern.not.grin<-ct_orig[ct_orig$grin==0&ct_orig$wern==1,]