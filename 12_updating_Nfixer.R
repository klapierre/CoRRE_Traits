################################################################################
##  12_updating_Nfixer.R: Fixing N-fixer column.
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
                                             "?key=", myEDIAccessKey)) %>% 
  mutate(family=ifelse(species=='Syncolostemon elliottii', 'Lamiaceae', family))

speciesList <- correTraitsCategorical %>% 
  select(family, species) %>% 
  unique()


##### Import databases #####

Werner <- read.csv("Werner_Nfix.csv") %>% 
  rename(species=scientific_name,
         fixer=Data_fixing,
         genus=Genus) %>% 
  select(species, Legume, fixer, genus) %>% 
  unique() %>% 
  mutate(fixer2=ifelse(Legume=='Yes' & fixer=='Yes', 'rhizobial',
                ifelse(Legume=='No' & fixer=='Yes', 'actinorhizal', 'none'))) %>%
  select(-Legume, -fixer) %>% 
  rename(fixer=fixer2) %>% 
  mutate(source='Werner')

GRIN <- read.csv("GRIN_nodulation_reports.csv") %>% 
  mutate(species=paste(Genus, Species, sep=' ')) %>% 
  mutate(fixer2=ifelse(fixer==1, 'rhizobial', 'none'),
         fixer3=ifelse(species %in% c('Carpolobia versicolor', 'Fagonia cretica') | 
                       str_detect(species, 'Tetraena') |
                       str_detect(species, 'Tribulus') |
                       str_detect(species, 'Zygophyllum'), 'none', fixer2)) %>%  #correcting some inconsistencies
  select(species, fixer3, Genus) %>% 
  rename(genus=Genus,
         fixer=fixer3) %>% 
  filter(!(species %in% Werner$species))%>% 
  mutate(source='GRIN')

fixerData <- rbind(Werner, GRIN) %>% 
  separate(species, into=c('genus', 'Species'), remove=F) %>% 
  select(-Species) %>% 
  group_by(genus) %>% 
  mutate(fixer_prop = sum(fixer!='none', na.rm=T)/n()) %>% #gives proportion of genera that are known fixers from within database
  ungroup()

genusCutoff <- fixerData %>% 
  select(genus, fixer, fixer_prop) %>% 
  unique() %>% 
  mutate(fixer_genus=ifelse(fixer_prop<0.6, 'none', fixer)) %>%
  filter((fixer_genus %in% c("rhizobial", "actinorhizal") & fixer_prop > 0.6) |
         (fixer_genus == "none" & fixer_prop < 0.6)) %>% 
  select(genus, fixer_genus) %>% 
  unique()


##### Merge back to full CoRRE Trait Dataset #####

correFixers <- correTraitsCategorical %>% 
  filter(trait=='n_fixation_type') %>% 
  mutate(genus = str_extract(species, "^[^_\\s]+")) %>%
  select(family, species, genus) %>% 
  left_join(fixerData) %>% 
  left_join(genusCutoff, by = "genus", na_matches = "never") %>%
  mutate(fixer = coalesce(fixer, fixer_genus)) %>%
  select(-fixer_genus, -genus) %>% 
  mutate(fixer2=ifelse(is.na(fixer) & family=='Fabaceae', 'unknown',
                ifelse(is.na(fixer) & family!='Fabaceae', 'none', fixer))) %>% 
  mutate(trait='n_fixation_type',
         error_risk_overall=NA) %>% 
  rename(trait_value=fixer2) %>% 
  mutate(source2=ifelse(is.na(source) & !is.na(fixer), 'Werner', source)) %>% 
  select(-source) %>% 
  rename(source=source2) %>% 
  select(family, species, trait, trait_value, source, error_risk_overall)
  
revisedCorreTraitsCategorical <- correTraitsCategorical %>% 
  filter(trait!='n_fixation_type') %>% 
  rbind(correFixers) %>% 
  arrange(family, species, trait) %>% 
  unique()

# write.csv(revisedCorreTraitsCategorical, 'CoRRE_categoricalTraitData_Dec2026.csv', row.names=F)
