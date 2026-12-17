#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)
library(suncalc)
source("functions/agi_blocks.R")

### load RSF dat ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_enviro_bathy.rds"))
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_enviro_bathy.rds"))
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_enviro_bathy.rds"))
swo_day_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_enviro_bathy.rds"))

#### calculate AGI blocks ####
alb_rsf_agiB <- agi_blocks(alb_rsf, sp = "alb")
saveRDS(alb_rsf_agiB, here("data/loc_enviro/RSF/alb_agi_blocks.rds"))

blu_rsf_agiB <- agi_blocks(blu_rsf, sp = "blu")
saveRDS(blu_rsf_agiB, here("data/loc_enviro/RSF/blu_agi_blocks.rds"))

mako_rsf_agiB <- agi_blocks(mako_rsf, sp = "mako")
saveRDS(mako_rsf_agiB, here("data/loc_enviro/RSF/mako_agi_blocks.rds"))

swo_day_rsf_agiB <- agi_blocks(swo_day_rsf, sp = "swo_day")
saveRDS(swo_day_rsf_agiB, here("data/loc_enviro/RSF/swo_day_agi_blocks.rds"))

### load SSF dat ####
# 7 day timestep
blu_ssf <- readRDS(here("data/loc_enviro/SSF/blu_enviro_bathy.rds"))

# 10 day timestep
blu_ssf10 <- readRDS(here("data/loc_enviro/SSF/blu_enviro_bathy_10days.rds"))
mako_ssf10 <- readRDS(here("data/loc_enviro/SSF/mako_enviro_bathy_10days.rds"))

#### calculate AGI blocks ####
#7 days
blu_ssf_agiB <- agi_blocks(blu_ssf, sp = "blu")
saveRDS(blu_ssf_agiB, here("data/loc_enviro/SSF/blu_agi_blocks.rds"))

#10 days
blu_ssf_agiB10 <- agi_blocks(blu_ssf10, sp = "blu")
saveRDS(blu_ssf_agiB10, here("data/loc_enviro/SSF/blu_agi_blocks_10days.rds"))

mako_ssf_agiB10 <- agi_blocks(mako_ssf10, sp = "mako")
saveRDS(mako_ssf_agiB10, here("data/loc_enviro/SSF/mako_agi_blocks_10days.rds"))

### RSF/SSF data with AGI blocks ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
swo_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 

blu_ssf <- readRDS(here("data/loc_enviro/SSF/blu_agi_blocks_10days.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
mako_ssf <- readRDS(here("data/loc_enviro/SSF/mako_agi_blocks_10days.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 

#### EKE ####
alb_rsf <- alb_rsf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2)))) #log transformed bc right skewed -- same as Brodie et al., 2018
blu_rsf <- blu_rsf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2))))  #log transformed bc right skewed -- same as Brodie et al., 2018
mako_rsf <- mako_rsf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2))))  #log transformed bc right skewed -- same as Brodie et al., 2018
swo_rsf <- swo_rsf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2))))  #log transformed bc right skewed -- same as Brodie et al., 2018

blu_ssf <- blu_ssf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2))))  #log transformed bc right skewed -- same as Brodie et al., 2018
mako_ssf <- mako_ssf %>% mutate(eke = log(0.5*((su_0m^2) + (sv_0m^2))))  #log transformed bc right skewed -- same as Brodie et al., 2018

#### lunar illumination #####
alb_rsf <- alb_rsf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])
blu_rsf <- blu_rsf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])
mako_rsf <- mako_rsf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])
swo_rsf <- swo_rsf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])

saveRDS(alb_rsf, here("data/loc_enviro/RSF/final_derived/alb_enviro.rds"))
saveRDS(blu_rsf, here("data/loc_enviro/RSF/final_derived/blu_enviro.rds"))
saveRDS(mako_rsf, here("data/loc_enviro/RSF/final_derived/mako_enviro.rds"))
saveRDS(swo_rsf, here("data/loc_enviro/RSF/final_derived/swo_enviro.rds"))

blu_ssf <- blu_ssf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])
mako_ssf <- mako_ssf %>% mutate(lunar = getMoonIllumination(date = date, keep = "fraction")[,2])

saveRDS(blu_ssf, here("data/loc_enviro/SSF/final_derived/blu_enviro.rds"))
saveRDS(mako_ssf, here("data/loc_enviro/SSF/final_derived/mako_enviro.rds"))
