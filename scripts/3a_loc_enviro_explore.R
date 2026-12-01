#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)
source("functions/agi_blocks.R")


### load RSF dat ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_enviro_bathy.rds"))
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_enviro_bathy.rds"))
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_enviro_bathy.rds"))
swo_day_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_enviro_bathy.rds"))
swo_night_rsf <- readRDS(here("data/loc_enviro/RSF/swo_night_enviro_bathy.rds"))

#### calculate AGI blocks ####
alb_rsf_agiB <- agi_blocks(alb_rsf, sp = "alb")
saveRDS(alb_rsf_agiB, here("data/loc_enviro/RSF/alb_agi_blocks.rds"))



#### load RSF data with AGI blocks ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_agi_blocks.rds")) %>% select(-matches("_\\d+m$")) #removes extra AGI columns (not blocked)




### load SSF dat ####