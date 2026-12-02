#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)
source("functions/agi_blocks.R")

#TO DO: calculate EKE here as well? dedicate this script to derived variables (AGI, EKE?, BBV?)


### load RSF dat ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_enviro_bathy.rds"))
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_enviro_bathy.rds"))
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_enviro_bathy.rds"))
swo_day_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_enviro_bathy.rds"))
swo_night_rsf <- readRDS(here("data/loc_enviro/RSF/swo_night_enviro_bathy.rds"))

#### calculate AGI blocks ####
alb_rsf_agiB <- agi_blocks(alb_rsf, sp = "alb")
saveRDS(alb_rsf_agiB, here("data/loc_enviro/RSF/alb_agi_blocks.rds"))

blu_rsf_agiB <- agi_blocks(blu_rsf, sp = "blu")
saveRDS(blu_rsf_agiB, here("data/loc_enviro/RSF/blu_agi_blocks.rds"))

mako_rsf_agiB <- agi_blocks(mako_rsf, sp = "mako")
saveRDS(mako_rsf_agiB, here("data/loc_enviro/RSF/mako_agi_blocks.rds"))

swo_day_rsf_agiB <- agi_blocks(swo_day_rsf, sp = "swo_day")
saveRDS(swo_day_rsf_agiB, here("data/loc_enviro/RSF/swo_day_agi_blocks.rds"))

swo_night_rsf_agiB <- agi_blocks(swo_night_rsf, sp = "swo_night")
saveRDS(swo_night_rsf_agiB, here("data/loc_enviro/RSF/swo_night_agi_blocks.rds"))


### load SSF dat ####
blu_ssf <- readRDS(here("data/loc_enviro/SSF/blu_enviro_bathy.rds"))
swo_day_ssf <- readRDS(here("data/loc_enviro/SSF/swo_day_enviro_bathy.rds"))
swo_night_ssf <- readRDS(here("data/loc_enviro/SSF/swo_night_enviro_bathy.rds"))

#### calculate AGI blocks ####
blu_ssf_agiB <- agi_blocks(blu_ssf, sp = "blu")
saveRDS(blu_ssf_agiB, here("data/loc_enviro/SSF/blu_agi_blocks.rds"))

swo_day_ssf_agiB <- agi_blocks(swo_day_ssf, sp = "swo_day")
saveRDS(swo_day_ssf_agiB, here("data/loc_enviro/SSF/swo_day_agi_blocks.rds"))

swo_night_ssf_agiB <- agi_blocks(swo_night_ssf, sp = "swo_night")
saveRDS(swo_night_ssf_agiB, here("data/loc_enviro/SSF/swo_night_agi_blocks.rds"))
