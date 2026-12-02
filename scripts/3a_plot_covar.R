#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)

#### load RSF data with AGI blocks. Remove unblocked AGI and o2 layers ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
swo_day_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
swo_night_rsf <- readRDS(here("data/loc_enviro/RSF/swo_night_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2")))

#### load SSF data with AGI blocks. Remove unblocked AGI and o2 layers ####
blu_ssf <- readRDS(here("data/loc_enviro/SSF/blu_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_day_ssf <- readRDS(here("data/loc_enviro/SSF/swo_day_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_night_ssf <- readRDS(here("data/loc_enviro/SSF/swo_night_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()

#### density plots ####
#albacore
alb_rsf_long <- gather(alb_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(alb_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#blue sharks
blu_rsf_long <- gather(blu_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
blu_ssf_long <- gather(blu_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(blu_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(blu_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mako sharks
mako_rsf_long <- gather(mako_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(mako_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#swordfish
  #day
swo_day_rsf_long <- gather(swo_day_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_day_ssf_long <- gather(swo_day_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(swo_day_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_day_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

  #night
swo_night_rsf_long <- gather(swo_night_rsf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_night_ssf_long <- gather(swo_night_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(swo_night_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_night_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))