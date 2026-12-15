#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)
library(tidyterra)
library(patchwork)
source("functions/agi_blocks.R")

theme_ms <- function(){ 
  font <- "Arial"   #assign font family up front
  
  tidyquant::theme_tq() %+replace%    #replace elements we want to change
    
    theme(
      
      plot.title = element_text(             #axis titles
        family = font,            #font family
        color = "black",
        size = 16), 
      
      #grid elements
      panel.grid.major = element_blank(),    #strip major gridlines
      panel.grid.minor = element_blank(),    #strip minor gridlines
      axis.ticks = element_blank(),          #strip axis ticks
      
      #since theme_minimal() already strips axis lines, 
      #we don't need to do that again
      
      axis.title = element_text(             #axis titles
        family = font,            #font family
        color = "black",
        size = 16),               #font size
      
      axis.text = element_text(              #axis text
        family = font,            #axis famuly
        color = "black",
        size = 16),                #font size
      
      axis.text.x = element_text(            #margin for axis text
        margin=margin(5, b = 10)), 
      
      legend.position = "right", 
      legend.text = element_text(size = 16), 
      legend.title = element_text(size = 18), 

      strip.text = element_text(size = 16, color = "white")
    )
}

#### load RSF data with AGI blocks. Remove unblocked AGI and o2 layers ####
alb_rsf <- readRDS(here("data/loc_enviro/RSF/alb_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
blu_rsf <- readRDS(here("data/loc_enviro/RSF/blu_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
mako_rsf <- readRDS(here("data/loc_enviro/RSF/mako_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
swo_day_rsf <- readRDS(here("data/loc_enviro/RSF/swo_day_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) 
swo_night_rsf <- readRDS(here("data/loc_enviro/RSF/swo_night_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2")))

#### load SSF data with AGI blocks. Remove unblocked AGI and o2 layers ####
#7 days
blu_ssf <- readRDS(here("data/loc_enviro/SSF/blu_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_day_ssf <- readRDS(here("data/loc_enviro/SSF/swo_day_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_night_ssf <- readRDS(here("data/loc_enviro/SSF/swo_night_agi_blocks.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()

#30 days
blu_ssf30 <- readRDS(here("data/loc_enviro/SSF/blu_agi_blocks_30days.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_day_ssf30 <- readRDS(here("data/loc_enviro/SSF/swo_day_agi_blocks_30days.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()
swo_night_ssf30 <- readRDS(here("data/loc_enviro/SSF/swo_night_agi_blocks_30days.rds")) %>% select(c(-matches("AGI_\\d+m$"), -matches("o2"))) %>% ungroup()

#### density plots ####
#albacore
alb_rsf_long <- gather(alb_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(alb_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#blue sharks
blu_rsf_long <- gather(blu_rsf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
blu_ssf_long <- gather(blu_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
blu_ssf_long30 <- gather(blu_ssf30, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(blu_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(blu_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(blu_ssf_long30, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mako sharks
mako_rsf_long <- gather(mako_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(mako_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#swordfish
  #day
swo_day_rsf_long <- gather(swo_day_rsf, covar, value, T_0m:nppv_0m) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_day_ssf_long <- gather(swo_day_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_day_ssf_long30 <- gather(swo_day_ssf30, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(swo_day_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_day_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_day_ssf_long30, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

  #night
swo_night_rsf_long <- gather(swo_night_rsf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_night_ssf_long <- gather(swo_night_ssf, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))
swo_night_ssf_long30 <- gather(swo_night_ssf30, covar, value, T_0m:AGI_thresh_max) %>% mutate(loc_type = relevel(as.factor(loc_type), ref = "presence"))

ggplot(swo_night_rsf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_night_ssf_long, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_ms() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(swo_night_ssf_long30, aes(x = value, fill = loc_type)) + 
  geom_density(alpha = 0.35) + 
  facet_wrap(~covar, scales = "free") + 
  scale_fill_manual(values = c("#ABC9C8", "#0E3F61"))+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#### AGI chunk maps ####
land <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

#alb
alb_agi <- list.files(here("data/enviro/agi/alb"), full.names = TRUE)
agi_blocks_rast(alb_agi, sp = "alb")

#surface to mld
alb_surf_mld <- list.files(here("data/enviro/agi_blocks/alb"), pattern = "surf", full.names = TRUE)
alb_surf_mld_rast <- rast(alb_surf_mld)
alb_surf_mld_mean <- mean(alb_surf_mld_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = alb_surf_mld_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mld to o2 thresh
alb_mld_thresh <- list.files(here("data/enviro/agi_blocks/alb"), pattern = "mld_to", full.names = TRUE)
alb_mld_thresh_rast <- rast(alb_mld_thresh)
alb_mld_thresh_mean <- mean(alb_mld_thresh_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = alb_mld_thresh_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#o2 thresh to max
alb_thresh_max <- list.files(here("data/enviro/agi_blocks/alb"), pattern = "thresh_to", full.names = TRUE)
alb_thresh_max_rast <- rast(alb_thresh_max)
alb_thresh_max_mean <- mean(alb_thresh_max_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = alb_thresh_max_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,4)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#blue sharks
blu_agi <- list.files(here("data/enviro/agi/blu"), full.names = TRUE)
agi_blocks_rast(blu_agi, sp = "blu")

#surface to mld
blu_surf_mld <- list.files(here("data/enviro/agi_blocks/blu"), pattern = "surf", full.names = TRUE)
blu_surf_mld_rast <- rast(blu_surf_mld)
blu_surf_mld_mean <- mean(blu_surf_mld_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = blu_surf_mld_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mld to o2 thresh
blu_mld_thresh <- list.files(here("data/enviro/agi_blocks/blu"), pattern = "mld_to", full.names = TRUE)
blu_mld_thresh_rast <- rast(blu_mld_thresh)
blu_mld_thresh_mean <- mean(blu_mld_thresh_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = blu_mld_thresh_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#o2 thresh to max
blu_thresh_max <- list.files(here("data/enviro/agi_blocks/blu"), pattern = "thresh_to", full.names = TRUE)
blu_thresh_max_rast <- rast(blu_thresh_max)
blu_thresh_max_mean <- mean(blu_thresh_max_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = blu_thresh_max_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,4)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mako sharks
mako_agi <- list.files(here("data/enviro/agi/mako"), full.names = TRUE)
agi_blocks_rast(mako_agi, sp = "mako")

#surface to mld
mako_surf_mld <- list.files(here("data/enviro/agi_blocks/mako"), pattern = "surf", full.names = TRUE)
mako_surf_mld_rast <- rast(mako_surf_mld)
mako_surf_mld_mean <- mean(mako_surf_mld_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = mako_surf_mld_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mld to o2 thresh
mako_mld_thresh <- list.files(here("data/enviro/agi_blocks/mako"), pattern = "mld_to", full.names = TRUE)
mako_mld_thresh_rast <- rast(mako_mld_thresh)
mako_mld_thresh_mean <- mean(mako_mld_thresh_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = mako_mld_thresh_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#o2 thresh to max
mako_thresh_max <- list.files(here("data/enviro/agi_blocks/mako"), pattern = "thresh_to", full.names = TRUE)
mako_thresh_max_rast <- rast(mako_thresh_max)
mako_thresh_max_mean <- mean(mako_thresh_max_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = mako_thresh_max_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,4)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#swordfish
#day
swo_day_agi <- list.files(here("data/enviro/agi/swo_day"), full.names = TRUE)
agi_blocks_rast(swo_day_agi, sp = "swo_day")

#surface to mld
swo_day_surf_mld <- list.files(here("data/enviro/agi_blocks/swo_day"), pattern = "surf", full.names = TRUE)
swo_day_surf_mld_rast <- rast(swo_day_surf_mld)
swo_day_surf_mld_mean <- mean(swo_day_surf_mld_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = swo_day_surf_mld_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mld to o2 thresh
swo_day_mld_thresh <- list.files(here("data/enviro/agi_blocks/swo_day"), pattern = "mld_to", full.names = TRUE)
swo_day_mld_thresh_rast <- rast(swo_day_mld_thresh)
swo_day_mld_thresh_mean <- mean(swo_day_mld_thresh_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = swo_day_mld_thresh_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#o2 thresh to max
swo_day_thresh_max <- list.files(here("data/enviro/agi_blocks/swo_day"), pattern = "thresh_to", full.names = TRUE)
swo_day_thresh_max_rast <- rast(swo_day_thresh_max)
swo_day_thresh_max_mean <- mean(swo_day_thresh_max_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = swo_day_thresh_max_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,4)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#night
swo_night_agi <- list.files(here("data/enviro/agi/swo_night"), full.names = TRUE)
agi_blocks_rast(swo_night_agi, sp = "swo_night")

#surface to mld
swo_night_surf_mld <- list.files(here("data/enviro/agi_blocks/swo_night"), pattern = "surf", full.names = TRUE)
swo_night_surf_mld_rast <- rast(swo_night_surf_mld)
swo_night_surf_mld_mean <- mean(swo_night_surf_mld_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = swo_night_surf_mld_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#mld to o2 thresh
swo_night_mld_thresh <- list.files(here("data/enviro/agi_blocks/swo_night"), pattern = "mld_to", full.names = TRUE)
swo_night_mld_thresh_rast <- rast(swo_night_mld_thresh)
swo_night_mld_thresh_mean <- mean(swo_night_mld_thresh_rast, na.rm = TRUE)

ggplot() +
    geom_spatraster(data = swo_night_mld_thresh_mean) +
    geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
    scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
    scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
    scale_fill_whitebox_c(palette = "deep", direction = -1, limits = c(0,10)) +
    labs(fill = "AGI") +
    theme_ms() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

#o2 thresh to max
#didn't include becuase max dive depth at night is fairly shallow (rarely below MLD)

### AGI chunks boxplots ####
alb_rsf_pres <- alb_rsf %>% 
  filter(loc_type == "presence") %>%
  mutate(year_group = cut(
         year(date),
         breaks = seq(2002, 2014, by = 3)),
         sp_name = "albacore")

blu_rsf_pres <- blu_rsf %>% 
  filter(loc_type == "presence") %>%
  mutate(year_group = cut(
         year(date),
         breaks = seq(2001, 2016, by = 3)), 
         sp_name = "blue shark")

mako_rsf_pres <- mako_rsf %>% 
  filter(loc_type == "presence") %>%
  mutate(year_group = cut(
         year(date),
         breaks = seq(2002, 2017, by = 3)), 
         sp_name = "mako shark")

swo_day_rsf_pres <- swo_day_rsf %>% 
  filter(loc_type == "presence") %>%
  mutate(year_group = cut(
         year(date),
         breaks = seq(2016, 2025, by = 3)),
         sp_name = "swordfish - day")

swo_night_rsf_pres <- swo_night_rsf %>% 
  filter(loc_type == "presence") %>%
  mutate(year_group = cut(
         year(date),
         breaks = seq(2016, 2025, by = 3)),
         sp_name = "swordfish - night")

all_pres <- rbind(alb_rsf_pres, blu_rsf_pres, mako_rsf_pres, swo_day_rsf_pres, swo_night_rsf_pres)
all_pres_long <- all_pres %>%
    pivot_longer(
      cols = c("AGI_surf_mld", "AGI_mld_thresh", "AGI_thresh_max", "hyp_depth_0m"), 
      names_to = "AGI_block",           
      values_to = "AGI_value") 

all_pres_long$AGI_block <- factor(all_pres_long$AGI_block, levels = c("AGI_surf_mld", "AGI_mld_thresh", "AGI_thresh_max", "hyp_depth_0m"))

all_pres_long %>% filter(AGI_block != "hyp_depth_0m") %>%
  ggplot( aes(AGI_block, AGI_value, fill = year_group, color = year_group)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter", alpha = 0.7) +
    scale_fill_viridis_d(end = 0.8) +
    scale_color_viridis_d(end = 0.8) +
    xlab("") + 
    ylab("AGI") + 
    facet_wrap(~sp_name) +
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 16), 
          axis.text = element_text(size = 14), 
          strip.text = element_text(size = 16))

### hypoxic depth boxplots ####
all_pres_long %>% filter(AGI_block == "hyp_depth_0m") %>%
  ggplot( aes(AGI_block, AGI_value, fill = year_group, color = year_group)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter", alpha = 0.7) +
    scale_fill_viridis_d(end = 0.8) +
    scale_color_viridis_d(end = 0.8) +
    xlab("") + 
    ylab("Upper layer of species-specific oxygen threshold (m)") + 
    facet_wrap(~sp_name) +
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 16), 
          axis.text = element_text(size = 14), 
          strip.text = element_text(size = 16))

### latitude/longitude boxplots ####
all_pres_long %>% filter(AGI_block == "hyp_depth_0m") %>% mutate(lat = st_coordinates(geometry)[, 2]) %>%
  ggplot(aes(AGI_block, lat, fill = year_group, color = year_group)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter", alpha = 0.7) +
    scale_fill_viridis_d(end = 0.8) +
    scale_color_viridis_d(end = 0.8) +
    xlab("") + 
    ylab("Latitude") + 
    facet_wrap(~sp_name) +
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 16), 
          axis.text = element_text(size = 14), 
          strip.text = element_text(size = 16))

all_pres_long %>% filter(AGI_block == "hyp_depth_0m") %>% mutate(lon = st_coordinates(geometry)[, 1]) %>%
  ggplot(aes(AGI_block, lon, fill = year_group, color = year_group)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter", alpha = 0.7) +
    scale_fill_viridis_d(end = 0.8) +
    scale_color_viridis_d(end = 0.8) +
    xlab("") + 
    ylab("Longitude") + 
    facet_wrap(~sp_name) +
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 16), 
          axis.text = element_text(size = 14), 
          strip.text = element_text(size = 16))

### AGI by latitude boxplots ####
all_pres_long %>% filter(AGI_block == "AGI_mld_thresh") %>%
  mutate(lat = st_coordinates(geometry)[,2],
         lat_group = cut(
         lat,
         breaks = seq(0, 60, by = 15))) %>%
  #filter(lat <= 30) %>%
  ggplot( aes(lat_group, AGI_value, fill = year_group, color = year_group)) + 
    geom_boxplot(alpha = 0.3) +
    #geom_point(position = "jitter", alpha = 0.7) +
    scale_fill_viridis_d(end = 0.8) +
    scale_color_viridis_d(end = 0.8) +
    xlab("") + 
    ylab("AGI") + 
    facet_wrap(~sp_name, scales = "free_x") +
    tidyquant::theme_tq() + 
    theme(axis.title = element_text(size = 16), 
          axis.text = element_text(size = 14), 
          strip.text = element_text(size = 16), 
          legend.text = element_text(size = 14), 
          axis.text.x = element_text(angle = 45, hjust = 1))



### difference plots of diff AGI blocks between first three and last three years ####
alb_plot_list <- lapply(list(alb_surf_mld_rast, alb_mld_thresh_rast, alb_thresh_max_rast), function(r){
      
      yrs <- year(time(r))
      u_yrs <- sort(unique(yrs))

      first_two_mean <- mean(r[[yrs %in% head(u_yrs, 5)]], na.rm = TRUE)
      last_two_mean  <- mean(r[[yrs %in% tail(u_yrs, 5)]], na.rm = TRUE)

      diff_r <- first_two_mean - last_two_mean

      p <-  ggplot() +
              geom_spatraster(data = diff_r) +
              geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
              scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
              scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
              scale_fill_whitebox_c(palette = "muted", direction = -1, limits = c(-1.5, 1.5)) +
              labs(fill = "diff AGI") +
              theme_ms() +
              theme(axis.text.x = element_text(angle = 45, hjust = 1))

      return(p)
})

wrap_plots(alb_plot_list)

mako_plot_list <- lapply(list(mako_surf_mld_rast, mako_mld_thresh_rast, mako_thresh_max_rast), function(r){
      
      yrs <- year(time(r))
      u_yrs <- sort(unique(yrs))

      first_two_mean <- mean(r[[yrs %in% head(u_yrs, 5)]], na.rm = TRUE)
      last_two_mean  <- mean(r[[yrs %in% tail(u_yrs, 5)]], na.rm = TRUE)

      diff_r <- first_two_mean - last_two_mean

      p <-  ggplot() +
              geom_spatraster(data = diff_r) +
              geom_sf(data = land, fill = "grey85", color = "grey85", linewidth = 0.2) +
              scale_x_continuous(expand =c(0,0),limits = c(-170,-100)) +
              scale_y_continuous(expand=c(0,0),limits = c(0,55)) +
              scale_fill_whitebox_c(palette = "muted", direction = -1, limits = c(-1.5, 1.5)) +
              labs(fill = "diff AGI") +
              theme_ms() +
              theme(axis.text.x = element_text(angle = 45, hjust = 1))

      return(p)
})

wrap_plots(mako_plot_list)

