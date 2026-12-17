#libraries
library(tidyverse)
library(here)
library(terra)
library(sf)
library(foreach)
library(doParallel)
library(ggridges)
source("functions/agi_blocks.R")
source("functions/enviro_extract.R")

#load location data (presence and absence, 10:1 ratio of PA to presence). Filter any last locations outside of study domain.
#filter out locations after October 22, 2024 because the physics data are not available after that date...
alb <- readRDS("data/loc_data/processed/pres_abs/alb_pres_abs.rds") %>% 
  filter(date <= as.Date("2024-10-22")) %>% 
  mutate(date_0 = date, date_3 = date %m+% years(3), date_8 = date %m+% years(8)) %>%
  select(-c(date)) %>%
  pivot_longer(cols = c(date_0, date_3, date_8), 
               names_to = "date_offset", 
               values_to = "date")


# blu <- readRDS("data/loc_data/processed/pres_abs/blu_pres_abs.rds") %>% filter(date <= as.Date("2024-10-22")) 
# mako <- readRDS("data/loc_data/processed/pres_abs/mako_pres_abs.rds") %>% filter(date <= as.Date("2024-10-22"))
# swo <- readRDS("data/loc_data/processed/pres_abs/swo_pres_abs.rds") %>% filter(date <= as.Date("2024-10-22"))

#create vector of all varaible depth combinations
depth_vect <- c(0, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120, 130, 150, #remove 140 b/c would duplicate the 133.08 layer
             200, 300, 400, 500, 600, 700, 800, 900, 1000)
depth_vect_2d = 0

var_vect = c("AGI")
var_vect_2d = c("T", "S", "MLD", "hyp_depth")

depth_var_vect = expand.grid(depth = depth_vect, var = var_vect)
depth_var_vect_2d = expand.grid(depth = depth_vect_2d, var = var_vect_2d)

depth_var_vect_all = rbind(depth_var_vect, depth_var_vect_2d)
depth_var_vect_all <- depth_var_vect_all %>% filter(var != "AGI") #TEMPORARY DELETE WHEN DONE WITH NPPV


#parallelize
cl <- makeCluster(5)
clusterEvalQ(cl, {
  library(tidyverse)
  library(terra)
  library(here)
  library(sf)
})

#extract all depth x variable combinations for each species
#albacore
for (i in 1:nrow(depth_var_vect_all)){

    depth = depth_var_vect_all$depth[i]
    var = depth_var_vect_all$var[i]

    if (var == "hyp_depth"){
      enviro_folder = "data/enviro/agi_blocks/alb"
    }
    if (var == "AGI") {
      enviro_folder = "data/enviro/agi/alb"
    } 
    if (var != "AGI" & var != "hyp_depth"){ 
      enviro_folder = "data/enviro/merc/regrid/"
    }

    enviro_col_out <- getvarGLORYS_par(loc_dat = alb, enviro_folder = enviro_folder, depth = depth, col_name = var)
    alb[[paste0(var,"_", depth,"m")]] <- enviro_col_out[[1]] 
}

alb_temp <- readRDS(here("data/loc_enviro/RSF/alb_transpose.rds")) %>% ungroup() 
alb_hyp <- alb %>% select(S_0m, T_0m, MLD_0m, hyp_depth_0m) %>% st_drop_geometry()
alb_new <- cbind(alb_temp, alb_hyp) %>% ungroup() 

saveRDS(alb_new, here("data/loc_enviro/RSF/alb_transpose.rds"))

#blue
for (i in 1:nrow(depth_var_vect_all)){

    depth = depth_var_vect_all$depth[i]
    var = depth_var_vect_all$var[i]

    if (var == "hyp_depth"){
      enviro_folder = "data/enviro/agi_blocks/blu"
    }
    if (var == "AGI") {
      enviro_folder = "data/enviro/agi/blu"
    } 
    if (var != "AGI" & var != "hyp_depth"){ 
      enviro_folder = "data/enviro/merc/regrid/"
    }

    enviro_col_out <- getvarGLORYS_par(loc_dat = blu, enviro_folder = enviro_folder, depth = depth, col_name = var)
    blu[[paste0(var,"_", depth,"m")]] <- enviro_col_out[[1]] 
}

saveRDS(blu, here("data/loc_enviro/RSF/blu_transpose.rds"))

#mako 
for (i in 1:nrow(depth_var_vect_all)){

    depth = depth_var_vect_all$depth[i]
    var = depth_var_vect_all$var[i]

    if (var == "hyp_depth"){
      enviro_folder = "data/enviro/agi_blocks/mako"
    }
    if (var == "AGI") {
      enviro_folder = "data/enviro/agi/mako"
    }
    if (var != "AGI" & var != "hyp_depth"){ 
      enviro_folder = "data/enviro/merc/regrid/"
    }

    enviro_col_out <- getvarGLORYS_par(loc_dat = mako, enviro_folder = enviro_folder, depth = depth, col_name = var)
    mako[[paste0(var,"_", depth,"m")]] <- enviro_col_out[[1]] 
}

saveRDS(mako, here("data/loc_enviro/RSF/mako_transpose.rds"))

#swordfish
for (i in 1:nrow(depth_var_vect_all)){

    depth = depth_var_vect_all$depth[i]
    var = depth_var_vect_all$var[i]

    if (var == "hyp_depth"){
      enviro_folder = "data/enviro/agi_blocks/swo_day"
    } 
    if (var == "AGI") {
      enviro_folder = "data/enviro/agi/swo_day"
    }
    if (var != "AGI" & var != "hyp_depth"){ 
      enviro_folder = "data/enviro/merc/regrid/"
    }

    enviro_col_out <- getvarGLORYS_par(loc_dat = swo_day, enviro_folder = enviro_folder, depth = depth, col_name = var)
    swo_day[[paste0(var,"_", depth,"m")]] <- enviro_col_out[[1]] 
}
saveRDS(swo_day, here("data/loc_enviro/RSF/swo_day_transpose.rds"))


#### plot #####
alb <- readRDS("data/loc_enviro/RSF/alb_transpose.rds")
alb_blocks <- agi_blocks(alb, sp = "alb")
saveRDS(agi_blocks, here("data/loc_enviro/RSF/alb_transpose_blocks.rds"))

alb_blocks2 <- alb_blocks %>% select(c(-matches("AGI_\\d+m$"))) 
alb_long <- alb_blocks2 %>% pivot_longer(cols = starts_with("AGI"), names_to = "AGI_layer", values_to = "AGI_value")

ggplot(alb_long, aes(y = date_offset, x = AGI_value, fill = date_offset)) + 
  geom_density_ridges() + 
  theme_ridges() + 
  scale_fill_viridis_d() +
  facet_wrap(~AGI_layer) + 
  theme(legend.position = "none")
