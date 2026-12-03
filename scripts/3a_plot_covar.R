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

#### AGI chunk maps ####
mld_folder <- list.files(here("data/enviro/merc/regrid/MLD"), full.names = TRUE)
date_rx <- "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}"

get_3d_rast <- function(rast_folder, date_vect){
  for(i in 1:length(date_vect)){
    curr_date_files <- str_subset(rast_folder, as.character(date_vect[i]))
    depth_vect <- as.numeric(str_extract(curr_date_files, "depth_(\\d+)", group = 1))
    curr_date_rast <- rast(curr_date_files)
    depth(curr_date_rast) <- depth_vect
  }
}

#alb
alb_agi <- list.files(here("data/enviro/agi/alb"), full.names = TRUE)
base_name <- basename(alb_agi)

info <- data.frame(
  file  = alb_agi,
  chunk = regmatches(base_name, regexpr(date_rx, base_name)),
  depth = as.numeric(sub("^.*_depth_(\\d+(?:\\.\\d+)?)m_.*$", "\\1", base_name, perl = TRUE)),
  stringsAsFactors = FALSE
)

info <- info[order(info$chunk, info$depth), ]
chunks <- unique(info$chunk)

mld_chunk <- setNames(
  mld_folder,
  sub(paste0("^regrid_MLD_(", date_rx, ")_depth_.*$"), "\\1", basename(mld_folder))
)

all_depths <- sort(unique(info$depth))
edges <- c(all_depths[1],
           head(all_depths, -1) + diff(all_depths) / 2,
           tail(all_depths, 1))
dz <- setNames(diff(edges), as.character(all_depths))

for(chunk in chunks){
  mld <- rast(mld_chunk[[chunk]])
  mvalid <- !is.na(mld)
  mld0   <- ifel(mvalid, mld, 0)

  f <- info[info$chunk == chunk, ]

  for (k in seq_len(nrow(f))){
    d <- f$depth[k]
    w <- dz[[as.character(d)]]
    agi <- rast(f$file[k])

    valid <- !is.na(agi)
    agi0 <- ifel(valid, agi, 0)
    above <- (mld0 >= d) & valid
    below <- (mld0 < d) & valid

    if (k == 1) {
      sum_a <- agi0 * above * w;  w_a <- above * w
    } else {
      sum_a <- sum_a + agi0 * above * w;  w_a <- w_a + above * w
    }
  }

  mean_above <- ifel(w_a > 0, sum_a / w_a, NA)
  lyr_names <- paste0("agi", seq_len(nlyr(mean_above)))
  names(mean_above) <- lyr_names
  time(mean_above)  <- time(mld)

  writeCDF(mean_above, paste0("data/enviro/agi_blocks/", "alb/agi_block_surf_to_mld_", chunk, ".nc")) #CHANGE SPECIES NAME IN FUNCTION
}
