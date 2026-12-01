#libraries
library(tidyverse)
library(here)

agi_blocks <- function(sp_dat, sp){
  
  dat <- sp_dat %>% group_by(date, loc_type)
  dat$AGI_surf_mld <- NA
  dat$AGI_mld_thresh <- NA
  dat$AGI_thresh_max <- NA

  dat_agi <- dat %>% select(contains("AGI"))
  dat_o2 <- dat %>% select(contains("o2"))
  dat_locs <- dat %>% filter(loc_type == "presence")

  #get species specific oxygen thresholds and max depth values
  # original threshold values in ml/L were multiplied by 44.66 to get to mmol/m3 (CMEM DO units)
  if(sp == "alb"){
    o2_thresh = 1.5 #ml/L, threshold of dissolved oxygen concentrations ~1.5 ml/L below which only <2.5% of albacore was caught. Bertrand et al., 2002, Canadian journal of fisheries and aquatic sciences
    max_depth = 1000 #NOAA page cited max depth was 1250 m

    #convert o2 thresh to mmol/m3
    thresh_mmol_L <- respR::convert_DO(o2_thresh, "mL/L", "mmol/L", S = mean(dat_locs$S_0m, na.rm = TRUE), t = mean(dat_locs$T_0m, na.rm = TRUE), P = 1.013253)
    o2_thresh_mmol_m3 <- thresh_mmol_L/0.001 #convert L to m^3

  } else if(sp == "blu"){
    o2_thresh = 3.5 #ml/L vedor et al., 2021, eLife
    max_depth = 1000 #CDFW fisheries page cites typically caught about 1000 m 
  } else if(sp == "mako"){
    o2_thresh = 2 #ml/L vetter et al., 2008
    max_depth = 700 #NOAA blog post about Nasby-Lucas paper
  } else if(sp == "swo_day"){
    o2_thresh = 1.47 #ml/L median concentration across all maximum depths. Abecassis et al., 2012, Marine Ecology Progress Series
    max_depth = 1000  #Abascal et al., 2010 ICES Journal of Marine Science. Reported 1136 reaching dives up to. 
  } else if(sp == "swo_night"){
    o2_thresh = 1.47 #ml/L median concentration across all maximum depths. Abecassis et al., 2012, Marine Ecology Progress Series
    max_depth = 38 #Sepulveda et al., 2018 Fisheries Oceanography. 99% of night depths was > 37.5 m
  }

  for(i in 1:nrow(dat_agi)){

     if (i %% 1000 == 0) {
      print(i)
    }

    curr_mld <- round(dat$MLD_0m[i], digits = -1)
    curr_row_agi <- dat_agi[i,] %>% sf::st_drop_geometry()
    curr_row_o2 <- dat_o2[i,] %>% sf::st_drop_geometry()
    agi_depths <- suppressWarnings(parse_number(colnames(curr_row_agi)))

    #get surface to mld AGI average
    surf_to_mld_cols <- colnames(curr_row_agi)[which(agi_depths <= curr_mld)]
    surf_to_mld_dat <- curr_row_agi %>% select(all_of(surf_to_mld_cols))
    dat$AGI_surf_mld[i] <- rowMeans(surf_to_mld_dat, na.rm = TRUE)

    #get mld to thresh AGI average
    o2_rows <- as.numeric(curr_row_o2[1,])
    closest_o2_at_depth <- which.min(abs(o2_rows - o2_thresh_mmol_m3))
    o2_thresh_depth <- as.numeric(str_extract(colnames(curr_row_o2[closest_o2_at_depth]), "(?<=_)\\d+"))
    
    mld_to_thresh_cols <- colnames(curr_row_agi)[which(agi_depths > curr_mld & agi_depths <= o2_thresh_depth)]
    mld_to_thresh_dat <- curr_row_agi %>% select(all_of(mld_to_thresh_cols))
    dat$AGI_mld_thresh[i] <- rowMeans(mld_to_thresh_dat, na.rm = TRUE)

    #get thresh to max AGI average 
    thresh_to_max_cols <- colnames(curr_row_agi)[which(agi_depths > o2_thresh_depth & agi_depths <= max_depth)]
    thresh_to_max_dat <- curr_row_agi %>% select(all_of(thresh_to_max_cols))
    dat$AGI_thresh_max[i] <- rowMeans(thresh_to_max_dat, na.rm = TRUE)
  }

return(dat)

}
