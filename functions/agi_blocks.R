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
  if(sp == "alb"){
    o2_thresh = 1.5 #ml/L, threshold of dissolved oxygen concentrations ~1.5 ml/L below which only <2.5% of albacore was caught. Bertrand et al., 2002, Canadian journal of fisheries and aquatic sciences
    max_depth = 1000 #NOAA page cited max depth was 1250 m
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

  #convert o2 thresh to mmol/m3
  thresh_mmol_L <- respR::convert_DO(o2_thresh, "mL/L", "mmol/L", S = mean(dat_locs$S_0m, na.rm = TRUE), t = mean(dat_locs$T_0m, na.rm = TRUE), P = 1.013253)
  o2_thresh_mmol_m3 <- thresh_mmol_L/0.001 #convert L to m^3

  #depth layer thickness weights
  all_depths <- sort(unique(suppressWarnings(parse_number(colnames(dat_agi)))))
  edges <- c(all_depths[1], head(all_depths, -1) + diff(all_depths) / 2, tail(all_depths, 1))
  dz <- setNames(diff(edges), as.character(all_depths))

  wmean_row <- function(row_dat){
    vals <- as.numeric(row_dat[1, ])
    w <- dz[as.character(parse_number(colnames(row_dat)))]
    ok <- !is.na(vals)
    if(!any(ok)) return(NA_real_)
    sum(vals[ok] * w[ok]) / sum(w[ok])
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
    dat$AGI_surf_mld[i] <- wmean_row(surf_to_mld_dat)

    #get mld to thresh AGI average
    o2_rows <- as.numeric(curr_row_o2[1,])
    closest_o2_at_depth <- which.min(abs(o2_rows - o2_thresh_mmol_m3))
    o2_thresh_depth <- as.numeric(str_extract(colnames(curr_row_o2[closest_o2_at_depth]), "(?<=_)\\d+"))
    
    mld_to_thresh_cols <- colnames(curr_row_agi)[which(agi_depths > curr_mld & agi_depths <= o2_thresh_depth)]
    mld_to_thresh_dat <- curr_row_agi %>% select(all_of(mld_to_thresh_cols))
    dat$AGI_mld_thresh[i] <- wmean_row(mld_to_thresh_dat)

    #get thresh to max AGI average 
    thresh_to_max_cols <- colnames(curr_row_agi)[which(agi_depths > o2_thresh_depth & agi_depths <= max_depth)]
    thresh_to_max_dat <- curr_row_agi %>% select(all_of(thresh_to_max_cols))
    dat$AGI_thresh_max[i] <- wmean_row(thresh_to_max_dat)
  }

return(dat)

}

agi_blocks_rast <- function(agi_folder, sp){

  #### mld and agi file setup ####
  mld_folder <- list.files(here("data/enviro/merc/regrid/MLD"), full.names = TRUE)
  mld_chunk <- setNames(
    mld_folder,
    sub(paste0("^regrid_MLD_(", "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}", ")_depth_.*$"), "\\1", basename(mld_folder))
  )

  #get AGI filename, date chunk, and depth info to iterate over
  agi_base_name <- basename(agi_folder)
  agi_info <- data.frame(
    file  = agi_folder,
    chunk = str_extract(agi_base_name, "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}"), 
    depth = as.numeric(sub("^.*_depth_(\\d+(?:\\.\\d+)?)m_.*$", "\\1", agi_base_name, perl = TRUE)),
    stringsAsFactors = FALSE)
  agi_info <- agi_info[order(agi_info$chunk, agi_info$depth), ]
  all_depths <- sort(unique(agi_info$depth))
  chunks <- unique(agi_info$chunk)

  #calc depth thickness/distance between neighboring depths. Use those distances as weights when summing the AGI values below
  edges <- c(all_depths[1],
            head(all_depths, -1) + diff(all_depths) / 2,
            tail(all_depths, 1))
  dz <- setNames(diff(edges), as.character(all_depths))

  ### Surface to MLD block ####
  for(chunk in chunks){
    #pull corresponding mld chunk and filter out NAs
    mld <- rast(mld_chunk[[chunk]])
    mvalid <- !is.na(mld)
    mld0   <- ifel(mvalid, mld, 0)

    #get file info for all depths of a given 6-month window (chunk)
    f <- agi_info[agi_info$chunk == chunk, ]

    #iterate over each depth for a given chunk
    for (k in 1:nrow(f)){
      d <- f$depth[k]
      w <- dz[[as.character(d)]]
      agi <- rast(f$file[k])

      #create mask for where the agi is between the surface and MLD
      valid <- !is.na(agi)
      agi0 <- ifel(valid, agi, 0)
      above <- (mld0 >= d) & valid

      #calculate the temperature for over the thickness that given depth layer covers between neighboring edges (degree-meters). 
      #Equals 0 wherever the layer is below the MLD. Also calculate total thickness above MLD to be used for the mean. 
      if (k == 1) {
        sum_a <- agi0 * above * w;  w_a <- above * w
      } else {
        sum_a <- sum_a + agi0 * above * w;  w_a <- w_a + above * w
      }
    }

    #divide by total thickness rather than layer total
    mean_agi_0m <- ifel(w_a > 0, sum_a / w_a, NA)
    time(mean_agi_0m)  <- time(mld)

    writeCDF(mean_agi_0m, here(paste0("data/enviro/agi_blocks/", sp, "/agi_block_surf_to_mld_", chunk, ".nc")))
  }

  ### MLD to o2 thresh block ####
  key <- function(chunk, depth) paste(chunk, depth)

  #load o2 files
  o2_folder <- list.files(here("data/enviro/merc/regrid/o2"), full.names = TRUE) %>% str_subset(pattern = "140", negate = TRUE)

    o2_base_name <- basename(o2_folder)
    o2_info <- data.frame(
      file  = o2_folder,
      chunk = str_extract(o2_base_name, "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}"), 
      depth = as.numeric(sub("^.*_depth_(\\d+(?:\\.\\d+)?)m_.*$", "\\1", o2_base_name, perl = TRUE)),
      stringsAsFactors = FALSE)
     o2_info <- o2_info[order(o2_info$chunk, o2_info$depth), ]
  
    o2_key <- setNames(o2_info$file, key(o2_info$chunk, o2_info$depth))

  t_folder <- list.files(here("data/enviro/merc/regrid/T"), full.names = TRUE) %>% str_subset(pattern = "140", negate = TRUE) #to convert threshold to mmol/m3 below

    t_base_name <- basename(t_folder)
    t_info <- data.frame(
      file  = t_folder,
      chunk = str_extract(t_base_name, "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}"), 
      depth = as.numeric(sub("^.*_depth_(\\d+(?:\\.\\d+)?)m_.*$", "\\1", t_base_name, perl = TRUE)),
      stringsAsFactors = FALSE)
    t_info <- t_info[order(t_info$chunk, t_info$depth), ]
  
    t_key <- setNames(t_info$file, key(t_info$chunk, t_info$depth))
  
  s_folder <- list.files(here("data/enviro/merc/regrid/S"), full.names = TRUE) %>% str_subset(pattern = "140", negate = TRUE) #to convert threshold to mmol/m3 below

    s_base_name <- basename(s_folder)
    s_info <- data.frame(
      file  = s_folder,
      chunk = str_extract(s_base_name, "\\d{4}-\\d{2}-\\d{2}_\\d{4}-\\d{2}-\\d{2}"), 
      depth = as.numeric(sub("^.*_depth_(\\d+(?:\\.\\d+)?)m_.*$", "\\1", s_base_name, perl = TRUE)),
      stringsAsFactors = FALSE)
    s_info <- s_info[order(s_info$chunk, s_info$depth), ]
  
    s_key <- setNames(s_info$file, key(s_info$chunk, s_info$depth))

      #get species specific oxygen thresholds and max depth values
    if(sp == "alb"){
      o2_thresh = 1.5 #ml/L, threshold of dissolved oxygen concentrations ~1.5 ml/L below which only <2.5% of albacore was caught. Bertrand et al., 2002, Canadian journal of fisheries and aquatic sciences
      max_depth = 1000 #NOAA page cited max depth was 1250 m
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
      max_depth = 38 #Sepulveda et al., 2018, swordfish PLCA, Fisheries Oceanography. 99% of night depths was above 37.5 m
    }
  
  for (chunk in chunks) {
    #pull corresponding mld chunk and filter out NAs
    mld <- rast(mld_chunk[[chunk]])
    mvalid <- !is.na(mld)
    mld0   <- ifel(mvalid, mld, 0)

    #get file info for all depths of a given 6-month window (chunk)
    f <- agi_info[agi_info$chunk == chunk, ]

    #iterate over each depth for a given chunk
    for (k in 1:nrow(f)) {
      d <- f$depth[k]
      w <- dz[[as.character(d)]]                   
      agi <- rast(f$file[k])
      o2 <- rast(o2_key[[key(chunk, d)]])
      s <- rast(s_key[[key(chunk, d)]])
      t <- rast(t_key[[key(chunk, d)]])

      thresh_mmol_L <- respR::convert_DO(o2_thresh, "mL/L", "mmol/L", S = global(mean(s, na.rm = TRUE), "mean", na.rm = TRUE)[1,1], t = global(mean(t, na.rm = TRUE), "mean", na.rm = TRUE)[1,1], P = 1.013253)
      o2_thresh_mmol_m3 <- thresh_mmol_L/0.001 #convert L to m^3

      # Hypoxic at this layer
      is_hyp <- (!is.na(o2) & (o2 <= o2_thresh_mmol_m3))

      if (k == 1) {
        hyp <- is_hyp
        hyp_depth <- ifel(is_hyp, d, NA)          
      } else {
        new_hyp <- is_hyp & !hyp
        hyp_depth <- ifel(new_hyp, d, hyp_depth)
        hyp <- hyp | is_hyp                  #stays TRUE once hypoxia is reached
      }

      # Use this layer if: valid temp, below MLD, and shallower than the first hypoxic layer
      use <- !is.na(agi) & mvalid & (mld0 < d) & !hyp
      agi0  <- ifel(use, agi, 0)

      if (k == 1) {
        sum_agi <- agi0 * w;  w_agi <- use * w           # agi x thickness; total thickness used
      } else {
        sum_agi <- sum_agi + agi0 * w;  w_agi <- w_agi + use * w
      }
    }

  mean_agi_mld <- ifel(w_agi > 0, sum_agi / w_agi, NA)

  time(mean_agi_mld) <- time(mld)
  time(hyp_depth) <- time(mld)

  writeCDF(mean_agi_mld, here(paste0("data/enviro/agi_blocks/", sp, "/agi_block_mld_to_thresh_", chunk, ".nc")))
  writeCDF(hyp_depth, here(paste0("data/enviro/agi_blocks/", sp, "/agi_block_hyp_depth", chunk, ".nc")))
  }

  ### o2 thresh to max depth block ####
  for (chunk in chunks) {

    f <- agi_info[agi_info$chunk == chunk, ] 

    for (k in 1:nrow(f)) {
      d <- f$depth[k]
      w <- dz[[as.character(d)]]            
      agi <- rast(f$file[k])
      o2 <- rast(o2_key[[key(chunk, d)]])
      s <- rast(s_key[[key(chunk, d)]])
      t <- rast(t_key[[key(chunk, d)]])

      thresh_mmol_L <- respR::convert_DO(o2_thresh, "mL/L", "mmol/L", S = global(mean(s, na.rm = TRUE), "mean", na.rm = TRUE)[1,1], t = global(mean(t, na.rm = TRUE), "mean", na.rm = TRUE)[1,1], P = 1.013253)
      o2_thresh_mmol_m3 <- thresh_mmol_L/0.001 #convert L to m^3

      is_hyp <- !is.na(o2) & (o2 <= o2_thresh_mmol_m3)

      if (k == 1) {
        hyp <- is_hyp
      } else {
        hyp <- hyp | is_hyp                        # sticky: TRUE from the first hypoxic layer downward
      }

      # Use this layer if: valid temp, at or below the first hypoxic layer, within max_depth
      use <- !is.na(agi) & hyp & (d <= max_depth)
      agi0 <- ifel(use, agi, 0)

      if (k == 1) {
        sum_agi <- agi0 * w;  w_agi <- use * w           # temperature x thickness; total thickness used
      } else {
        sum_agi <- sum_agi + agi0 * w;  w_agi <- w_agi + use * w
      }
    }

    mean_agi_thresh <- ifel(w_agi > 0, sum_agi / w_agi, NA)

    o2_time <- time(o2)
    time(mean_agi_thresh)  <- o2_time

    writeCDF(mean_agi_thresh, here(paste0("data/enviro/agi_blocks/", sp, "/agi_block_thresh_to_max_", chunk, ".nc")))
  }
}
