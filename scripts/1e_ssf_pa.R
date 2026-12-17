#libraries
library(tidyverse)
library(here)
library(sf)
library(terra)
library(rnaturalearth)
library(tidyquant)
library(amt)
set.seed(0902)

#load cleaned data (pre SSM fitting for blu, mako, mako)
blu <- readRDS("data/loc_data/processed/pre_ssm/blu_dat.rds") %>% select(x = lon, y = lat, t = date, id = id) 
mako <- readRDS("data/loc_data/processed/pre_ssm/mako_dat.rds") %>% select(x = lon, y = lat, t = date, id = id) 

#make tracks
blu_track <- make_track(blu, .x = x, .y = y, .t = t, id = id, crs = 4326) %>% transform_coords(5070)
summarize_sampling_rate_many(blu_track, time_unit = "day", c("id")) %>% summarise(mean = mean(mean)) #2.4

mako_track <- make_track(mako, .x = x, .y = y, .t = t, id = id, crs = 4326) %>% transform_coords(5070)
summarize_sampling_rate_many(mako_track, time_unit = "day", c("id")) %>% summarise(mean = mean(mean)) #5.2

#resample tracks
#blue sharks
blu_track_resamp <- blu_track %>% nest(data = -"id") %>% mutate(steps = map(data, function(x) 
    x %>% track_resample(rate = days(10), tolerance = days(1)) %>% filter_min_n_burst(min_n = 3) %>% steps_by_burst()))

blu_track_resamp |> select(id, steps) |> unnest(cols = steps) |> 
  ggplot(aes(sl_/1000, fill = factor(id))) + geom_density(alpha = 0.4) + xlab("step length (km)") + theme_bw()
blu_track_resamp |> select(id, steps) |> unnest(cols = steps) |> summarise(mean_step_km = mean(sl_, na.rm = TRUE)/1000) 

#mako sharks
mako_track_resamp <- mako_track %>% nest(data = -"id") %>% mutate(steps = map(data, function(x) 
    x %>% track_resample(rate = days(10), tolerance = days(1)) %>% filter_min_n_burst(min_n = 3) %>% steps_by_burst()))

mako_track_resamp |> select(id, steps) |> unnest(cols = steps) |> 
  ggplot(aes(sl_/1000, fill = factor(id))) + geom_density(alpha = 0.4) + xlab("step length (km)") + theme_bw()
mako_track_resamp |> select(id, steps) |> unnest(cols = steps) |> summarise(mean_step_km = mean(sl_, na.rm = TRUE)/1000) 


# add random steps 
#blue sharks
blu_list <- blu %>% nest(-id) 
blu_list <- blu_list %>%
  mutate(trk = lapply(data, function(d){
    make_track(d, x, y, t, 
               crs = 4326) %>%
              transform_coords(5070)
  }))

  #view sampling rate summary stats by tag id
blu_list %>% mutate(sr = lapply(trk, summarize_sampling_rate)) %>%
  select(id, sr) %>% unnest() %>% print(n = 30)

  #resample and generate random steps -- add safeguards for step and random step generation due to burts with low n causing previous code to fail. Removes 3 IDs with low sample sizes.
make_steps <- possibly(function(x) {
  x %>%
    track_resample(rate = days(10), tolerance = days(1)) %>%
    filter_min_n_burst(min_n = 3) %>%
    steps_by_burst()
}, otherwise = NULL)

make_pseudo <- possibly(function(x) random_steps(x, n = 10), otherwise = NULL)

blu_pres_abs <- blu_list %>%
  mutate(steps = map(trk, make_steps)) %>%
  filter(!map_lgl(steps, is.null)) %>%
  mutate(pseudo = map(steps, make_pseudo)) %>%
  filter(!map_lgl(pseudo, is.null)) %>%
  select(id, pseudo) %>%
  unnest(pseudo)

blu_check <- blu_list %>%
  mutate(steps  = map(trk, make_steps),
         pseudo = map(steps, ~ if (is.null(.x)) NULL else make_pseudo(.x)))

blu_check %>% filter(map_lgl(pseudo, is.null)) %>% pull(id)

saveRDS(blu_pres_abs, here("data/loc_data/processed/ssf_pa/blu_pres_abs_10days.rds"))


#mako sharks
 #make tracks
mako_list <- mako %>% nest(-id) 
mako_list <- mako_list %>%
  mutate(trk = lapply(data, function(d){
    make_track(d, x, y, t, 
               crs = 4326) %>%
              transform_coords(5070)
  }))

  #view sampling rate summary stats by tag id
mako_list %>% mutate(sr = lapply(trk, summarize_sampling_rate)) %>%
  select(id, sr) %>% unnest() %>% print(n = 30)

  #resample and generate random steps -- add safeguards for step and random step generation due to burts with low n causing previous code to fail. Removes 3 IDs with low sample sizes.
make_steps <- possibly(function(x) {
  x %>%
    track_resample(rate = days(10), tolerance = days(1)) %>%
    filter_min_n_burst(min_n = 3) %>%
    steps_by_burst()
}, otherwise = NULL)

make_pseudo <- possibly(function(x) random_steps(x, n = 10), otherwise = NULL)

mako_pres_abs <- mako_list %>%
  mutate(steps = map(trk, make_steps)) %>%
  filter(!map_lgl(steps, is.null)) %>%
  mutate(pseudo = map(steps, make_pseudo)) %>%
  filter(!map_lgl(pseudo, is.null)) %>%
  select(id, pseudo) %>%
  unnest(pseudo)

mako_check <- mako_list %>%
  mutate(steps  = map(trk, make_steps),
         pseudo = map(steps, ~ if (is.null(.x)) NULL else make_pseudo(.x)))

mako_check %>% filter(map_lgl(pseudo, is.null)) %>% pull(id)

saveRDS(mako_pres_abs, here("data/loc_data/processed/ssf_pa/mako_pres_abs_10days.rds"))
