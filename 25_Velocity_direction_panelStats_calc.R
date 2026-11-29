# Summary statistics and latitudinal profiles of climate velocity, ESM agreement and SST gradient (Chapter 3, new results section and in-text figure)
  # Reads the panels saved by 19_voccMag_calc.R, 21_ESMagreement_calc.R and 23_sstGrad_calc.R (no recomputation from the ESM files)
  # Outputs:
    # 1. Table of EEZ summary statistics per SSP-term combo, for the results text (.csv)
    # 2. Latitudinal profiles (median and IQR per 1° latitude within the EEZ) of each metric (.RDS), plotted in 26_panelStats_plot.R
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  mag_fol  <- make_folder(disk, metric, "20_VoCCAng_calc/mag")
  R_fol    <- make_folder(disk, metric, "20_VoCCAng_calc/R_ESMagreement")
  grad_fol <- make_folder(disk, metric, "20_VoCCAng_calc/sst_grad")
  o_fol    <- make_folder(disk, metric, "20_VoCCAng_calc/panel_stats")



# Settings ---------------------------------------------------------------------

  # eez_v <- vect(eez_shp) # terra masks with a SpatVector
  eez_v <- eez_shp # terra masks with a SpatVector

  north_lat <- -20 # 'north' = north of 20°S
  south_lat <- -35 # 'south' = south of 35°S



# Functions --------------------------------------------------------------------

  # Read the saved panels from one folder, e.g. vocc_direction_mag_ssp370_intermediate.RDS
  read_panels <- function(in_fol) {
    tibble(f = dir(in_fol, full.names = TRUE)) %>%
      mutate(base = basename(f) %>% str_remove(., ".RDS"),
             ssp  = str_split_i(base, "_", 4),
             term = coalesce(str_split_i(base, "_", 5), ssp), # recent past has no 5th part, so term = "recent"
             ssp  = na_if(ssp, "recent"),
             r    = map(f, readRDS)) %>%
      dplyr::select(ssp, term, r)
  }

  # Grid cells within the EEZ as a data frame (x, y, ang, R, mag, grad)
  eez_cells <- function(r) {
    mask(r, eez_v) %>%
      as.data.frame(xy = TRUE, na.rm = TRUE) %>%
      mutate(grad100 = grad * 100) # °C per 100 km
  }

  # EEZ summary statistics for one SSP-term combo
  summarise_panel <- function(d) {
    tibble(
      n_cells       = nrow(d),
      # Climate velocity (km decade-1)
      mag_med = median(d$mag),
      mag_p05 = quantile(d$mag, 0.05),
      mag_p95 = quantile(d$mag, 0.95),
      mag_prop_neg = mean(d$mag < 0),
      mag_north = median(d$mag[d$y > north_lat]),
      mag_south = median(d$mag[d$y < south_lat]),
      # Direction
      prop_poleward = mean(d$ang >= 135 & d$ang <= 225), # within ±45° of south (angle clockwise from north)
      # ESM agreement in direction (mean resultant length)
      R_med = median(d$R),
      R_prop_gt05 = mean(d$R > 0.5),  # ~Rayleigh p < 0.05 for n = 11 ESMs
      R_prop_gt075 = mean(d$R > 0.75),
      R_north = median(d$R[d$y > north_lat]),
      R_south = median(d$R[d$y < south_lat]),
      # SST gradient (°C per 100 km)
      grad_med = median(d$grad100),
      grad_p05 = quantile(d$grad100, 0.05),
      grad_p95 = quantile(d$grad100, 0.95),
      grad_north = median(d$grad100[d$y > north_lat]),
      grad_south = median(d$grad100[d$y < south_lat]),
      # Relationship between SST gradient and velocity magnitude across grid cells
      rho_grad_mag = cor(d$grad100, abs(d$mag), method = "spearman")
    )
  }

  # Median and IQR across grid cells per 1° latitude band, for each metric
  lat_profile <- function(d) {
    d %>%
      # mutate(lat_band = floor(y) + 0.5) %>%
      mutate(lat_band = floor(y/2) * 2 + 1) %>%
      dplyr::select(lat_band, mag, R, grad100) %>%
      pivot_longer(-lat_band, names_to = "var", values_to = "value") %>%
      group_by(var, lat_band) %>%
      summarise(med = median(value, na.rm = TRUE),
                q25 = quantile(value, 0.25, na.rm = TRUE),
                q75 = quantile(value, 0.75, na.rm = TRUE),
                .groups = "drop")
  }



# Read and combine the saved panels --------------------------------------------
  # One row per SSP-term combo, with ang, R, mag and grad combined into one 4-layer raster

  stats_df <- read_panels(mag_fol) %>% rename(r_mag = r) %>%
    left_join(read_panels(R_fol) %>% rename(r_R = r), by = c("ssp", "term")) %>%
    left_join(read_panels(grad_fol) %>% rename(r_grad = r), by = c("ssp", "term")) %>%
    mutate(r = pmap(list(r_mag, r_R, r_grad), function(m, a, g) {
             c(a[["ang"]], a[["R"]], m[["mag"]], g[["grad"]])
           })) %>%
    dplyr::select(ssp, term, r) %>%
    arrange(!is.na(ssp), ssp, factor(term, levels = term_list)) # recent past first

  stats_df %>% dplyr::select(ssp, term) # 17 panels
  map_int(stats_df$r, nlyr) # Should all be 4 (ang, R, mag, grad)
  names(stats_df$r[[1]])    # Should be ang, R, mag, grad

  stats_df <- stats_df %>%
    mutate(d = map(r, eez_cells))



# 1. Summary statistics --------------------------------------------------------

  panel_stats <- stats_df %>%
    mutate(stats = map(d, summarise_panel)) %>%
    dplyr::select(ssp, term, stats) %>%
    unnest(stats)

  panel_stats %>% print(n = Inf, width = Inf)

  saveRDS(panel_stats, file.path(o_fol, "vocc_direction_panel_stats_EEZ.RDS"))



# 2. Latitudinal profiles ------------------------------------------------------
  # Saved for every SSP-term combo; 26_panelStats_plot.R chooses which term to plot

  lat_df <- stats_df %>%
    mutate(lat = map(d, lat_profile)) %>%
    dplyr::select(ssp, term, lat) %>%
    unnest(lat)

  saveRDS(lat_df, file.path(o_fol, "vocc_direction_lat_profiles.RDS"))

  beep(2)
