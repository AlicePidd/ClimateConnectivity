# Plotting ensemble direction of climate velocity on top of magnitude of velocity (Chapter 3, Supp figure for E1, comment 5)
  # For each SSP-term combo, calculates the circular mean of voccAng across ESMs per 1° grid cell, plotted as arrows
  # Computes also the 0-1 measure of how closely the ESMs agree on direction in each cell
  # Computes the ensemble median climatology to plot over.
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"
  

  
# Folders ----------------------------------------------------------------------
  
  in_fol <- make_folder(disk, metric, "20_VoCCAng_calc/mag")
  o_fol <- make_folder(disk, metric, "21_VoCCAng_plot/mag")

  
  
# Settings ---------------------------------------------------------------------
  
  thin_every <- 4 # 4 x 0.25° = one arrow per 1°
  arrow_len  <- 0.6 # arrow length in degrees

  mag_mult <- 10 # For if need to make decadal (10) or annual (1)
  

 
# Read saved panels ------------------------------------------------------------

  plot_df <- tibble(f = dir(in_fol, full.names = TRUE)) %>%
    mutate(base = basename(f) %>% str_remove(., ".RDS"),
           ssp  = str_split_i(base, "_", 4),
           term = coalesce(str_split_i(base, "_", 5), ssp),   # recent past has no 5th part, so term = "recent"
           tag  = base %>% str_remove(paste0(ssp, "_")) %>% str_remove(paste0("_", term)),
           ssp = na_if(ssp, "recent"),
           r = map(f, readRDS)) %>%
    arrange(!is.na(ssp), ssp, factor(term, levels = term_list)) %>% # recent past first
    dplyr::select(-base)

  plot_df %>% dplyr::select(ssp, term) # 17 panels
  
  
  
# Shared colour limits ---------------------------------------------------------
  # Symmetric 'global' 5th-95th percentiles of values within the EEZ, across all panels, so 0 sits at the centre

  q <- plot_df$r %>%
    map(~ .x[["mag"]] %>% mask(eez_shp) %>% values(na.rm = TRUE)) %>%
    unlist() %>%
    quantile(c(0.05, 0.95))
  mag_lim <- max(abs(q))
  mag_lim # 211.4229

  
  
# Summary stats ----------------------------------------------------------------
  
  plot_df %>%
    mutate(stats = map(r, ~ .x[["mag"]] %>% 
                         mask(eez_shp) %>% # only get stats for EEZ values
                         values(na.rm = TRUE) %>%
                         { tibble(p05 = quantile(., 0.05), 
                                  median = median(.), 
                                  p95 = quantile(., 0.95),
                                  prop_neg = mean(. < 0)) 
                         })) %>%
    dplyr::select(ssp, term, stats) %>%
    unnest(stats)
  
  

# Plot function ----------------------------------------------------------------

  vel_pal <- c("#192E84", "#2849CC", "#2BA8DE", "#7DDEC7", "#E0E0E0",
               "#FFE066", "#F5A300", "#D2550A", "#8C1D0E")
  
  
  plot_mag <- function(r, title) {
    df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
    arrows <- df %>%
      filter(round((x - min(x)) / 0.25) %% thin_every == 0,
             round((y - min(y)) / 0.25) %% thin_every == 0) %>%
      mutate(rad = ang * pi / 180,
             dx  = arrow_len * sin(rad),
             dy  = arrow_len * cos(rad))

    #p <- 
      ggplot() +
      geom_tile(data = df %>% mutate(mag = pmax(pmin(mag, mag_lim), -mag_lim)),
                aes(x, y, fill = mag), width = 0.25, height = 0.25) +
      scale_fill_gradientn(colours = vel_pal, # grey (5th) sits at 0 because limits are symmetric
                           limits = c(-mag_lim, mag_lim),
                           name = expression("Climate velocity (km decade"^-1*")")) +
      # scico::scale_fill_scico(palette = "roma", direction = -1,
      #                         limits = c(-mag_lim, mag_lim),
      #                         name = expression("Climate velocity (km decade"^-1*")")) +
      # geom_sf(data = mpa_shp, fill = "grey10", colour = NA, linewidth = NA, alpha = 0.23) + # no MPAs
      geom_sf(data = oceania_stanford_shp, fill = "white", colour = NA) +
      geom_sf(data = eez_shp, fill = NA, colour = "black", linewidth = 0.25) +
      geom_segment(data = arrows,
                   aes(x = x, y = y, xend = x + dx, yend = y + dy),
                   arrow = arrow(length = unit(0.06, "cm")), linewidth = 0.125) +
      coord_sf(xlim = c(105, 175), ylim = c(-50, -5)) +
      theme_void(base_size = 10) +
      labs(title = title)
    
    # if (add_isotherms) {
    #   p <- p + geom_contour(data = df, aes(x, y, z = climatology),
    #                         colour = "white", binwidth = 2, linewidth = 0.25)
    # }
  }
  
  
  make_title <- function(s, t) {
    if (t == "recent") term_labels[[t]] else paste0(ssp_labels[[s]], ", ", term_labels[[t]])
  }
  



# Run --------------------------------------------------------------------------

  plot_mag(plot_df$r[[1]], make_title(plot_df$ssp[1], plot_df$term[1])) # Check the recent past on screen first

  pwalk(list(plot_df$ssp, plot_df$term, plot_df$tag, plot_df$r), function(s, t, tg, r) {
    message("Plotting: ", make_title(s, t))
    fname <- if (t == "recent") paste0(tg, "_heatpal_recent.pdf") else paste0(tg, "_heatpal_", s, "_", t, ".pdf")
    ggsave(file.path(o_fol, fname), plot_mag(r, make_title(s, t)), width = 7, height = 5)
    # ggsave(file.path(o_fol, paste0(tg, "_heatpal_", s, "_", t, ".pdf")),
    #        plot_mag(r, make_title(s, t)), width = 7, height = 5)
  })

  beep(2)
  
  