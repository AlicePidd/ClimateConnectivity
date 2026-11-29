# Summary statistics and latitudinal profiles of climate velocity drivers (Chapter 3, new results section / Figure 3.1d)

  # For each SSP-term combo (and the recent-past), computes per grid cell:
    # ang = circular mean direction of climate velocity across ESMs (°, clockwise from north)
    # R = inter-model agreement in direction, calculated as mean resultant length (0-1), 
    # mag = ensemble median climate velocity (km decade-1)
    # grad = ensemble median spatial SST gradient (°C km-1), from spatGrad on each ESM's period-mean SST (climatology)

  # Outputs:
    # 1. Table of EEZ summary statistics for the results text (saved as .csv)
    # 2. Latitudinal profiles (median per 1° latitude within the EEZ) of velocity, SST gradient and R, for the mid-term under all SSPs, with the recent past for reference (panel d)
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"
  

  
# Folders ----------------------------------------------------------------------
  
  in_fol <- make_folder(disk, metric, "0_VoCC_mag_layers") 
  o_fol <- make_folder(disk, metric, "20_VoCCAng_calc/panel_stats")
  plot_fol <- make_folder(disk, metric, "21_VoCCAng_plot/panel_stats")
  
  
# Settings ---------------------------------------------------------------------
  
  thin_every <- 4 # 4 x 0.25° = one arrow per 1°
  arrow_len  <- 0.6 # arrow length in degrees
  add_isotherms <- FALSE # set FALSE for direction only

  mag_mult <- 10 # For if need to make decadal

  
  

# File table -------------------------------------------------------------------

  file_df <- tibble(f = dir(in_fol, full.names = TRUE) %>%
                      str_subset(., "present", negate = TRUE) %>%
                      str_subset(., "CESM2-WACCM", negate = TRUE)) %>%
    mutate(base = basename(f),
           esm  = str_split_i(base, "_", 3),
           ssp  = str_split_i(base, "_", 4),
           term = str_extract(base, "recent_past|near_term|mid_term|intermediate_term|long_term") %>%
             str_remove("_past|_term")) # Short names to match term_list
  
  # Checking ESMs per SSP-term combo (methods say 11) and that no term is NA
  file_df %>% count(ssp, term) %>% print(n = 20) # Yep, 11. Excluding CESM2-WACCM

  
  

# Ensemble direction for a set of files ----------------------------------------
  # Angles can't be averaged directly (mean of 350° and 10° is not 180°), so have to av the sin and cos across ESMs and convert back (circular mean).

ens_direction <- function(fs) {
    rs <- map(fs, ~ readRDS(.x) %>%
                crop(e1) %>%
                mask(land_mask))

    rad <- rast(map(rs, ~ .x[["voccAng"]] * pi / 180))
    s <- app(sin(rad), mean, na.rm = TRUE)
    c_ <- app(cos(rad), mean, na.rm = TRUE)
    ang <- (atan2(s, c_) * 180 / pi) %% 360
    clim <- app(rast(map(rs, ~ .x[["climatology"]])), median, na.rm = TRUE)
    grad <- app(rast(map(rs, ~ spatGrad(.x[["climatology"]])[[1]])), median, na.rm = TRUE)  # °C/km
    
    out <- c(ang, clim, grad)
    names(out) <- c("ang", "climatology", "grad")
    out
  }
  
  


# Compute all ensembles first (so colour limits can be shared) -----------------

  # Recent past: historical runs are identical across SSPs, so use one file per ESM
  recent_files <- file_df %>%
    filter(term == "recent") %>%
    distinct(esm, .keep_all = TRUE) %>%
    pull(f)
  
  combos <- file_df %>%
    filter(term != "recent") %>%
    distinct(ssp, term) %>%
    arrange(ssp, factor(term, levels = term_list))
  
  plot_df <- bind_rows(tibble(ssp = NA_character_, term = "recent"), combos) %>%
    mutate(files = map2(ssp, term, function(s, t) {
      if (t == "recent") recent_files else file_df %>% filter(ssp == s, term == t) %>% pull(f)
    }))
  
  tic()
  plot_df <- plot_df %>%
    mutate(r = map(files, ens_direction))
  toc()
  
  map_int(plot_df$r, nlyr) # Should all be 3

  
  plot_df$r[[1]]                     # names should be ang, climatology, grad
  minmax(plot_df$r[[1]][["grad"]])   # expect roughly 0.00001 to 0.03 °C/km
  plot(log10(plot_df$r[[1]][["grad"]]))
  
  
  # Shared colour limits ---------------------------------------------------------
  # Full SST range within the EEZ across all panels, so the same colour means the same temperature everywhere
  # (warming through time then shows as colours shifting between panels)
  
  grad_lims <- plot_df$r %>%
    map(~ .x[["grad"]] %>% mask(eez_shp) %>% values(na.rm = TRUE) * 100) %>%
    unlist() %>%
    quantile(c(0.05, 0.95))
  grad_lims
  
  grad_breaks <- c(0, 0.1, 0.2, 0.5, 1, 2, Inf)            # °C per 100 km
  grad_labels <- c("< 0.1", "0.1–0.2", "0.2–0.5", "0.5–1", "1–2", "> 2")
  

  
  
# Plot -------------------------------------------------------------------------

  # Cool-to-warm SST palette (no white end, so it stays distinct from white land)
  # sst_pal <- c("#3A7BD5", "#2BA8DE", "#7DDEC7", "#FFE066", "#F5A300", "#D2550A")
  grad_bin_pal <- c("#DDE8FF", "#B3CCFF", "#80A8FF", "#4D85FF", "#2463F0", "#1A4BC7")
  # grad_bin_pal <- c("#FFE9B8", "#FFD27A", "#FFB23D", "#F28A1A", "#D9600F", "#A8380B")
  # grad_bin_pal <- c("#E6F0E0", "#C2DDB4", "#93C285", "#64A460", "#3F8546", "#28522C")
  # grad_bin_pal <- scico::scico(length(grad_labels), palette = "oslo",
  #                              begin = 0.1, end = 0.85, direction = -1)
  
  grad_bin_pal <- cmocean::cmocean("deep", start = 0.15, end = 0.85, direction = 1)(length(grad_labels))
  

  
  plot_direction <- function(r, title) {
    df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
    
    arrows <- df %>%
      filter(round((x - min(x)) / 0.25) %% thin_every == 0,
             round((y - min(y)) / 0.25) %% thin_every == 0) %>%
      mutate(rad = ang * pi / 180,
             dx  = arrow_len * sin(rad),   # assumes angle clockwise from north (0 = N, 90 = E)
             dy  = arrow_len * cos(rad))
    
    p <- ggplot() +
      # geom_tile(data = df %>% mutate(g = cut(grad * 100, grad_breaks, labels = grad_labels)), # Binned
      #           aes(x, y, fill = g), width = 0.25, height = 0.25) +
      # scale_fill_manual(values = set_names(grad_bin_pal, grad_labels),
      #                   drop = FALSE, name = "SST gradient\n(°C per 100 km)")
      
      geom_tile(data = df, aes(x, y, fill = grad * 100), # °C per 100 km
                width = 0.25, height = 0.25) +
      scale_fill_gradientn(colours = grad_bin_pal, trans = "log10", # Continuous on a log scale
                           limits = grad_lims, oob = scales::squish,
                           labels = scales::label_number(accuracy = 0.0001),
                           name = "SST gradient\n(°C 100 km-1)")
    
    if (add_isotherms) {
      p <- p + geom_contour(data = df, aes(x, y, z = climatology),
                            colour = "white", binwidth = 2, linewidth = 0.15)
    }
    
    p +
      geom_sf(data = oceania_stanford_shp, fill = "white", colour = NA) +
      geom_sf(data = eez_shp, fill = NA, colour = "black", linewidth = 0.25) +
      geom_segment(data = arrows,
                   aes(x = x, y = y, xend = x + dx, yend = y + dy),
                   arrow = arrow(length = unit(0.06, "cm")), linewidth = 0.125) +
      coord_sf(xlim = c(105, 175), ylim = c(-50, -5)) +
      theme_void(base_size = 10) +
      labs(title = title)
  }
  



# Run --------------------------------------------------------------------------
  
  plot_direction(plot_df$r[[1]], term_labels[["recent"]]) # Check the recent past on screen first
  
  pwalk(list(plot_df$ssp, plot_df$term, plot_df$r), function(s, t, r) {
    title <- if (t == "recent") term_labels[[t]] else paste0(ssp_labels[[s]], ", ", term_labels[[t]])
    fname <- if (t == "recent") "vocc_direction_NOMPAs_sst-grad_cont_deep_recent.pdf" else paste0("vocc_direction_NOMPAs_sst-grad_cont_deep_", s, "_", t, ".pdf")
    message("Plotting: ", title)
    ggsave(file.path(o_fol, fname), plot_direction(r, title), width = 7, height = 5)
  })
  
  beep(2)
  

  
