# Plotting ensemble direction of climate velocity on top of the spatial gradient in SST (Chapter 3, Supp figure for E1, comment 5)
  # Reads the panels saved by 23_sstGrad_calc.R (ang = circular mean direction, grad = ensemble median SST gradient, °C km-1)
  # Plots arrows (direction) over the SST gradient (°C per 100 km), continuous on a log colour scale or binned
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  in_fol <- make_folder(disk, metric, "20_VoCCAng_calc/sst_grad")
  o_fol <- make_folder(disk, metric, "21_VoCCAng_plot/sst_grad")



# Settings ---------------------------------------------------------------------

  thin_every <- 4 # 4 x 0.25° = one arrow per 1°
  arrow_len  <- 0.6 # arrow length in degrees

  binned <- TRUE # TRUE for binned classes (0.1, 0.2, 0.5, 1, 2), FALSE for continuous log colour scale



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



# Shared colour limits / bins --------------------------------------------------
  # Continuous: 'global' 5th-95th percentiles of values within the EEZ, across all panels (°C per 100 km)
  # Binned: fixed 1-2-5 breaks (roughly log-spaced)

  grad_lims <- plot_df$r %>%
    map(~ (.x[["grad"]] * 100) %>% mask(eez_shp) %>% values(na.rm = TRUE)) %>%
    unlist() %>%
    quantile(c(0.05, 0.95))
  grad_lims

  grad_breaks <- c(0, 0.1, 0.2, 0.5, 1, 2, Inf)
  grad_labels <- c("< 0.1", "0.1–0.2", "0.2–0.5", "0.5–1", "1–2", "> 2")

  
  
  
# Summary stats ----------------------------------------------------------------

  plot_df %>%
    mutate(stats = map(r, ~ (.x[["grad"]] * 100) %>% # °C per 100 km
                         mask(eez_shp) %>% # only get stats for EEZ values
                         values(na.rm = TRUE) %>%
                         { tibble(p05 = quantile(., 0.05),
                                  median = median(.),
                                  p95 = quantile(., 0.95))
                         })) %>%
    dplyr::select(ssp, term, stats) %>%
    unnest(stats)



# Plot function ----------------------------------------------------------------

  grad_pal <- cmocean::cmocean("deep", start = 0.15, end = 0.85, direction = 1)(length(grad_labels))
  # grad_pal <- c("#DDE8FF", "#B3CCFF", "#80A8FF", "#4D85FF", "#2463F0", "#1A4BC7")


  plot_grad <- function(r, title) {
    df <- as.data.frame(r, xy = TRUE, na.rm = TRUE) %>%
      mutate(grad100 = grad * 100, # °C per 100 km
             g = cut(grad100, grad_breaks, labels = grad_labels))
    arrows <- df %>%
      filter(round((x - min(x)) / 0.25) %% thin_every == 0,
             round((y - min(y)) / 0.25) %% thin_every == 0) %>%
      mutate(rad = ang * pi / 180,
             dx  = arrow_len * sin(rad),
             dy  = arrow_len * cos(rad))

    fill_layers <- if (binned) {
      list(geom_tile(data = df, aes(x, y, fill = g), width = 0.25, height = 0.25),
           scale_fill_manual(values = set_names(grad_pal, grad_labels), drop = FALSE,
                             name = expression("SST gradient (°C 100 km"^-1*")")))
    } else {
      list(geom_tile(data = df, aes(x, y, fill = grad100), width = 0.25, height = 0.25),
           scale_fill_gradientn(colours = grad_pal, trans = "log10", # continuous on a log scale
                                limits = grad_lims, oob = scales::squish,
                                name = expression("SST gradient (°C 100 km"^-1*")")))
    }

    ggplot() +
      fill_layers +
      # geom_sf(data = mpa_shp, fill = "grey10", colour = NA, linewidth = NA, alpha = 0.23) + # no MPAs
      geom_sf(data = oceania_stanford_shp, fill = "white", colour = NA) +
      geom_sf(data = eez_shp, fill = NA, colour = "black", linewidth = 0.25) +
      geom_segment(data = arrows,
                   aes(x = x, y = y, xend = x + dx, yend = y + dy),
                   arrow = arrow(length = unit(0.06, "cm")), linewidth = 0.125) +
      coord_sf(xlim = c(105, 175), ylim = c(-50, -5)) +
      theme_void(base_size = 10) +
      labs(title = title)
  }


  make_title <- function(s, t) {
    if (t == "recent") term_labels[[t]] else paste0(ssp_labels[[s]], ", ", term_labels[[t]])
  }




# Run --------------------------------------------------------------------------

  plot_grad(plot_df$r[[1]], make_title(plot_df$ssp[1], plot_df$term[1])) # Check the recent past on screen first

  suffix <- if (binned) "_binned_" else "_cont_"

  pwalk(list(plot_df$ssp, plot_df$term, plot_df$tag, plot_df$r), function(s, t, tg, r) {
    message("Plotting: ", make_title(s, t))
    fname <- if (t == "recent") paste0(tg, suffix, "recent.pdf") else paste0(tg, suffix, s, "_", t, ".pdf")
    ggsave(file.path(o_fol, fname),
           plot_grad(r, make_title(s, t)), width = 7, height = 5)
  })

  beep(2)
  
  