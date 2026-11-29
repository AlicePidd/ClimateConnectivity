# Plotting ensemble direction of climate velocity on top of inter-model agreement in direction (Chapter 3, Supp figure for E1, comment 5)
  # Reads the panels saved by 21_ESMagreement_calc.R (ang = circular mean direction, R = mean resultant length)
  # Plots arrows (direction) over R (0-1), representing how closely the ESMs agree on direction in each cell
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  in_fol <- make_folder(disk, metric, "20_VoCCAng_calc/R_ESMagreement")
  o_fol <- make_folder(disk, metric, "21_VoCCAng_plot/R_ESMagreement")



# Settings ---------------------------------------------------------------------

  thin_every <- 4 # 4 x 0.25° = one arrow per 1°
  arrow_len  <- 0.6 # arrow length in degrees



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
  
  # R is always 0-1, so no shared colour limits needed



# Summary stats ----------------------------------------------------------------

  plot_df %>%
    mutate(stats = map(r, ~ .x[["R"]] %>%
                         mask(eez_shp) %>% # only get stats for EEZ values
                         values(na.rm = TRUE) %>%
                         { tibble(p05 = quantile(., 0.05),
                                  median = median(.),
                                  p95 = quantile(., 0.95),
                                  prop_gt05 = mean(. > 0.5),   # ~Rayleigh p < 0.05 for n = 11 ESMs
                                  prop_gt075 = mean(. > 0.75))
                         })) %>%
    dplyr::select(ssp, term, stats) %>%
    unnest(stats)
  
  
  
# Plot function ----------------------------------------------------------------

  # R_pal <- c("#F0F9F7", "#7DDEC7", "#2BA8DE", "#0372C7", "#192E84")
  # R_pal <- c("#E6F0E0", "#C2DDB4", "#93C285", "#64A460", "#3F8546")
  # R_pal <- c("#E3E9EF", "#BFCCD9", "#93A8BE", "#6A86A3", "#4A6888")
  # R_pal <- c("#F5E9C8", "#FFD24D", "#FFBE1A", "#F2A500", "#D98C00")
  # R_pal <- c("#9FC2FF", "#6A9BFF", "#3C74F5", "#1F55E0", "#173FB8")
  # R_pal <- colorRampPalette(c("#F5E9C8", "#D98C00"))(10) # Not bad
  
  plot_R <- function(r, title) {
    df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
    arrows <- df %>%
      filter(round((x - min(x)) / 0.25) %% thin_every == 0,
             round((y - min(y)) / 0.25) %% thin_every == 0) %>%
      mutate(rad = ang * pi / 180,
             dx  = arrow_len * sin(rad),
             dy  = arrow_len * cos(rad))

    ggplot() +
      geom_tile(data = df, aes(x, y, fill = R), width = 0.25, height = 0.25) +
      scico::scale_fill_scico(palette = "nuuk", begin = 0.15, end = 1, direction = -1,
                              limits = c(0, 1), breaks = seq(0, 1, 0.25),
                              name = "ESM agreement\nin velocity\ndirection\n(mean resultant\nlength)") +
      # scale_fill_gradientn(colours = R_pal, limits = c(0, 1),
      #                      breaks = seq(0, 1, 0.25),
      #                      name = "ESM agreement\nin direction (R)") +
      # scale_fill_gradientn(colours = cmocean::cmocean("haline")(100)[30:100],
      #                      limits = c(0, 1), breaks = seq(0, 1, 0.25),
      #                      name = "ESM agreement\nin direction (R)") +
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

  plot_R(plot_df$r[[1]], make_title(plot_df$ssp[1], plot_df$term[1])) # Check the recent past on screen first

  pwalk(list(plot_df$ssp, plot_df$term, plot_df$tag, plot_df$r), function(s, t, tg, r) {
    message("Plotting: ", make_title(s, t))
    fname <- if (t == "recent") paste0(tg, "_nuuk_recent.pdf") else paste0(tg, "_nuuk_", s, "_", t, ".pdf")
    ggsave(file.path(o_fol, fname),
           plot_R(r, make_title(s, t)), width = 7, height = 5)
  })

  beep(2)

