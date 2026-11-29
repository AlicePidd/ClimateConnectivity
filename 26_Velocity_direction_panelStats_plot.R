# Latitudinal profiles of SST gradient, climate velocity and ESM agreement (Chapter 3, in-text figure panel d)
  # Reads the profiles saved by 25_panelStats_calc.R
  # Median per 1° latitude within the EEZ for one term under all SSPs (IQR across grid cells as ribbons),
  # with the recent past as a dashed line
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  in_fol <- make_folder(disk, metric, "20_VoCCAng_calc/panel_stats")
  o_fol <- make_folder(disk, metric, "21_VoCCAng_plot/panel_stats")



# Settings ---------------------------------------------------------------------

  focal_term <- "mid" # Term shown in the profiles



# Read saved profiles ----------------------------------------------------------

  lat_df <- readRDS(dir(in_fol, pattern = "lat_profiles", full.names = TRUE)) %>%
    filter(term %in% c("recent", focal_term)) %>%
    mutate(var = factor(var, levels = c("grad100", "mag", "R"),   # same order as panels a-c
                        labels = c("SST gradient\n(°C 100 km⁻¹)",
                                   "Climate velocity magnitude\n(km decade⁻¹)",
                                   "ESM agreement\n(mean resultant length)")))



# Plot function ----------------------------------------------------------------

  plot_lat_profiles <- function(lat_df, title) {
    future_df <- lat_df %>% filter(term != "recent")
    recent_df <- lat_df %>% filter(term == "recent")

    ggplot() +
      geom_ribbon(data = future_df,
                  aes(y = lat_band, 
                      xmin = q25, xmax = q75, 
                      fill = ssp),
                  alpha = 0.09, orientation = "y") +
      geom_path(data = recent_df, 
                aes(x = med, 
                    y = lat_band),
                colour = "grey30", linetype = "dashed", linewidth = 0.4) +
      geom_path(data = future_df, 
                aes(x = med, 
                    y = lat_band, 
                    colour = ssp), 
                linewidth = 0.3) +
      facet_wrap(~ var, nrow = 1, scales = "free_x") +
      scale_colour_manual(values = IPCC_pal, labels = ssp_labels, name = NULL) +
      scale_fill_manual(values = IPCC_pal, labels = ssp_labels, name = NULL) +
      scale_y_continuous(breaks = seq(-45, -10, 5),
                         labels = function(x) paste0(abs(x), "°S")) +
      labs(x = NULL, y = NULL, title = title) +
      theme_classic(base_size = 5) +
      theme(legend.position = "bottom",
            strip.background = element_blank(),
            strip.text = element_text(size = 8),
            panel.spacing = unit(0.8, "lines"))
  }



# Run --------------------------------------------------------------------------

  p_lat <- plot_lat_profiles(lat_df, paste0(term_labels[[focal_term]], " (dashed: recent past, 1995–2014)"))
  p_lat

  ggsave(paste0(o_fol, "/vocc_direction_lat_profiles_", focal_term, ".pdf"),
         p_lat, width = 5, height = 6)

  beep(2)
