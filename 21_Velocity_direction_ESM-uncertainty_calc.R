# Calculating ensemble direction of climate velocity and inter-model agreement in direction (Chapter 3, E1 comment 5)
  # For each panel (recent past + each SSP-term combo), saves a 2-layer raster:
    # ang = circular mean direction of climate velocity across ESMs (°, clockwise from north)
    # R   = mean resultant length (0-1), inter-model agreement in direction
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  in_fol <- make_folder(disk, metric, "0_VoCC_mag_layers")
  o_fol  <- make_folder(disk, metric, "20_VoCCAng_calc/R_ESMagreement")



# File table -------------------------------------------------------------------

  file_df <- tibble(f = dir(in_fol, full.names = TRUE) %>%
                      str_subset(., "present", negate = TRUE) %>%
                      str_subset(., "CESM2-WACCM", negate = TRUE)) %>%
    mutate(base = basename(f),
           esm  = str_split_i(base, "_", 3),
           ssp  = str_split_i(base, "_", 4),
           term = str_extract(base, "recent_past|near_term|mid_term|intermediate_term|long_term") %>%
             str_remove("_past|_term")) # Short names to match term_list

  file_df %>% count(ssp, term) %>% print(n = 20) # Should be 11 ESMs per combo

  # Recent past - historical runs are identical across SSPs, so use one file per ESM
  recent_files <- file_df %>%
    filter(term == "recent") %>%
    distinct(esm, .keep_all = TRUE) %>%
    pull(f)

  combos <- file_df %>%
    filter(term != "recent") %>%
    distinct(ssp, term) %>%
    arrange(ssp, factor(term, levels = term_list))

  # One row per panel, with its ESM files and a tag for file names
  run_df <- bind_rows(tibble(ssp = NA_character_, term = "recent"), combos) %>%
    mutate(files = map2(ssp, term, function(s, t) {
             if (t == "recent") recent_files else file_df %>% filter(ssp == s, term == t) %>% pull(f)
           }),
           tag = if_else(term == "recent", "recent", paste0(ssp, "_", term)))



# Functions --------------------------------------------------------------------

  # Read, crop and mask the ESM files for one panel
  read_esms <- function(fs) {
    map(fs, ~ readRDS(.x) %>%
          crop(e1) %>%
          mask(land_mask))
  }

  # Circular mean direction and mean resultant length across ESMs for one panel
    # Angles can't be averaged directly (mean of 350° and 10° is not 180°), so average the sin and cos across ESMs and convert back.
    # R (0-1) = mean resultant length: 1 = all ESMs point the same way, ~0 = dispersed or opposing directions.
  calc_R <- function(fs) {
    rs  <- read_esms(fs)
    rad <- rast(map(rs, ~ .x[["voccAng"]] * pi / 180))
    s   <- app(sin(rad), mean, na.rm = TRUE)
    c_  <- app(cos(rad), mean, na.rm = TRUE)
    ang <- (atan2(s, c_) * 180 / pi) %% 360
    R   <- sqrt(s^2 + c_^2)
    out <- c(ang, R)
    names(out) <- c("ang", "R")
    out
  }



# Run and save -----------------------------------------------------------------

  tic()
  pwalk(list(run_df$files, run_df$tag), function(fs, tg) {
    message("Calculating: R ", tg)
    saveRDS(calc_R(fs), file.path(o_fol, paste0("vocc_direction_R_", tg, ".RDS")))
  })
  toc() # 21 sec on Alice's machine

  beep(2)