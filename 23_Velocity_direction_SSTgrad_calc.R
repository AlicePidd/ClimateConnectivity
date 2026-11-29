# Calculating ensemble direction of climate velocity and spatial SST gradient (Chapter 3, E1 comment 5)
  # For each panel (recent past + each SSP-term combo), saves a 2-layer raster:
    # ang  = circular mean direction of climate velocity across ESMs (°, clockwise from north)
    # grad = ensemble median spatial SST gradient (°C km-1), from spatGrad on each ESM's period-mean SST (climatology)
  # Needs the VoCC functions (spatGrad) sourced
    # Written by Alice Pidd, Nov 2026


# Helpers ----------------------------------------------------------------------

  source("Helpers.R")
  metric <- "VoCCtracers"



# Folders ----------------------------------------------------------------------

  in_fol <- make_folder(disk, metric, "0_VoCC_mag_layers")
  o_fol  <- make_folder(disk, metric, "20_VoCCAng_calc/sst_grad")

  
  
  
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

  # Recent past: historical runs are identical across SSPs, so use one file per ESM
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

  # Circular mean direction across ESMs
    # Angles can't be averaged directly (mean of 350° and 10° is not 180°), so average the sin and cos across ESMs and convert back.
  ens_angle <- function(rs) {
    rad <- rast(map(rs, ~ .x[["voccAng"]] * pi / 180))
    s  <- app(sin(rad), mean, na.rm = TRUE)
    c_ <- app(cos(rad), mean, na.rm = TRUE)
    (atan2(s, c_) * 180 / pi) %% 360
  }

  # Direction and median SST gradient for one panel
  calc_grad <- function(fs) {
    rs   <- read_esms(fs)
    ang  <- ens_angle(rs)
    grad <- app(rast(map(rs, ~ spatGrad(.x[["climatology"]])[[1]])), median, na.rm = TRUE) # °C/km
    out  <- c(ang, grad)
    names(out) <- c("ang", "grad")
    out
  }

  
  
# Run and save -----------------------------------------------------------------

  tic()
  pwalk(list(run_df$files, run_df$tag), function(fs, tg) {
    message("Calculating: grad ", tg)
    saveRDS(calc_grad(fs), file.path(o_fol, paste0("vocc_direction_SSTgrad_", tg, ".RDS")))
  })
  toc()

  beep(2)
  