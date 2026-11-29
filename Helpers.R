# Helper functions: Climate connectivity
	# For working with climate velocity trajectories
  	# Written by Alice Pidd, Feb 2025


# Packages and disk set --------------------------------------------------------

pacman::p_load(terra, sf, tidyverse, tidyterra, tmap, purrr, furrr, parallel, tictoc, beepr, gplots, stats, ggrepel, igraph, scales, svglite, scico,, ggridges, cmocean)

disk <- "/Volumes/AliceShield/conn_data"




# Functions --------------------------------------------------------------------
  
  ## To make folders at start of each script --------------------
  
  	make_folder <- function(d, m, fol_dir_name) {
  	  
  	  folder_path <- file.path(paste0(d, "/", m, "/", fol_dir_name))
  	  if (!dir.exists(folder_path)) {
  	    dir.create(folder_path, recursive = TRUE)
  	    message("✅ Folder created: ", folder_path)
  	  } else {
  	    message("📂 Folder already exists: ", folder_path)
  	  }
  	  return(folder_path)
  	}
	

  ## Shapefiles - get, transform projection, crop --------------------

  	get_shps <- function(shp_dir){
  	  shp <- st_read(shp_dir) %>%
  	    sf::st_transform(4326) %>%
  	    sf::st_crop(ext(base_r))
  	}



  
# Source folders, shapefiles, and helper files ---------------------------------

  ## Folders --------------------
  	
    shps_fol <- make_folder(disk, "", "shapefiles")
    helper_fol <- make_folder(disk, "VoCCtracers", "_helpers")
    mask_fol <- make_folder(disk, "", "masks")
    fns_fol <- make_folder(disk, "", "_terra_vocc")
    
  ## Shapefiles --------------------
    
    e1 <- ext(105, 175, -50, -5) # EXTENT WITHOUT COCOS KEELING/XMAS ISLAND
    base_r <- rast(ext = e1, res = 0.125, crs = "EPSG:4326") 
    
    aus_detailed_shp <- readRDS(paste0(shps_fol, "/aus_shapefile_detailed.RDS")) # Very detailed! Includes all islands offshore!
    oceania_stanford_shp <- readRDS(paste0(shps_fol, "/oceania_shapefile.RDS"))
    eez_shp <- readRDS(paste0(shps_fol, "/EEZ_shapefile.RDS"))
    mpa_shp <- readRDS(paste0(shps_fol, "/mpas_joined_shapefile_newarea.RDS"))
    
    reez <- terra::rasterize(eez_shp, base_r) # Base raster for EEZ, land not masked out
    rmpa <- terra::rasterize(mpa_shp, base_r, touches = TRUE) # Base raster for all MPAs, including GBR, land masked out
    # raus <- terra::rasterize(aus_detailed_shp, base_r, touches = TRUE)
    
    land_mask <- readRDS(paste0(mask_fol, "/mask.RDS"))
    
    
  ## Helper files --------------------
    
    base_grid <- readRDS(paste0(shps_fol, "/base_polygonsf_grid_ID.RDS"))
    mpa_ranges <- readRDS(paste0(helper_fol, "/MPA_ID_by_network.RDS"))
    network_mpas <- readRDS(paste0(helper_fol, "/MPA_ID_by_network.RDS"))
  
  
  ## Source VoCC functions (terra versions) --------------------
  
    fns <- dir(fns_fol, full.names = TRUE)
    walk(fns, \(f) source(f, local = globalenv()))
    
  
  
# Lists ------------------------------------------------------------------------
  
  ssp_list <- c("ssp126", "ssp245", "ssp370", "ssp585")
  term_list <- c("recent", "near", "mid", "intermediate", "long")

  
  # Labels named by term_list (recent, near, mid, intermediate, long)
  term_labels <- set_names(c("Recent past (1995–2014)",
                             "Near-term (2021–2040)",
                             "Mid-term (2041–2060)",
                             "Intermediate-term (2061–2080)",
                             "Long-term (2081–2100)"),
                           term_list)
  
  ssp_labels <- c(ssp126 = "SSP1–2.6", ssp245 = "SSP2–4.5",
                  ssp370 = "SSP3–7.0", ssp585 = "SSP5–8.5")



# Palettes ---------------------------------------------------------------------

  distmatrix_pal <- c("grey96", rev(scico(99, palette = "navia"))) # Script 5
  
  hexpal <- c("#001219", "#005F73", "#0a9396", "#94d2bd", "#e9d8a6", "#ee9b00", "#ca6702", "#ae2012", "#9b2226") # Script 7
  
  restime_geoplot_pal <- c("#005F73", "#0a9396", "#94d2bd", "white") # Script 9
  
  IPCC_pal <- c("ssp126" = rgb(0, 52, 102, maxColorValue = 255), # Script 11
                "ssp245" = rgb(112, 160, 205, maxColorValue = 255), 
                "ssp370" = rgb(196, 121, 0, maxColorValue = 255), 
                "ssp585" = rgb(153, 0, 2, maxColorValue = 255))
  
  freq_colours <- c("1" = "#FFEAB0", "2" = "#E77C24", "3" = "#B00F00", "4" = "#6F000D") # Script 14 
  # freq_colours <- c("1" = "#E7E9BA", "2" = "#57cc99", "3" = "#35A0AC", "4" = "#005073")
  
  heatpal <- c("#001219", "#005F73", "#0a9396", "#94d2bd", "#e9d8a6", "#ee9b00", "#ca6702", "#ae2012", "#9b2226") # Script 16
  # heatpal <- ltc("heatmap", 100, "continuous") 
  # heatpal1 <- c("#01425C", "#005F73", "#0a9396", "#94d2bd", "#e9d8a6", "#ee9b00", "#ca6702", "#C83022", "#9b2226")
  
  # blueyellow_pal <- c("#32247C", "#294AD1", "#256FCF", "#1E92C2", "#21A7A5", "#52B47F", "#9DB561", "#F8B844", "#F7C93C")
  
  blueyellow_pal1 <- c("#2D349F", "#2849CC", "#2BA8DE", "#7DDEC7", "#6CC66E", "#C0CF55", "#FFD633", "#FFC300", "#EE9B00")
  

