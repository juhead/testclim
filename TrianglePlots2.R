# This script creates Holdridge triangles and plots the density of pixels 
# classified as each HLZ over their respective hexagon. This script includes 
# functions that interate the plotting process over the 10 scenarios (legacy, 
# contemporary, and 8 future). 

library(terra); library(Ternary); library(MASS); library(fields)

# Creates function to load either a folder of single-month tifs (legacy and contemporary) 
# OR one stacked raster file (the future scenarios) depending on data format. 
load_stack <- function(path) {
  if (dir.exists(path)) {
    rast(list.files(path, pattern = "\\.tif$", full.names = TRUE))
  } else {
    rast(path)
  }
}

# Creates function to extract the pixels values from the temp and precip raster stacks.
# Also checks to make sure all scenarios have 12 layers (for each month)
get_pixels <- function(temp_path, prec_path) {
  temp   <- load_stack(temp_path)
  precip <- load_stack(prec_path)
  stopifnot(nlyr(temp) == 12, nlyr(precip) == 12)
  
  # This checks to make sure rasters grids line up. If not, resamples. 
  if (!compareGeom(temp, precip, stopOnError = FALSE)) precip <- resample(precip, temp)
  
  # These produce the values uses to determine HLZs and thus the value for plotting.
  # Biotemperature is NOT directly plotted on the triangle, instead, it is accounted 
  # for in the pet_ratio which uses the biotemp value. 
  biotemp   <- mean(ifel(temp < 0 | temp > 30, 0, temp))
  ppt       <- sum(precip)
  pet_ratio <- (biotemp * 58.93) / ppt
  
  # 
  px <- as.data.frame(c(pet_ratio, ppt), na.rm = TRUE)
  names(px) <- c("pet_ratio", "precip")
  px[px$pet_ratio > 0 & px$precip > 0, ]
}

# File paths for all temp and precip folders or raster stacks 
scenarios <- list(
  legacy       = c(temp = "data_raw/legacy_mean_monthly_air_temperature",
                   prec = "data_raw/legacy_mean_monthly_rainfall"),
  contemporary = c(temp = "data_raw/contemporary_mean_monthly_air_temperature", 
                   prec = "data_raw/contemporary_mean_monthly_rainfall"),
  mid_126 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_MID_ssp126_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_MID_ssp126_MONTHLY_pr_mean.tif"),
  mid_245 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_MID_ssp245_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_MID_ssp245_MONTHLY_pr_mean.tif"),
  mid_370 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_MID_ssp370_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_MID_ssp370_MONTHLY_pr_mean.tif"),
  mid_585 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_MID_ssp585_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_MID_ssp585_MONTHLY_pr_mean.tif"),
  end_126 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_END_ssp126_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_END_ssp126_MONTHLY_pr_mean.tif"),
  end_245 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_END_ssp245_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_END_ssp245_MONTHLY_pr_mean.tif"),
  end_370 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_END_ssp370_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_END_ssp370_MONTHLY_pr_mean.tif"),
  end_585 = c(temp = "data_raw/Thrasher_etal_Projections/temperature/MME_END_ssp585_MONTHLY_tas_mean.tif", 
              prec = "data_raw/Thrasher_etal_Projections/rainfall/MME_END_ssp585_MONTHLY_pr_mean.tif")
)

# Extracts pixels from all raster stacks 
pix <- lapply(scenarios, function(s) get_pixels(s[["temp"]], s[["prec"]]))

# % of pixels beyond the triangle's edges, per scenario (for the figure note)
pct_out <- sapply(pix, function(px)
  100 * mean(!(px$pet_ratio >= 0.125 & px$precip >= 62.5 &
               px$pet_ratio * px$precip <= 2000)))

# Pixels to triangle coordinates
to_xy <- function(px) {
  xy <- HoldridgeToXY(px$pet_ratio, px$precip)
  if (nrow(xy) == 2) xy <- t(xy)
  xy[complete.cases(xy), ]
}
xys <- lapply(pix, to_xy)

# Density Plotting ############################################################
# Creating modes to apply to the density figures 
# "own" = an individual plot; relative density is based on each scenario max
# "shared" = comparable density plot colors; pooled bandwidth/grid/peak; 
# relative density is based on overall max
density_mode <- "own"   
# areas below 2% of peak density are not shaded. Lower values show more tail; higher values show dense core
cutoff <- 0.02 

# Creates the density plot images based on the density mode defined above 
if (density_mode == "shared") {
  dens_list <- lapply(xys, function(xy) {
    d <- kde2d(xy[, 1], xy[, 2], n = 300)
    d$z[d$z < cutoff * max(d$z)] <- NA
    d$z <- d$z / max(d$z, na.rm = TRUE)
    d
  })
} else {
  all_xy <- do.call(rbind, xys)
  bw     <- c(bandwidth.nrd(all_xy[, 1]), bandwidth.nrd(all_xy[, 2]))
  lims   <- c(range(all_xy[, 1]), range(all_xy[, 2]))
  dens_list <- lapply(xys, function(xy) kde2d(xy[, 1], xy[, 2], h = bw, n = 300, lims = lims))
  zmax <- max(sapply(dens_list, function(d) max(d$z)))
  dens_list <- lapply(dens_list, function(d) {
    d$z <- d$z / zmax
    d$z[d$z < cutoff] <- NA
    d
  })
}

# This section checks which scenario is setting the maximum: here it is legacy 
# WE DO NOT WANT IT TO BE LEGACY --> THEREFORE NEW SCRIPT TrianglePlots3.R
# names(dens_list)
# maxes <- sapply(dens_list, function(d) max(d$z, na.rm = TRUE))
# sort(maxes, decreasing = TRUE)
# names(which.max(maxes))

# Plotting #####################################################################
# Density color scheme 
cols <- hcl.colors(50, "YlOrRd", rev = TRUE, alpha = 0.6)

# Adding names for latitudinal belts; bottom to top 
region_names <- c("tropical", "subtropical", "warm temperate",
                  "cool temperate", "boreal", "subpolar", "polar")
label_y  <- c(0.025, 0.08, 0.14, 0.22, 0.33, 0.44, 0.55) # manual offsets for more centered labels 
tri_h    <- sqrt(3 / 4)
belt_x   <- -(1 - label_y / tri_h) / 2 # left of triangle edge 
line_end <- belt_x - 0.12


HexLabs <- holdridgeLifeZonesUp
HexLabs <- sub("Moist\nfurest", "Moist\nforest", HexLabs, fixed = TRUE)

# Creating the actual tringle 
plot_holdridge <- function(d, name, pct) {
  # Hexagon labels 
  HoldridgePlot(hex.labels = HexLabs, hex.cex = 0.65)
  # Adds horizontal latitudinal lines 
  HoldridgeBelts()
  image(d, add = TRUE, col = cols, zlim = c(0, 1))
  # Adds line sgements to point lat label to belt line 
  segments(x0 = belt_x, y0 = label_y, x1 = line_end + 0.04, y1 = label_y,
           col = "#A6B6B0", lwd = 0.5, xpd = NA)
  # Adds lat labels 
  text(x = line_end + 0.03, y = label_y, labels = region_names,
       adj = 1, cex = 0.55, col = "#636363", xpd = NA)
  
  # optional: scenario name in the corner 
  text(x = -0.5, y = 0.95, labels = name, adj = 0, font = 2, cex = 1.1, xpd = NA)
  
  fields::image.plot(
    zlim        = c(0, 1),
    col         = cols,
    legend.only = TRUE,
    smallplot   = c(0.88, 0.91, 0.25, 0.65),
    legend.args = list(text = "Relative density of pixels", side = 4, line = 2.5, cex = 0.9)
  )
}

# Saving .png files for each scenario - check path and file name
for (nm in names(dens_list)) {
  png(file.path("figures", paste0("holdridge_tri_", nm, ".png")),
      width = 10, height = 8, units = "in", res = 300)
  par(mar = c(0, 0, 0, 0))
  tryCatch(plot_holdridge(dens_list[[nm]], nm, pct_out[[nm]]),
           finally = dev.off())
}
