# This script creates the final Holdridge triangle figures and plots the density 
# of pixels classified as each HLZ over their respective hexagon. This script 
# includes functions that interate the plotting process over the 9 scenarios
# (contemporary and 8 future). Legacy is removed from this script because it
# sets the shared maximum, but will not be included in the paper (it's analysis
# remains in TrianglePlots2.R)


library(terra); library(Ternary); library(MASS); library(fields); library(magick); library(ragg)
dpi <- 600
# Creates function to load either a folder of single-month tifs (contemporary) 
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
if (density_mode == "own") {
  dens_list <- lapply(xys, function(xy) {
    d <- kde2d(xy[, 1], xy[, 2], n = 600)
    d$z[d$z < cutoff * max(d$z)] <- NA
    d$z <- d$z / max(d$z, na.rm = TRUE)
    d
  })
} else {
  all_xy <- do.call(rbind, xys)
  bw     <- c(bandwidth.nrd(all_xy[, 1]), bandwidth.nrd(all_xy[, 2]))
  lims   <- c(range(all_xy[, 1]), range(all_xy[, 2]))
  dens_list <- lapply(xys, function(xy) kde2d(xy[, 1], xy[, 2], h = bw, n = 600, lims = lims))
  zmax <- max(sapply(dens_list, function(d) max(d$z)))
  dens_list <- lapply(dens_list, function(d) {
    d$z <- d$z / zmax
    d$z[d$z < cutoff] <- NA
    d
  })
}

# This section checks which scenario is setting the maximum: here it is end_585
# names(dens_list)
# maxes <- sapply(dens_list, function(d) max(d$z, na.rm = TRUE))
# sort(maxes, decreasing = TRUE)
# names(which.max(maxes))

# Plotting #####################################################################
# Density color scheme 
cols <- hcl.colors(50, "Viridis", rev = TRUE, alpha = 0.6)

# Adding names for latitudinal belts; bottom to top 
region_names <- c("Tropical", "Subtropical", "Warm temperate",
                  "Cool temperate", "Boreal", "Subpolar", "Polar")

belt_y  <- c(0.0005, 0.0545, 0.1085, 0.1625, 0.2705, 0.379, 0.4875)
tri_h   <- sqrt(3 / 4)
belt_x  <- -(1 - belt_y / tri_h) / 2   # triangle's left edge at each belt line
line_len <- 0.19   # length of each extended dotted line

# Fixing the typo in the hexagon label
HexLabs <- holdridgeLifeZonesUp
HexLabs <- sub("Moist\nfurest", "Moist\nforest", HexLabs, fixed = TRUE)

## Rewriting the HoldridgePlot function because lowercase humidity provinces are hard coded in
HoldridgePlot2 <- function (atip = NULL, btip = NULL, ctip = NULL, alab = "Potential evapotranspiration ratio", 
          blab = "Annual precipitation / mm", clab = "Humidity province", 
          lab.offset = 0.22, lab.col = c("#D81B60", "#1E88E5", "#111111"), 
          xlim = NULL, ylim = NULL, region = NULL, lab.cex = 1, lab.font = 0, 
          tip.cex = lab.cex, tip.font = 2, tip.col = "black", isometric = TRUE, 
          atip.rotate = NULL, btip.rotate = NULL, ctip.rotate = NULL, 
          atip.pos = NULL, btip.pos = NULL, ctip.pos = NULL, padding = 0.16, 
          col = NA, panel.first = NULL, panel.last = NULL, grid.lines = 8, 
          grid.col = c(NA, "#1E88E5", "#D81B60"), grid.lty = "solid", 
          grid.lwd = par("lwd"), grid.minor.lines = 0, grid.minor.col = "lightgrey", 
          grid.minor.lty = "solid", grid.minor.lwd = par("lwd"), hex.border = "#888888", 
          hex.col = HoldridgeHypsometricCol, hex.lty = "solid", hex.lwd = par("lwd"), 
          hex.cex = 0.5, hex.labels = NULL, hex.font = NULL, hex.text.col = "black", 
          axis.cex = 0.8, axis.col = c(grid.col[2], grid.col[3], NA), 
          axis.font = par("font"), axis.labels = TRUE, axis.lty = "solid", 
          axis.lwd = 1, axis.rotate = TRUE, axis.pos = NULL, axis.tick = TRUE, 
          ticks.lwd = axis.lwd, ticks.length = 0.025, ticks.col = grid.col, 
          ...) 
{
  .SetRegion(ternRegionDefault)
  tri <- .TrianglePlot(atip = atip, btip = btip, ctip = ctip, 
                       alab = alab, blab = blab, clab = clab, atip.pos = atip.pos, 
                       btip.pos = btip.pos, ctip.pos = ctip.pos, atip.rotate = atip.rotate, 
                       btip.rotate = btip.rotate, ctip.rotate = ctip.rotate, 
                       padding = padding, point = 1L, lab.col = lab.col, lab.cex = lab.cex, 
                       lab.font = lab.font, lab.offset = lab.offset, axis.col = axis.col, 
                       axis.cex = axis.cex, axis.labels = list(2^(5:-3), 1000 * 
                                                                 2^(-4:4), rev(c("Semi-parched", "Superarid", "Perarid", 
                                                                                 "Arid", "Semiarid", "Subhumid", "Humid", "Perhumid", 
                                                                                 "Superhumid"))), axis.lty = axis.lty, axis.font = axis.font, 
                       axis.lwd = axis.lwd, axis.rotate = axis.rotate, axis.tick = axis.tick, 
                       axis.pos = axis.pos, grid.lines = grid.lines, grid.col = grid.col, 
                       grid.lwd = grid.lwd, grid.lty = grid.lty, grid.minor.lines = grid.minor.lines, 
                       grid.minor.col = grid.minor.col, grid.minor.lty = grid.minor.lty, 
                       grid.minor.lwd = grid.minor.lwd, isometric = isometric, 
                       ticks.col = ticks.col, ticks.incline = c(FALSE, TRUE, 
                                                                TRUE), ticks.length = ticks.length, ticks.lwd = ticks.lwd, 
                       tip.col = tip.col, tip.cex = tip.cex, tip.font = tip.font, 
                       xlim = xlim, ylim = ylim, col = col)
  mc <- match.call(expand.dots = FALSE)
  graphicalParams <- names(mc$...) %in% names(par())
  new_par <- mc$...[graphicalParams]
  if (isometric) {
    new_par$pty <- "s"
  }
  original_par <- par(new_par)
  on.exit(par(original_par), add = TRUE)
  .StartPlot(tri, ...)
  options(.Last.triangle = tri)
  .PlotBackground(tri)
  panel.first
  HoldridgeHexagons(border = hex.border, hex.col = hex.col, 
                    lty = hex.lty, lwd = hex.lwd, labels = hex.labels, font = hex.font, 
                    cex = hex.cex, text.col = hex.text.col)
  .PlotMinorGridLines(tri$grid.lines, tri$grid.minor.lines, 
                      col = tri$grid.minor.col, lty = tri$grid.minor.lty, lwd = tri$grid.minor.lwd)
  .PlotMajorGridLines(tri$grid.lines, col = tri$grid.col, lty = tri$grid.lty, 
                      lwd = tri$grid.lwd)
  panel.last
  .PlotAxisTicks(tri)
  .HoldridgeAxisLabels(tri)
  lapply(1:3, .AxisLines)
  lapply(1:3, .TitleAxis)
  .TitleCorners()
  invisible(tri)
}

environment(HoldridgePlot2) <- asNamespace("Ternary")

plot_holdridge <- function(d, name, pct) {
  HoldridgePlot2(
    alab = "Potential Evapotranspiration Ratio",
    blab = "Annual Precipitation (mm)",
    clab = "Humidity Province", 
    axis.cex = 0.8,
    axis.col = c("#1E88E5", "#D81B60", "#404040")
  )
  HoldridgeBelts(grid.col = "#595959")                       # belts drawn first
  Ternary:::HoldridgeHexagons(border = NA, hex.col = NA,
                              labels = HexLabs, cex = 0.65, text.col = "black")
  image(d, add = TRUE, col = cols, zlim = c(0, 1))   # density over labels, as before
  # Extends dotted belt lines left of the triangle, all the same length
  segments(x0 = belt_x - line_len, y0 = belt_y, x1 = belt_x, y1 = belt_y,
           col = "#595959", lty = "dotted", xpd = NA)
  # Labels sit just above the left end of each line
  text(x = belt_x - line_len, y = belt_y, labels = region_names,
       adj = c(0, -0.5), cex = 0.8, col = "#595959", xpd = NA)
  # optional: scenario name in the corner 
  # text(x = -0.5, y = 0.95, labels = name, adj = 0, font = 2, cex = 1, xpd = NA)
  # adds the legend an image 
  fields::image.plot(
    zlim        = c(0, 1),
    col         = cols,
    legend.only = TRUE,
    smallplot   = c(0.88, 0.91, 0.25, 0.65),
    legend.args = list(text = "Relative density of pixels", side = 4, line = 2.5, cex = 1)
  )
}

# Saving .png files for each scenario - check path and file name
for (nm in names(dens_list)) {
  agg_png(file.path("figures/tri_independent_scale", paste0("holdridge_tri_independent_", nm, ".png")),
          width = 10, height = 8, units = "in", res = dpi)
  par(mar = c(0, 0, 0, 0))
  tryCatch(plot_holdridge(dens_list[[nm]], nm, pct_out[[nm]]),
           finally = dev.off())
}

######### CROPPING ###############

for (f in list.files("figures/tri_shared_scale", pattern = "\\.png$", full.names = TRUE)) {
  img <- image_read(f)
  img <- image_trim(img)                       # removes uniform white borders
  img <- image_border(img, "white", "30x30")   # small even margin (pixels)
  image_write(img, file.path("figures/tri_shared_scale_cropped", basename(f)), density = "300x300")
}

for (f in list.files("figures/tri_independent_scale", pattern = "\\.png$", full.names = TRUE)) {
  img <- image_read(f)
  img <- image_trim(img)                       # removes uniform white borders
  img <- image_border(img, "white", "30x30")   # small even margin (pixels)
  image_write(img, file.path("figures/tri_independent_scale_cropped", basename(f)), density = "300x300")
}
