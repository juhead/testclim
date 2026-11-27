# This script create the Holdridge Triangle plots with density plot overlaid

# install.packages("MASS")
# install.packages("fields")
library(terra)
library(Ternary)
library(MASS)
library(fields)

### LEGACY / HISTORICAL ###
# loading in list of legacy tiffs
temps_12_leg <- list.files("data_raw/legacy_mean_monthly_air_temperature", pattern = "\\.tif$", full.names = TRUE)
precips_12_leg <- list.files("data_raw/legacy_mean_monthly_rainfall", pattern = "\\.tif$", full.names = TRUE)
# stacking monthly tiffs into annual legacy raster stack
temp <- rast(temps_12_leg)
precip <- rast(precips_12_leg) 

# Biotemperature: zero out months <0 or >30, then average
biotemp <- mean(ifel(temp < 0 | temp > 30, 0, temp))

# Annual precipitation
ppt <- sum(precip)

# PET and PET ratio
pet       <- biotemp * 58.93
pet_ratio <- pet / ppt

holdridge_stack <- c(biotemp, ppt, pet_ratio)
names(holdridge_stack) <- c("biotemp", "precip", "pet_ratio")

########## DENSITY PLOT

# pet_ratio and ppt annual layers 
r <- c(pet_ratio, ppt)
names(r) <- c("pet_ratio", "precip")

px <- as.data.frame(r, na.rm = TRUE) # turns every pixel into a row and drops ocean / NoData
px <- px[px$pet_ratio > 0 & px$precip > 0, ] # removes 0 or negative values - log axes can't take 0 

xy <- HoldridgeToXY(px$pet_ratio, px$precip) # converts each (PET ratio, precip) pair into the x and y position where it lands on the triangle 
if (nrow(xy) == 2) xy <- t(xy) # one row per pixel
xy <- xy[complete.cases(xy), ] # remove rows with NA only 

# Smooth density in plot space - 
# at each node, adds up a Gaussian bump for every pixel. The result is a list with x, y, and z (the density matrix).
dens <- kde2d(xy[, 1], xy[, 2], n = 300) #300 × 300 grid across plot area; Gaussian bump for every pixel - results the density matrix
dens$z[dens$z < 0.02 * max(dens$z)] <- NA # hides nodes below 2% of the peak. Lower values show more tail; higher values show dense core

# Relative density (0-1) 
zmax <- max(dens$z, na.rm = TRUE) # for more scenarios, use the max across ALL of them
dens$z <- dens$z / zmax


####### PLOTTING 
cols <- hcl.colors(50, "YlOrRd", rev = TRUE, alpha = 0.6) # 60% opactiy

png("figures/holdridge_legacy.png",
    width = 10, height = 8, units = "in", res = 300)   # 3000 x 2400 px

par(mar = c(0, 0, 0, 0))        # tighter margins than the default, less white space


HoldridgePlot(hex.labels = holdridgeLifeZonesUp, hex.cex = 0.6)
HoldridgeBelts()
image(dens, add = TRUE, col = cols, zlim = c(0, 1))

####### LATITUDINAL REGION LABELS

belt_bt <- c(
  "tropical",
  "subtropical",
  "warm temperate",
  "cool temperate",
  "boreal",
  "subpolar",
  "polar"
)

# Manually control vertical placement
# Bottom to top
label_y <- c(0.025, 0.08, 0.14, 0.22,
             0.33, 0.44, 0.55)

# Corresponding positions along the left triangle edge
h <- sqrt(3 / 4)

label_p <- label_y / h
belt_x <- -(1 - label_p) / 2

# Extend horizontal lines left from triangle

# Extend horizontal lines left from triangle
line_end <- belt_x - 0.12

segments(
  x0 = belt_x,
  y0 = label_y,
  x1 = line_end + 0.04,
  y1 = label_y,
  col = "#A6B6B0",
  lwd = 0.5,
  xpd = NA
)

# Add labels
text(
  x = line_end + 0.03,
  y = label_y,
  labels = belt_bt,
  adj = 1,
  cex = 0.55,
  col = "#636363",
  xpd = NA
)

fields::image.plot(
  zlim        = c(0, 1),
  col         = cols,
  legend.only = TRUE,
  smallplot   = c(0.88, 0.91, 0.25, 0.65),
  legend.args = list(text = "Relative density of pixels", side = 4, line = 2.5, cex = 0.9)
)

dev.off()





