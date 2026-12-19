# ULS plot pipeline: QA, ground, normalization, CHM, metrics, ITD (lidR)
# Extracted from 
#   09_Post_Processing_QAQC.Rmd
# Edit paths before running.


# ---- Setup ----
# install.packages(c("lidR", "terra", "sf", "RCSF", "dplyr"))
library(lidR)
library(terra)
library(sf)
library(dplyr)

proj_crs  <- "EPSG:3157"                       # NAD83(CSRS) / UTM 10N
las_file  <- "02_processed/ULS/terra/PLOT017_20260714_L2_terra.las"
plots     <- st_read("00_project/plots/plot_centres.gpkg")   # plot_id, geometry (points)
plot_r    <- 17.84                              # plot radius (m)
buffer_m  <- 30                                 # analysis buffer (m)

# ---- Step 1: Read, check the CRS and clip ----
las <- readLAS(las_file, select = "xyzirnc")   # xyz, intensity, return number, n returns, classification
las_check(las)                                  # reports duplicates, invalid returns, CRS problems

# Terra may write no CRS or a WGS84 CRS. Set it to the project CRS ONLY if you know the coordinates are already in it.
if (is.na(st_crs(las))) st_crs(las) <- proj_crs
stopifnot(st_crs(las) == st_crs(proj_crs))

# Clip to plot + buffer to keep the files small
p   <- plots[plots$plot_id == "PLOT017", ] |> st_transform(proj_crs)
roi <- st_buffer(p, plot_r + buffer_m)
las <- clip_roi(las, roi)

# ---- Step 2: Remove noise ----
las <- classify_noise(las, ivf(res = 3, n = 5))   # isolated voxel filter
las <- filter_poi(las, Classification != LASNOISE)

# Optional: remove points clearly above the plausible canopy height
z_max <- quantile(las$Z, 0.999) + 5
las   <- filter_poi(las, Z < z_max)

# ---- Step 3: Check absolute accuracy against checkpoints ----
cp <- read.csv("00_project/checkpoints/checkpoints_2026-07-14.csv")   # id, E, N, H (same CRS and datum)
cp_sf <- st_as_sf(cp, coords = c("E", "N"), crs = proj_crs)

# Use the ground points within 0.5 m of each checkpoint, after Step 4
dz <- sapply(seq_len(nrow(cp_sf)), function(i) {
  buf <- st_buffer(cp_sf[i, ], 0.5)
  sub <- clip_roi(filter_ground(las), buf)
  if (npoints(sub) < 3) return(NA)
  median(sub$Z) - cp$H[i]
})
data.frame(id = cp$id, dz = round(dz, 3))
c(mean_dz = mean(dz, na.rm = TRUE),
  RMSE_z  = sqrt(mean(dz^2, na.rm = TRUE)))

# ---- Step 4: Ground classification ----
las <- classify_ground(las, csf(sloop_smooth = TRUE,
                                class_threshold = 0.2,
                                cloth_resolution = 0.5,
                                rigidness = 2L,
                                iterations = 500L,
                                time_step = 0.65))

# Ground density: under-canopy DTM quality depends on this
gnd <- filter_ground(las)
gd  <- rasterize_density(gnd, res = 2)
summary(values(gd))     # aim for > 5 ground pts/m² over most of the plot

dtm <- rasterize_terrain(las, res = 0.5, algorithm = tin())
writeRaster(dtm, "03_products/ULS/PLOT017_20260714_DTM_50cm.tif", overwrite = TRUE)

# ---- Step 5: Normalize and make the canopy height model ----
nlas <- normalize_height(las, dtm)          # or knnidw() without a DTM
nlas <- filter_poi(nlas, Z >= -0.5)         # drop points well below ground

chm <- rasterize_canopy(nlas, res = 0.25,
                        algorithm = pitfree(thresholds = c(0, 2, 5, 10, 15, 20, 25, 30),
                                            max_edge = c(0, 1.5),
                                            subcircle = 0.15))
writeRaster(chm, "03_products/ULS/PLOT017_20260714_CHM_25cm.tif", overwrite = TRUE)
writeLAS(nlas, "02_processed/ULS/normalized/PLOT017_20260714_L2_norm.laz")

# ---- Step 6: Density and coverage check ----
plot_poly <- st_buffer(p, plot_r)
inplot    <- clip_roi(las, plot_poly)
area_m2   <- as.numeric(st_area(plot_poly))

c(all_returns_per_m2   = npoints(inplot) / area_m2,
  first_returns_per_m2 = sum(inplot$ReturnNumber == 1) / area_m2,
  ground_per_m2        = sum(inplot$Classification == LASGROUND) / area_m2)

# Map pulse density to find gaps or strip edges
dens <- rasterize_density(filter_first(las), res = 1)
plot(dens, main = "First-return density (pts/m²)")

# ---- Step 7: Area-based plot metrics ----
plot_las <- clip_roi(nlas, plot_poly)

m <- plot_metrics(plot_las, .stdmetrics_z, plot_poly)   # zmax, zmean, zsd, zq5...zq95, pzabove2, etc.

# Common custom metrics
custom <- function(z, rn) {
  list(
    p95       = quantile(z, 0.95),
    cover_2m  = sum(z > 2 & rn == 1) / sum(rn == 1) * 100,   # canopy cover from first returns
    cv_z      = sd(z[z > 2]) / mean(z[z > 2])
  )
}
m2 <- plot_metrics(plot_las, ~custom(Z, ReturnNumber), plot_poly)

# ---- Step 8: Individual tree detection and crowns ----
# Window size grows with tree height (tune for your stands)
ws_fun <- function(x) { y <- 2.5 + 0.08 * x; y[x < 2] <- 2.5; y }
ttops  <- locate_trees(nlas, lmf(ws = ws_fun, hmin = 3))

seg <- segment_trees(nlas, dalponte2016(chm, ttops, th_tree = 3))
crowns <- crown_metrics(seg, func = .stdtreemetrics, geom = "concave")

# Keep trees whose top falls inside the plot
trees_in_plot <- ttops[st_within(ttops, plot_poly, sparse = FALSE)[, 1], ]
st_write(trees_in_plot, "03_products/ULS/PLOT017_20260714_treetops.gpkg", delete_dsn = TRUE)
