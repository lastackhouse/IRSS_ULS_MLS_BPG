# MLS plot pipeline: QA, ground, stems, DBH, field matching (lidR)
# Extracted from 
#   08_Post_Processing_QAQC.Rmd
# Edit paths before running.


# ---- Setup ----
# install.packages(c("lidR", "sf", "terra", "dbscan", "RCSF", "dplyr"))
library(lidR); library(sf); library(terra); library(dbscan); library(dplyr)

proj_crs <- "EPSG:3157"
las_file <- "02_processed/MLS/export/PLOT017_20260714_MLS.laz"
plots    <- st_read("00_project/plots/plot_centres.gpkg")
field    <- read.csv("00_project/plots/stem_map_PLOT017.csv")   # tag, x, y, dbh_cm, species, status
plot_r   <- 11.28

# ---- Step 1: Read, check the CRS, clip and thin for speed ----
las <- readLAS(las_file, select = "xyzi")
if (is.na(st_crs(las))) st_crs(las) <- proj_crs
p   <- plots[plots$plot_id == "PLOT017", ] |> st_transform(proj_crs)
las <- clip_roi(las, st_buffer(p, plot_r + 5))

# MLS clouds are very dense. A 5 mm voxel keeps stem detail and speeds things up.
las <- decimate_points(las, random_per_voxel(res = 0.005, n = 1))

# ---- Step 2: Check georeferencing against checkpoints and ULS ----
# a) Independent checkpoints (surveyed markers scanned but not used in georeferencing).
#    Pick their XYZ in SCENE or CloudCompare and compare with the survey.
cp <- read.csv("04_logs/mls_checkpoints_PLOT017.csv")    # id, E_survey, N_survey, H_survey, E_cloud, N_cloud, H_cloud
cp |> mutate(dE = E_cloud - E_survey, dN = N_cloud - N_survey, dH = H_cloud - H_survey) |>
  summarise(RMSE_h = sqrt(mean(dE^2 + dN^2)), RMSE_v = sqrt(mean(dH^2)))

# b) Vertical agreement with the ULS DTM over the plot
dtm_uls <- rast("03_products/ULS/PLOT017_20260714_DTM_50cm.tif")
# (after Step 3, build an MLS DTM on the same grid)
# dz <- dtm_mls - resample(dtm_uls, dtm_mls); global(dz, c("mean", "sd"), na.rm = TRUE)

# ---- Step 3: Ground classification and normalization ----
las <- classify_ground(las, csf(sloop_smooth = TRUE, class_threshold = 0.1,
                                cloth_resolution = 0.25, rigidness = 2L))
dtm  <- rasterize_terrain(las, res = 0.25, algorithm = tin())
nlas <- normalize_height(las, dtm)
writeRaster(dtm, "03_products/MLS/PLOT017_20260714_MLS_DTM_25cm.tif", overwrite = TRUE)

# ---- Step 4: Detect stems at breast height ----
slice <- filter_poi(nlas, Z >= 1.2 & Z <= 1.4)
xy    <- cbind(slice$X, slice$Y)

# Cluster points into stem candidates (eps about 5 cm; tune for stand density and point spacing)
cl <- dbscan(xy, eps = 0.05, minPts = 20)$cluster
slice@data$cl <- cl

# Algebraic (Kasa) circle fit with a RANSAC wrapper for robustness
fit_circle <- function(x, y) {
  A <- cbind(x, y, 1); b <- -(x^2 + y^2)
  s <- tryCatch(qr.solve(A, b), error = function(e) return(NULL))
  if (is.null(s)) return(c(NA, NA, NA))
  xc <- -s[1] / 2; yc <- -s[2] / 2
  c(xc, yc, sqrt(xc^2 + yc^2 - s[3]))
}
ransac_circle <- function(x, y, n_iter = 200, tol = 0.01) {
  best <- c(NA, NA, NA); best_in <- 0
  for (i in seq_len(n_iter)) {
    idx <- sample(length(x), 3)
    c3  <- fit_circle(x[idx], y[idx])
    if (anyNA(c3) || c3[3] > 1.5) next
    d   <- abs(sqrt((x - c3[1])^2 + (y - c3[2])^2) - c3[3])
    nin <- sum(d < tol)
    if (nin > best_in) { best_in <- nin; best <- fit_circle(x[d < tol], y[d < tol]) }
  }
  c(best, inlier_frac = best_in / length(x))
}

stems <- slice@data |>
  filter(cl > 0) |>
  group_by(cl) |>
  filter(n() >= 30) |>
  group_modify(~{
    r <- ransac_circle(.x$X, .x$Y)
    tibble(x = r[1], y = r[2], dbh_cm = 200 * r[3], inlier_frac = r[4], n = nrow(.x))
  }) |>
  ungroup() |>
  filter(!is.na(dbh_cm), dbh_cm >= 5, dbh_cm <= 250, inlier_frac >= 0.5)

stems_sf <- st_as_sf(stems, coords = c("x", "y"), crs = proj_crs)

# ---- Step 5: Match to field trees and assess ----
field_sf <- st_as_sf(field, coords = c("x", "y"), crs = proj_crs)

# Nearest neighbour within 1 m, and DBH within 30% (simple one-to-one greedy matching)
nn <- st_nearest_feature(field_sf, stems_sf)
d  <- st_distance(field_sf, stems_sf[nn, ], by_element = TRUE) |> as.numeric()
match <- field |>
  mutate(mls_id = nn, dist = d,
         dbh_mls = stems$dbh_cm[nn]) |>
  filter(dist <= 1, abs(dbh_mls - dbh_cm) / dbh_cm <= 0.3)

c(detection_rate = nrow(match) / nrow(field),
  dbh_bias_cm    = mean(match$dbh_mls - match$dbh_cm),
  dbh_rmse_cm    = sqrt(mean((match$dbh_mls - match$dbh_cm)^2)),
  pos_rmse_m     = sqrt(mean(match$dist^2)))
