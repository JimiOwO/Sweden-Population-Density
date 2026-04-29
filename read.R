u <- file.path(Sys.getenv("USERPROFILE"), "Documents", "R", "win-library", "4.6")
dir.create(u, recursive = TRUE, showWarnings = FALSE)
.libPaths(c(u, .libPaths()))

pkgs <- c(
  "sf", "dplyr", "ggplot2", "stars", "rayshader",
  "MetBrewer", "colorspace", "rnaturalearth", "rnaturalearthdata"
)
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, lib = u, repos = "https://cran.r-project.org")
}

library(sf)
library(dplyr)
library(ggplot2)
library(stars)
library(rayshader)
library(MetBrewer)
library(colorspace)
library(rnaturalearth)
library(rnaturalearthdata)

# load kontur Sweden data
data <- st_read("data/kontur_population_SE_20231101.gpkg", quiet = TRUE)

# load country boundaries and keep Sweden
countries <- ne_countries(scale = "medium", returnclass = "sf")

sweden <- countries |>
  filter(admin == "Sweden") |>
  st_transform(crs = st_crs(data))

# check boundary
sweden |>
  ggplot() +
  geom_sf()

# intersection to limit Kontur grid to Sweden
st_sweden <- st_intersection(data, sweden)

# aspect ratio from bbox
bb <- st_bbox(st_sweden)

bottom_left <- st_point(c(bb[["xmin"]], bb[["ymin"]])) |>
  st_sfc(crs = st_crs(data))

bottom_right <- st_point(c(bb[["xmax"]], bb[["ymin"]])) |>
  st_sfc(crs = st_crs(data))

width <- st_distance(bottom_left, bottom_right)

top_left <- st_point(c(bb[["xmin"]], bb[["ymax"]])) |>
  st_sfc(crs = st_crs(data))

height <- st_distance(bottom_left, top_left)

if (width > height) {
  w_ratio <- 1
  h_ratio <- as.numeric(height / width)
} else {
  h_ratio <- 1
  w_ratio <- as.numeric(width / height)
}

# rasterize for rayshader matrix
size <- 3000

sweden_rast <- st_rasterize(
  st_sweden,
  nx = floor(size * w_ratio),
  ny = floor(size * h_ratio)
)

mat <- matrix(
  sweden_rast$population,
  nrow = floor(size * w_ratio),
  ncol = floor(size * h_ratio)
)
mat[is.na(mat)] <- 0

# color palette
c1 <- tryCatch(
  met.brewer("Hokusai3"),
  error = function(e) viridisLite::viridis(7)
)
texture <- grDevices::colorRampPalette(c1, bias = 2)(256)

# 3D render
rgl::close3d()

mat |>
  height_shade(texture = texture) |>
  plot_3d(
    heightmap = mat,
    zscale = 100 / 5,
    solid = FALSE,
    shadowdepth = 0
  )

render_camera(theta = -20, phi = 45, zoom = 0.8)

dir.create("images", showWarnings = FALSE, recursive = TRUE)
outfile <- "images/sweden_population_3d.png"

render_highquality(
  filename = outfile,
  interactive = FALSE,
  lightdirection = 280,
  lightaltitude = c(20, 80),
  lightcolor = c(c1[2], "white"),
  lightintensity = c(600, 100),
  samples = 300,
  width = 3000,
  height = 3000
)