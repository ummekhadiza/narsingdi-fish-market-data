# ==========================================================================
# Figure 1. Study area and sampled fish markets, Narsingdi district, Bangladesh
#   (a) Location of Narsingdi within Bangladesh + numbered market key
#   (b) Upazilas of Narsingdi with the sampled fish markets
#
# Input : market_coordinates_final.csv (same folder as this script)
# Output: Fig1_study_area.tif (600 dpi), Fig1_study_area.pdf (vector),
#         Fig1_study_area.png (preview), Fig1_coordinate_check.csv
#
# Run   : RStudio > Session > Set Working Directory > To Source File Location,
#         then click "Source". Internet is needed the first time only.
# Data  : GADM administrative boundaries (https://gadm.org)
# ==========================================================================

## ---- 0. Packages --------------------------------------------------------
pkgs <- c("sf", "dplyr", "ggplot2", "geodata", "ggspatial", "patchwork")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
invisible(lapply(pkgs, library, character.only = TRUE))
sf_use_s2(FALSE)

## ---- 1. Settings --------------------------------------------------------
input_file <- "market_coordinates_final.csv"
crs_ll     <- 4326      # WGS 84 (map display)
crs_m      <- 32646     # UTM zone 46N (distances, metres)
fig_w      <- 190       # mm, full page width
fig_h      <- 160       # mm
base_pt    <- 7         # smallest lettering, points
txt        <- function(pt) pt / .pt          # points -> ggplot text size

upa_names <- c("Belabo", "Monohardi", "Narsingdi Sadar",
               "Palash", "Raipura", "Shibpur")
# light, colour-blind-considerate tints (every upazila is also named on the map)
pal <- setNames(c("#F8D9A0", "#EFC3DA", "#F7F0A6",
                  "#A8DCC8", "#C9C3E6", "#B3DCF2"), upa_names)

## ---- 2. Market data -----------------------------------------------------
if (!file.exists(input_file))
  stop("Cannot find ", input_file, " in ", getwd())

markets <- read.csv(input_file, stringsAsFactors = FALSE,
                    strip.white = TRUE, fileEncoding = "UTF-8-BOM")
markets <- markets[!is.na(markets$No), ]
markets <- markets[order(markets$No), ]

stopifnot(
  "Market numbers must be unique"      = !anyDuplicated(markets$No),
  "Every market needs a latitude"      = !anyNA(markets$Latitude),
  "Every market needs a longitude"     = !anyNA(markets$Longitude),
  "Unknown upazila name in the CSV"    = all(markets$Upazila %in% upa_names)
)
markets$verified <- tolower(markets$Status) == "recorded"

## ---- 3. Boundaries ------------------------------------------------------
get_gadm <- function(level)
  st_as_sf(geodata::gadm("BGD", level = level, path = "gadm"))

bd2 <- get_gadm(2)                                    # districts
bd3 <- get_gadm(3)                                    # upazilas

nars <- bd3[grepl("nars", bd3$NAME_2, ignore.case = TRUE), ]

std_upa <- function(x) case_when(
  grepl("belab",         x, ignore.case = TRUE) ~ "Belabo",
  grepl("m[ao]nohar",    x, ignore.case = TRUE) ~ "Monohardi",
  grepl("sadar",         x, ignore.case = TRUE) ~ "Narsingdi Sadar",
  grepl("palas",         x, ignore.case = TRUE) ~ "Palash",
  grepl("raipur|roypur", x, ignore.case = TRUE) ~ "Raipura",
  grepl("shib",          x, ignore.case = TRUE) ~ "Shibpur")

nars$Upazila <- std_upa(nars$NAME_3)
if (nrow(nars) == 0 || anyNA(nars$Upazila)) {
  print(nars$NAME_3)
  stop("Upazila names in the boundary file were not recognised.")
}
nars      <- nars |> group_by(Upazila) |> summarise(.groups = "drop")
nars_m    <- st_transform(nars, crs_m)
nars_ll   <- st_transform(nars, crs_ll)
district  <- bd2[grepl("nars", bd2$NAME_2, ignore.case = TRUE), ]

## ---- 4. Coordinate check (positions are never altered) ------------------
pts_ll <- st_as_sf(markets, coords = c("Longitude", "Latitude"),
                   crs = crs_ll, remove = FALSE)
pts_m  <- st_transform(pts_ll, crs_m)
xy     <- st_coordinates(pts_m)

dist_upa <- st_distance(pts_m, nars_m)               # market x upazila, m
dist_upa <- matrix(as.numeric(dist_upa), nrow = nrow(markets))
own      <- match(markets$Upazila, nars_m$Upazila)
m_dist   <- as.matrix(dist(xy)); diag(m_dist) <- Inf

check <- data.frame(
  No = markets$No, Market = markets$Market, Stated_upazila = markets$Upazila,
  Latitude = markets$Latitude, Longitude = markets$Longitude,
  Located_in = apply(dist_upa, 1, function(d)
    if (min(d) == 0) nars_m$Upazila[which.min(d)] else "outside district"),
  Metres_outside_stated = round(dist_upa[cbind(seq_len(nrow(markets)), own)]),
  Nearest_market_No = markets$No[apply(m_dist, 1, which.min)],
  Nearest_market_m  = round(apply(m_dist, 1, min)))
check$Problem <- trimws(paste(
  ifelse(check$Metres_outside_stated > 500, "UPAZILA MISMATCH;", ""),
  ifelse(check$Nearest_market_m < 150, "POSSIBLE DUPLICATE POINT;", "")))
write.csv(check, "Fig1_coordinate_check.csv", row.names = FALSE)

## ---- 5. Number circles: offset crowded ones, keep true location ---------
min_gap <- 1900     # minimum spacing between circle centres, m
leader  <- 2300     # initial offset of a crowded circle, m

cluster <- cutree(hclust(dist(xy), method = "single"), h = min_gap)
crowded <- cluster %in% cluster[duplicated(cluster)]
lab_xy  <- xy

for (cl in unique(cluster[crowded])) {
  i   <- which(cluster == cl)
  ctr <- colMeans(xy[i, , drop = FALSE])
  ang <- atan2(xy[i, 2] - ctr[2], xy[i, 1] - ctr[1])
  o   <- order(ang)
  ang[o] <- ang[o][1] + (seq_along(i) - 1) * 2 * pi / length(i)  # spread evenly
  lab_xy[i, ] <- xy[i, ] + leader * cbind(cos(ang), sin(ang))
}

push_away <- function(p, q, d_min) {          # move p until d_min from q
  v <- p - q; d <- sqrt(sum(v^2))
  if (d >= d_min) return(p)
  if (d == 0) { v <- c(1, 0); d <- 1 }
  q + v / d * d_min
}
for (it in 1:300) {
  for (a in which(crowded)) {
    for (b in seq_len(nrow(xy))) {
      if (a != b) lab_xy[a, ] <- push_away(lab_xy[a, ], lab_xy[b, ], min_gap)
      lab_xy[a, ] <- push_away(lab_xy[a, ], xy[b, ], 1300)   # keep dots visible
    }
  }
}

to_ll <- function(m) st_coordinates(st_transform(
  st_as_sf(data.frame(x = m[, 1], y = m[, 2]),
           coords = c("x", "y"), crs = crs_m), crs_ll))
circ_ll <- to_ll(lab_xy)

mk <- data.frame(
  No = markets$No, verified = markets$verified, crowded = crowded,
  lon = markets$Longitude, lat = markets$Latitude,
  clon = circ_ll[, 1], clat = circ_ll[, 2])

## ---- 6. Upazila names: never on top of a marker, dot or leader line -----
# Each name is treated as a rectangle of its real printed size.
m_per_mm <- 480                 # map scale on the printed page (slightly generous)
r_circle <- 2.4 * m_per_mm      # circle radius plus a small margin
r_dot    <- 0.8 * m_per_mm

leaders <- do.call(rbind, c(list(xy[0, ]), lapply(which(crowded), function(i)
  cbind(seq(xy[i, 1], lab_xy[i, 1], length.out = 20),
        seq(xy[i, 2], lab_xy[i, 2], length.out = 20)))))
obs   <- rbind(lab_xy, xy[crowded, , drop = FALSE], leaders)
obs_r <- c(rep(r_circle, nrow(lab_xy)), rep(r_dot, sum(crowded) + nrow(leaders)))

text_mm <- function(u) {        # width and height of the bold 8 pt name, mm
  grid::grid.newpage()
  g <- grid::textGrob(u, gp = grid::gpar(fontsize = 8, fontface = "bold"))
  c(grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
    3)
}
grDevices::pdf(NULL)
half <- lapply(upa_names, function(u) text_mm(u) * m_per_mm / 2)
invisible(grDevices::dev.off())
names(half) <- upa_names

placed  <- list()
upa_lab <- NULL
for (u in upa_names) {
  poly <- st_geometry(nars_m[nars_m$Upazila == u, ])
  g    <- st_make_grid(poly, cellsize = 300, what = "centers")
  g    <- g[lengths(st_intersects(g, poly)) > 0]
  gc   <- st_coordinates(g)
  hw <- half[[u]][1]; hh <- half[[u]][2]

  # gap between the name rectangle and the nearest marker / dot / line
  clear <- apply(gc, 1, function(p) {
    dx <- pmax(abs(obs[, 1] - p[1]) - hw, 0)
    dy <- pmax(abs(obs[, 2] - p[2]) - hh, 0)
    min(sqrt(dx^2 + dy^2) - obs_r)
  })
  for (q in placed)              # names must not touch each other either
    clear[abs(gc[, 1] - q[1]) < hw + q[3] &
          abs(gc[, 2] - q[2]) < hh + q[4]] <- -1

  # share of the name rectangle lying inside its own upazila
  probe <- expand.grid(dx = seq(-hw, hw, length.out = 9),
                       dy = c(-hh, 0, hh))
  pp <- st_as_sf(data.frame(x = rep(gc[, 1], each = nrow(probe)) + probe$dx,
                            y = rep(gc[, 2], each = nrow(probe)) + probe$dy),
                 coords = c("x", "y"), crs = crs_m)
  inside <- colMeans(matrix(lengths(st_intersects(pp, poly)) > 0,
                            nrow = nrow(probe)))
  d_edge <- as.numeric(st_distance(g, st_boundary(poly)))

  score <- ifelse(clear > 0, 1e6 * inside + pmin(clear, 2000) + d_edge, clear - 1e9)
  k <- which.max(score)
  if (clear[k] <= 0)
    warning("No overlap-free position for the name ", u)
  placed[[u]] <- c(gc[k, 1], gc[k, 2], hw, hh)
  ll <- to_ll(gc[k, , drop = FALSE])
  upa_lab <- rbind(upa_lab, data.frame(Upazila = u, lon = ll[1, 1],
                                       lat = ll[1, 2], clear_m = clear[k]))
}

## ---- 7. Shared theme and axis labels ------------------------------------
deg <- function(x, hemi) {
  m <- round(x * 60)
  sprintf("%d\u00b0%02d\u2032%s", m %/% 60, m %% 60, hemi)
}
lon_lab <- function(x) deg(x, "E")
lat_lab <- function(y) deg(y, "N")

# coordinate labels on all four sides
all_sides <- list(top = "E", right = "N", bottom = "E", left = "N")

theme_map <- theme_bw(base_size = base_pt) +
  theme(panel.grid       = element_blank(),
        axis.title       = element_blank(),
        axis.text        = element_text(size = base_pt, colour = "black"),
        axis.text.y.left  = element_text(angle = 90, hjust = 0.5),
        axis.text.y.right = element_text(angle = 270, hjust = 0.5),
        axis.ticks       = element_line(linewidth = 0.25),
        panel.border     = element_rect(linewidth = 0.5, colour = "black",
                                        fill = NA),
        plot.title       = element_text(size = 9, face = "bold"),
        plot.margin      = margin(1, 1, 1, 1, "mm"))

## ---- 8. Panel (b): Narsingdi district -----------------------------------
bb  <- st_bbox(nars_ll)
pad <- 0.025

map_b <- ggplot() +
  geom_sf(data = bd2, fill = "grey93", colour = "grey65", linewidth = 0.25) +
  geom_sf(data = nars_ll, aes(fill = Upazila),
          colour = "grey25", linewidth = 0.3) +
  geom_sf(data = district, fill = NA, colour = "black", linewidth = 0.6) +
  scale_fill_manual(values = pal, guide = "none") +
  geom_text(data = upa_lab, aes(lon, lat, label = Upazila),
            fontface = "bold", size = txt(8), colour = "grey10") +
  geom_segment(data = mk[mk$crowded, ],
               aes(x = lon, y = lat, xend = clon, yend = clat),
               linewidth = 0.25, colour = "black") +
  geom_point(data = mk[mk$crowded, ], aes(lon, lat), size = 0.9) +
  geom_point(data = mk, aes(clon, clat), shape = 21, size = 4.9,
             stroke = 0.4, colour = "white",
             fill = ifelse(mk$verified, "#08306B", "#FFD400")) +
  geom_text(data = mk, aes(clon, clat, label = No),
            size = txt(6.5), fontface = "bold",
            colour = ifelse(mk$verified, "white", "black")) +
  annotation_scale(location = "bl", width_hint = 0.25,
                   text_cex = 0.6, height = unit(1.5, "mm")) +
  annotation_north_arrow(location = "tr", which_north = "true",
                         height = unit(10, "mm"), width = unit(8, "mm"),
                         style = north_arrow_orienteering(text_size = 8)) +
  scale_x_continuous(breaks = seq(90.6, 90.9, 0.1), labels = lon_lab) +
  scale_y_continuous(breaks = seq(23.8, 24.2, 0.1), labels = lat_lab) +
  coord_sf(crs = crs_ll,
           xlim = unname(c(bb["xmin"] - pad, bb["xmax"] + pad)),
           ylim = unname(c(bb["ymin"] - pad, bb["ymax"] + pad)),
           expand = FALSE, label_axes = all_sides) +
  guides(x.sec = guide_axis(), y.sec = guide_axis()) +
  labs(title = "(b) Narsingdi district") +
  theme_map

## ---- 9. Panel (a): Bangladesh locator -----------------------------------
map_a <- ggplot() +
  geom_sf(data = bd2, fill = "#EFE6D2", colour = "grey55", linewidth = 0.1) +
  geom_sf(data = district, fill = "#D55E00", colour = "black",
          linewidth = 0.25) +
  annotate("rect",
           xmin = unname(bb["xmin"]) - 0.08, xmax = unname(bb["xmax"]) + 0.08,
           ymin = unname(bb["ymin"]) - 0.08, ymax = unname(bb["ymax"]) + 0.08,
           fill = NA, colour = "black", linewidth = 0.5) +
  annotation_scale(location = "bl", width_hint = 0.3,
                   text_cex = 0.6, height = unit(1.5, "mm")) +
  scale_x_continuous(breaks = c(89, 91), labels = lon_lab) +
  scale_y_continuous(breaks = c(22, 24, 26), labels = lat_lab) +
  coord_sf(crs = crs_ll, label_axes = all_sides) +
  guides(x.sec = guide_axis(), y.sec = guide_axis()) +
  labs(title = "(a) Bangladesh") +
  theme_map

## ---- 10. Market key -----------------------------------------------------
# two columns, three upazilas in each
key_head <- list()
key_item <- list()
y_col    <- c(0, 0)
for (k in seq_along(upa_names)) {
  col <- if (k <= 3) 1 else 2
  x   <- c(0, 0.50)[col]
  d   <- markets[markets$Upazila == upa_names[k], ]
  key_head[[k]] <- data.frame(x = x, y = y_col[col], label = upa_names[k])
  if (nrow(d))
    key_item[[k]] <- data.frame(x = x, y = y_col[col] - seq_len(nrow(d)),
                                label = paste0(d$No, ". ", d$Market))
  y_col[col] <- y_col[col] - nrow(d) - 1.6
}
key_head <- do.call(rbind, key_head)
key_item <- do.call(rbind, key_item)
y_leg    <- min(y_col) - 0.2

map_key <- ggplot() +
  geom_point(data = key_head, aes(x + 0.012, y), shape = 22, size = 2.6,
             stroke = 0.25, fill = pal[key_head$label]) +
  geom_text(data = key_head, aes(x + 0.04, y, label = label),
            hjust = 0, size = txt(base_pt), fontface = "bold") +
  geom_text(data = key_item, aes(x, y, label = label),
            hjust = 0, size = txt(base_pt)) +
  annotate("point", x = 0.012, y = y_leg, shape = 21, size = 3,
           fill = "#08306B", colour = "white") +
  annotate("text", x = 0.04, y = y_leg, hjust = 0, size = txt(base_pt),
           label = "Sampled fish market") +
  annotate("segment", x = 0.00, xend = 0.035, y = y_leg - 1, yend = y_leg - 1,
           linewidth = 0.25) +
  annotate("point", x = 0.00, y = y_leg - 1, size = 0.9) +
  annotate("text", x = 0.04, y = y_leg - 1, hjust = 0, size = txt(base_pt),
           label = "Exact location of an offset marker") +
  annotate("segment", x = 0.00, xend = 0.035, y = y_leg - 2, yend = y_leg - 2,
           linewidth = 0.3, colour = "grey25") +
  annotate("text", x = 0.04, y = y_leg - 2, hjust = 0, size = txt(base_pt),
           label = "Upazila boundary") +
  annotate("segment", x = 0.00, xend = 0.035, y = y_leg - 3, yend = y_leg - 3,
           linewidth = 0.8, colour = "black") +
  annotate("text", x = 0.04, y = y_leg - 3, hjust = 0, size = txt(base_pt),
           label = "Narsingdi district boundary") +
  annotate("point", x = 0.012, y = y_leg - 4, shape = 22, size = 2.6,
           stroke = 0.25, fill = "grey93") +
  annotate("text", x = 0.04, y = y_leg - 4, hjust = 0, size = txt(base_pt),
           label = "Neighbouring districts (panel b)") +
  scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(y_leg - 4.6, 0.6), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  theme_void()

if (any(!markets$verified))
  map_key <- map_key +
    labs(caption = "Yellow marker: position not yet verified") +
    theme(plot.caption = element_text(size = base_pt, hjust = 0))

## ---- 11. Assemble and export --------------------------------------------
left <- wrap_plots(map_a, map_key, ncol = 1, heights = c(1, 1.15))
fig  <- wrap_plots(left, map_b, ncol = 2, widths = c(1, 1.75))

save_fig <- function(file, ...)
  ggsave(file, fig, width = fig_w, height = fig_h, units = "mm",
         bg = "white", ...)

save_fig("Fig1_study_area.tif", dpi = 600, compression = "lzw")
save_fig("Fig1_study_area.png", dpi = 300)
save_fig("Fig1_study_area.pdf",
         device = if (capabilities("cairo")) cairo_pdf else "pdf")

## ---- 12. Report ---------------------------------------------------------
problems <- check[check$Problem != "", ]
if (nrow(problems)) {
  message("\n*** CHECK THESE MARKETS BEFORE SUBMISSION ***")
  print(problems[, c("No", "Market", "Stated_upazila", "Located_in",
                     "Metres_outside_stated", "Nearest_market_No",
                     "Nearest_market_m", "Problem")], row.names = FALSE)
} else {
  message("All markets fall inside their stated upazila.")
}
message("Upazila names overlapping a marker: ", sum(upa_lab$clear_m <= 0))
message("Saved Fig1_study_area (.tif, .png, .pdf) in ", getwd())
