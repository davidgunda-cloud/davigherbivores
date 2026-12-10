# ---- Satellite greenness (Sentinel-2 NDVI) and maps: used by plugins/87_maps_ndvi.R ----
# Reads the CSV files made by DaviGherbivores_NDVI_EarthEngine.js:
#   point_id, lat, lon, NDVI_sampling, NDVI_2025_01, NDVI_2025_02, ...
# Base R only, so the numbers can be checked without Shiny.

# one row per GPS point: site, plot, lat, lon, ndvi (during fieldwork) and one column per month (m2025_01, ...)
std_ndvi <- function(df, name = "") {
  nm <- tolower(names(df))
  site <- txt(pick(df, "^site"))
  if (all(is.na(site))) site <- rep(site_from_name(name), nrow(df))
  site[is.na(site)] <- "Site not given"
  out <- data.frame(site = site, plot = txt(pick(df, "^point ?id$", "^plot", "^id$")),
                    lat = num(pick(df, "^lat")), lon = num(pick(df, "^lon")),
                    ndvi = num(pick(df, "^ndvi ?sampling", "^ndvi$")), stringsAsFactors = FALSE)
  mi <- grep("^ndvi ?[0-9]{4} ?[0-9]{2}$", nm)
  for (i in mi) {
    ym <- regmatches(nm[i], regexpr("[0-9]{4} ?[0-9]{2}$", nm[i]))
    out[[paste0("m", substr(ym, 1, 4), "_", substr(ym, nchar(ym) - 1, nchar(ym)))]] <- num(df[[i]])
  }
  for (v in grep("^ndvi|^m[0-9]", names(out), value = TRUE)) out[[v]][!is.na(out[[v]]) & (out[[v]] < -1 | out[[v]] > 1)] <- NA
  out[!is.na(out$plot) & !is.na(out$lat) & !is.na(out$lon), , drop = FALSE]
}

ndvi_month_cols <- function(nd) sort(grep("^m[0-9]{4}_[0-9]{2}$", names(nd), value = TRUE))
month_date <- function(m) as.Date(paste0(substr(m, 2, 5), "-", substr(m, 7, 8), "-15"))

# median and quartiles across the points of each site, per month
ndvi_monthly <- function(nd) {
  mc <- ndvi_month_cols(nd); if (!length(mc) || !nrow(nd)) return(data.frame())
  do.call(rbind, lapply(split(nd, nd$site), function(z) do.call(rbind, lapply(mc, function(m) {
    v <- z[[m]][!is.na(z[[m]])]
    data.frame(site = z$site[1], month = month_date(m), n = length(v),
               med = if (length(v)) stats::median(v) else NA, q1 = if (length(v)) stats::quantile(v, 0.25, names = FALSE) else NA,
               q3 = if (length(v)) stats::quantile(v, 0.75, names = FALSE) else NA, stringsAsFactors = FALSE) }))))
}

# fieldwork period per site: from the dates in the browsing data, else the month whose NDVI equals the NDVI_sampling column
ndvi_guess_period <- function(nd, d = NULL) {
  out <- character(0)
  for (s in sort(unique(nd$site))) {
    k <- site_key(s); dt <- as.Date(character(0))
    if (!is.null(d)) for (tb in c("avail", "plants")) {
      x <- d[[tb]]; if (nrow(x) && "date" %in% names(x)) dt <- c(dt, as.Date(x$date[site_key(x$site) %in% k]))
    }
    dt <- dt[!is.na(dt)]
    if (length(dt)) { out[s] <- paste(format(min(dt), "%Y-%m"), "to", format(max(dt), "%Y-%m")); next }
    z <- nd[nd$site == s, ]; best <- NA; be <- Inf
    for (m in ndvi_month_cols(z)) { e <- mean(abs(z[[m]] - z$ndvi), na.rm = TRUE); if (is.finite(e) && e < be) { be <- e; best <- m } }
    out[s] <- if (!is.na(best) && be < 0.002) { ym <- paste0(substr(best, 2, 5), "-", substr(best, 7, 8)); paste(ym, "to", ym) } else ""
  }
  out
}
# "Makuyuni WP: 2026-08 to 2026-08" (one per line) -> site, start, end
parse_periods <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(data.frame())
  l <- trimws(unlist(strsplit(x, "[\n;]"))); l <- l[grepl(":", l)]
  r <- lapply(l, function(s) {
    site <- trimws(sub(":.*$", "", s)); ym <- regmatches(s, gregexpr("[0-9]{4}-[0-9]{1,2}", s))[[1]]
    if (!length(ym)) return(NULL)
    a <- as.Date(paste0(ym[1], "-01")); b <- as.Date(paste0(ym[length(ym)], "-01"))
    b <- seq(b, by = "month", length.out = 2)[2]                         # to the end of the last month
    data.frame(site = site, start = a, end = b, stringsAsFactors = FALSE) })
  do.call(rbind, r)
}

# browsing per plot joined to the NDVI points (only for the sites whose plot numbers are the GPS point numbers)
ndvi_plot_table <- function(b, nd, sites, species = "All species") {
  if (!nrow(b) || !nrow(nd)) return(data.frame())
  if (!identical(species, "All species")) b <- b[b$species %in% species, , drop = FALSE]
  nd$plot_k <- plot_key(nd$site, nd$plot)
  nd <- nd[site_key(nd$site) %in% site_key(sites), , drop = FALSE]
  b <- b[!is.na(b$plot) & b$plot %in% nd$plot_k, , drop = FALSE]
  if (!nrow(b)) return(data.frame())
  a <- stats::aggregate(cbind(a, u, records = 1) ~ plot, data = b[, c("plot", "a", "u")], FUN = sum)
  out <- merge(a, nd[, c("plot_k", "site", "plot", "lat", "lon", "ndvi")], by.x = "plot", by.y = "plot_k")
  names(out)[names(out) == "plot.y"] <- "plotid"
  out$rate <- out$u / out$a
  out[!is.na(out$ndvi), , drop = FALSE]
}

# does browsing change with NDVI? binomial GLMM (plot as random effect) on the browsing rows; site added when there are several
ndvi_test <- function(b, pt) {
  if (nrow(pt) < 4 || length(unique(pt$ndvi)) < 2) return(NULL)
  y <- merge(b, pt[, c("plot", "ndvi")], by = "plot"); y$site <- sub(" \\|.*$", "", y$plot)
  ms <- length(unique(y$site)) > 1
  y$ndvi10 <- y$ndvi * 10                                              # effects per 0.1 NDVI
  f0 <- if (ms) cbind(u, nu) ~ site else cbind(u, nu) ~ 1
  f1 <- if (ms) cbind(u, nu) ~ site + ndvi10 else cbind(u, nu) ~ ndvi10
  r <- cmp_lrt(f0, f1, y)
  g <- tryCatch(stats::glm(stats::update(f1, cbind(u, a - u) ~ .), family = stats::binomial, data = y), error = function(e) NULL)
  or <- if (!is.null(g)) exp(stats::coef(g)[["ndvi10"]]) else NA
  sp <- suppressWarnings(stats::cor.test(pt$rate, pt$ndvi, method = "spearman", exact = FALSE))
  list(lrt = r, or = or, rho = unname(sp$estimate), rho_p = sp$p.value, n = nrow(pt), multi = ms)
}

# one row per site: greenness during fieldwork and overall browsing (all browsing rows of that site, linked or not)
ndvi_site_table <- function(nd, b) {
  s <- do.call(rbind, lapply(split(nd, nd$site), function(z) {
    v <- z$ndvi[!is.na(z$ndvi)]
    data.frame(site = z$site[1], key = site_key(z$site[1]), points = nrow(z), ndvi = if (length(v)) mean(v) else NA,
               sd = if (length(v) > 1) stats::sd(v) else NA, stringsAsFactors = FALSE) }))
  if (nrow(b)) {
    b$key <- site_key(b$site)
    a <- stats::aggregate(cbind(a, u) ~ key, data = b[, c("key", "a", "u")], FUN = sum)
    s <- merge(s, a, by = "key", all.x = TRUE)
  } else { s$a <- NA; s$u <- NA }
  s$rate <- s$u / s$a; s$lo <- ifelse(is.na(s$a), NA, ci_lo(s$u, s$a)); s$hi <- ifelse(is.na(s$a), NA, ci_hi(s$u, s$a))
  s[order(s$ndvi), setdiff(names(s), "key")]
}

# a table QGIS can open as a point layer (Layer > Add Layer > Delimited Text, X = lon, Y = lat, EPSG:4326)
ndvi_qgis <- function(nd, pt) {
  out <- data.frame(site = nd$site, point_id = nd$plot, lat = nd$lat, lon = nd$lon, ndvi_fieldwork = round(nd$ndvi, 4), stringsAsFactors = FALSE)
  if (nrow(pt)) {
    k <- plot_key(nd$site, nd$plot); i <- match(k, pt$plot)
    out$shoots_available <- pt$a[i]; out$shoots_browsed <- pt$u[i]; out$pct_browsed <- round(100 * pt$rate[i], 1)
  }
  for (m in ndvi_month_cols(nd)) out[[paste0("ndvi_", substr(m, 2, 8))]] <- round(nd[[m]], 4)
  out
}

# a round scale-bar length (km) for a map of this width
nice_km <- function(lon_range, lat) {
  w <- diff(lon_range) * 111.32 * cos(lat * pi / 180)
  c(0.1, 0.2, 0.25, 0.5, 1, 2, 2.5, 5, 10, 20, 25, 50, 100)[findInterval(w / 4, c(0, 0.15, 0.22, 0.35, 0.75, 1.5, 2.2, 3.5, 7.5, 15, 22, 35, 75))]
}

# ---- A finished map: NDVI image (.tif) as background, plots on top, legend, scale bar, north arrow, source line ----
# z: the GPS points of one site (lon, lat, value = colour value, size = shoots); mode: "plain", "browse" or "ndvi"
nice_m <- function(width_m) { c(100, 200, 250, 500, 1000, 2000, 2500, 5000, 10000, 20000, 25000, 50000)[findInterval(width_m / 4, c(0, 150, 220, 350, 750, 1500, 2200, 3500, 7500, 15000, 22000, 35000))] }

ndvi_raster_map <- function(z, path, mode = "plain", title = NULL, credit = "", value_lab = "Plot value", ndvi_lim = c(0.1, 0.8)) {
  r <- terra::rast(path)[[1]]
  if (terra::ncell(r) > 1.5e6) r <- terra::aggregate(r, fact = ceiling(sqrt(terra::ncell(r) / 1.5e6)), fun = "mean", na.rm = TRUE)
  rd <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE); names(rd)[3] <- "ndvi"
  rd$ndvi <- pmin(pmax(rd$ndvi, ndvi_lim[1]), ndvi_lim[2])
  v <- terra::project(terra::vect(z, geom = c("lon", "lat"), crs = "EPSG:4326"), terra::crs(r))
  xy <- terra::crds(v); z$x <- xy[, 1]; z$y <- xy[, 2]
  ex <- as.vector(terra::ext(r)); xr <- ex[1:2]; yr <- ex[3:4]; w <- diff(xr); h <- diff(yr)
  sb <- nice_m(w); x0 <- xr[1] + 0.05 * w; y0 <- yr[1] + 0.05 * h
  cr <- terra::crs(r, describe = TRUE)
  g <- ggplot() +
    geom_raster(data = rd, aes(x = x, y = y, fill = ndvi)) +
    scale_fill_gradientn(colours = c("#a50026", "#f46d43", "#fdae61", "#fee08b", "#d9ef8b", "#a6d96a", "#66bd63", "#1a9850"),
                         limits = ndvi_lim, breaks = pretty(ndvi_lim, 4), name = "NDVI\n(fieldwork)",
                         guide = guide_colourbar(order = 1, barheight = grid::unit(4, "cm")))
  nas <- if (mode == "browse") z[is.na(z$value), , drop = FALSE] else z
  if (nrow(nas)) g <- g + geom_point(data = nas, aes(x = x, y = y, shape = "Survey plots"), fill = "white", colour = "black", size = 1.7, stroke = 0.35)
  if (mode == "browse") {
    ok <- z[!is.na(z$value), , drop = FALSE]
    g <- g + geom_point(data = ok, aes(x = x, y = y), colour = "black", size = 3.1) +
      geom_point(data = ok, aes(x = x, y = y, colour = value), size = 2.3) +
      scale_colour_gradientn(colours = c("#ffffff", "#c6dbef", "#6baed6", "#2171b5", "#08306b"), limits = c(0, 1), labels = pct_axis,
                             name = "% shoots\nbrowsed", guide = guide_colourbar(order = 2, barheight = grid::unit(3, "cm")))
  }
  g <- g + scale_shape_manual(values = c("Survey plots" = 21), name = NULL, guide = guide_legend(order = 3))
  g + annotate("rect", xmin = x0 - 0.01 * w, xmax = x0 + sb + 0.01 * w, ymin = y0 - 0.02 * h, ymax = y0 + 0.055 * h, fill = "white", alpha = 0.8) +
    annotate("rect", xmin = x0, xmax = x0 + sb / 2, ymin = y0, ymax = y0 + 0.012 * h, fill = "black", colour = "black") +
    annotate("rect", xmin = x0 + sb / 2, xmax = x0 + sb, ymin = y0, ymax = y0 + 0.012 * h, fill = "white", colour = "black") +
    annotate("text", x = c(x0, x0 + sb / 2, x0 + sb), y = y0 + 0.03 * h, size = 3,
             label = if (sb >= 1000) c("0", format(sb / 2000), paste(format(sb / 1000), "km")) else c("0", format(sb / 2), paste(sb, "m"))) +
    annotate("polygon", x = xr[2] - 0.07 * w + c(-0.02, 0, 0.02, 0) * w, y = yr[2] - 0.12 * h + c(0, 0.07, 0, 0.018) * h, fill = "black") +
    annotate("text", x = xr[2] - 0.07 * w, y = yr[2] - 0.035 * h, label = "N", fontface = "bold", size = 4.5) +
    coord_equal(xlim = xr, ylim = yr, expand = FALSE) +
    scale_x_continuous(labels = function(b) format(b / 1000, trim = TRUE)) + scale_y_continuous(labels = function(b) format(b / 1000, trim = TRUE)) +
    labs(x = paste0("Easting (km, ", cr$name, ")"), y = "Northing (km)", title = title,
         caption = paste0("NDVI: Copernicus Sentinel-2 surface reflectance, cloud-masked median, processed in Google Earth Engine (10 m). ",
                          "Projection: ", cr$name, " (", cr$authority, ":", cr$code, ").", if (nzchar(credit)) paste0(" Map: ", credit, "."))) +
    theme_dg() + theme(panel.grid = element_blank(), panel.border = element_rect(fill = NA, colour = "black", linewidth = 0.6),
                       plot.caption = element_text(size = 7.5, hjust = 0, colour = "#4a5545"), legend.position = "right")
}

# ---- Study-area maps: the country with the study sites, and the layout of the plots (transects) ----
# needs the 'maps' package (country outlines, lakes and capitals, all offline); 'patchwork' to put two maps side by side
north_arrow <- function(x, y, w, h) list(
  annotate("polygon", x = x + c(-0.025, 0, 0.025, 0) * w, y = y + c(0, 0.08, 0, 0.02) * h, fill = "black"),
  annotate("text", x = x, y = y + 0.115 * h, label = "N", fontface = "bold", size = 4))
scale_bar_deg <- function(xr, yr) {               # a scale bar for a map in degrees (coord_quickmap)
  lat0 <- mean(yr); w <- diff(xr); h <- diff(yr)
  km <- c(0.1, 0.2, 0.25, 0.5, 1, 2, 2.5, 5, 10, 20, 25, 50, 100, 200, 250, 500)
  kmw <- w * 111.32 * cos(lat0 * pi / 180)
  k <- km[max(1, findInterval(kmw / 4, km))]; dl <- k / (111.32 * cos(lat0 * pi / 180))
  x0 <- xr[1] + 0.05 * w; y0 <- yr[1] + 0.05 * h
  list(annotate("rect", xmin = x0, xmax = x0 + dl / 2, ymin = y0, ymax = y0 + 0.012 * h, fill = "black", colour = "black"),
       annotate("rect", xmin = x0 + dl / 2, xmax = x0 + dl, ymin = y0, ymax = y0 + 0.012 * h, fill = "white", colour = "black"),
       annotate("text", x = c(x0, x0 + dl / 2, x0 + dl), y = y0 + 0.035 * h, size = 2.9,
                label = if (k >= 1) c("0", format(k / 2), paste(format(k), "km")) else c("0", format(k * 500), paste(k * 1000, "m"))))
}

country_map <- function(ctry, sites, highlight = NULL) {
  w <- ggplot2::map_data("world"); cn <- w[w$region == ctry, ]
  if (!nrow(cn)) stop("no outline found for '", ctry, "'.")
  lk <- tryCatch(ggplot2::map_data("lakes"), error = function(e) NULL)
  xr <- range(cn$long); yr <- range(cn$lat); px <- diff(xr) * 0.12; py <- diff(yr) * 0.12
  xr <- xr + c(-px, px); yr <- yr + c(-py, py)
  wc <- get("world.cities", envir = asNamespace("maps"))
  cap <- wc[wc$country.etc == ctry & wc$capital == 1, , drop = FALSE]
  s <- sites[sites$country == ctry, , drop = FALSE]
  s$hl <- if (is.null(highlight)) TRUE else s$site %in% highlight
  g <- ggplot() + geom_polygon(data = w, aes(x = long, y = lat, group = group), fill = "#f1f1ec", colour = "#a3ab9c", linewidth = 0.2) +
    geom_polygon(data = cn, aes(x = long, y = lat, group = group), fill = "#dfe9d3", colour = "#2f5d3a", linewidth = 0.45)
  if (!is.null(lk)) g <- g + geom_polygon(data = lk, aes(x = long, y = lat, group = group), fill = "#cfe3f3", colour = "#7aa6c8", linewidth = 0.15)
  if (nrow(cap)) g <- g + geom_point(data = cap, aes(x = long, y = lat), shape = 22, fill = "black", size = 1.8) +
    geom_text(data = cap, aes(x = long, y = lat, label = name), size = 3, vjust = -0.9, fontface = "italic")
  g <- g + geom_point(data = s, aes(x = lon, y = lat, fill = hl), shape = 24, size = 3.4, colour = "black", show.legend = FALSE) +
    scale_fill_manual(values = c(`TRUE` = "#c0392b", `FALSE` = "#f2b8ad"))
  g <- g + (if (requireNamespace("ggrepel", quietly = TRUE))
      ggrepel::geom_label_repel(data = s, aes(x = lon, y = lat, label = site), size = 3.2, min.segment.length = 0, box.padding = 0.6, seed = 1)
    else geom_label(data = s, aes(x = lon, y = lat, label = site), size = 3.2, vjust = -0.6))
  g + scale_bar_deg(xr, yr) + north_arrow(xr[2] - 0.07 * diff(xr), yr[2] - 0.17 * diff(yr), diff(xr), diff(yr)) +
    coord_quickmap(xlim = xr, ylim = yr, expand = FALSE) +
    labs(x = "Longitude (°)", y = "Latitude (°)", title = ctry) +
    theme_dg() + theme(panel.background = element_rect(fill = "#e4f0f8"), panel.grid = element_line(colour = "#ffffff", linewidth = 0.3),
                       panel.border = element_rect(fill = NA, colour = "black", linewidth = 0.6))
}

# the plots of one site on a plain background: how the transects are arranged (labels = every n-th point number)
layout_map <- function(z, title = NULL, label_every = 0) {
  xr <- range(z$lon); yr <- range(z$lat); pad <- max(diff(xr), diff(yr)) * 0.08 + 1e-4
  xr <- xr + c(-pad, pad); yr <- yr + c(-pad, pad)
  g <- ggplot(z, aes(x = lon, y = lat)) + geom_point(shape = 21, fill = "#2f5d3a", colour = "white", size = 2, stroke = 0.3)
  if (label_every > 0) {
    n <- suppressWarnings(as.numeric(z$plot)); lab <- z[!is.na(n) & (n %% label_every == 0 | n == 1), , drop = FALSE]
    g <- g + geom_text(data = lab, aes(label = plot), size = 2.5, vjust = -0.9, colour = "#3a3a3a")
  }
  g + scale_bar_deg(xr, yr) + north_arrow(xr[2] - 0.06 * diff(xr), yr[2] - 0.16 * diff(yr), diff(xr), diff(yr)) +
    coord_quickmap(xlim = xr, ylim = yr, expand = FALSE) +
    labs(x = "Longitude (°)", y = "Latitude (°)", title = title,
         caption = paste0(nrow(z), " plots (GPS, WGS 84).")) +
    theme_dg() + theme(panel.border = element_rect(fill = NA, colour = "black", linewidth = 0.6), plot.caption = element_text(size = 8, hjust = 0))
}
