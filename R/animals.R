# ---- Linking browsing to animals (animal signs and camera traps): used by plugins/65_browsing_animals.R ----
# Base R, so the numbers can be checked without Shiny.

# "Makuyuni WP", "Makuyuni (Tanzania)" -> "makuyuni"; "Valkó Forest" -> "valko": lets files that name a site differently match
site_key <- function(s) {
  s <- tolower(trimws(sub("\\s*\\([^)]*\\)\\s*$", "", as.character(s))))
  s <- iconv(s, "UTF-8", "ASCII//TRANSLIT", sub = ""); s <- gsub("[^a-z0-9 ]", "", s)
  w <- sub("\\s.*$", "", s)
  ifelse(is.na(w) | w == "", NA_character_, w)
}
plot_key <- function(site, plot) {
  p <- tolower(trimws(as.character(plot))); p <- sub("^(plot|p)\\s*", "", p)
  ifelse(is.na(p) | p == "" | is.na(site_key(site)), NA_character_, paste(site_key(site), p, sep = " | "))
}

# browsing records with a plot key (from the availability sheet or plant records)
an_browse <- function(d, basis) {
  if (basis == "avail") {
    x <- d$avail; if (is.null(x) || !nrow(x)) return(data.frame())
    out <- data.frame(site = x$site, plotid = x$plot, species = x$species, a = x$avail, u = x$browsed,
                      height_class = as.character(x$height_class), stringsAsFactors = FALSE)
  } else {
    x <- d$plants; if (is.null(x) || !nrow(x)) return(data.frame())
    if (basis == "shoots") { x <- x[!is.na(x$shootsTotal) & x$shootsTotal > 0, , drop = FALSE]; if (!nrow(x)) return(data.frame())
      a <- x$shootsTotal; u <- pmin(a, ifelse(x$used, ifelse(is.na(x$shootsBrowsed), 0, x$shootsBrowsed), 0))
    } else { a <- rep(1L, nrow(x)); u <- as.integer(x$used) }
    out <- data.frame(site = x$site, plotid = x$plot, species = x$species, a = a, u = u,
                      height_class = as.character(height_bin(x$height)), stringsAsFactors = FALSE)
  }
  out$plot <- plot_key(out$site, out$plotid)
  out[!is.na(out$plot) & out$a > 0, , drop = FALSE]
}

# signs per plot and animal (sites without any sign record are left out, so their plots aren't counted as 'no signs')
an_signs <- function(s) {
  if (is.null(s) || !nrow(s)) return(data.frame())
  s$plot <- plot_key(s$site, s$plot); s <- s[!is.na(s$plot), , drop = FALSE]
  if (!nrow(s)) return(data.frame())
  s$count[is.na(s$count)] <- 1
  a <- stats::aggregate(count ~ plot + animal, data = s, FUN = sum)
  a$sitek <- sub(" \\|.*$", "", a$plot); a
}

# camera detections -> independent events (same camera and species within 'gap' minutes = one event), and trap-nights per camera
an_cam_events <- function(cm, gap = 30) {
  if (is.null(cm) || !nrow(cm)) return(list(ev = data.frame(), cams = data.frame()))
  cm$plot <- plot_key(cm$site, cm$plot)
  cm$cam <- paste(site_key(cm$site), cm$camId)
  # trap-nights: column, else setup -> collected, else first -> last photo
  cams <- do.call(rbind, lapply(split(cm, cm$cam), function(z) {
    tn <- suppressWarnings(max(z$trapNights, na.rm = TRUE)); src <- "recorded"
    if (!is.finite(tn) || tn <= 0) {
      s0 <- suppressWarnings(min(z$setup, na.rm = TRUE)); s1 <- suppressWarnings(max(z$collected, na.rm = TRUE))
      if (is.finite(s0) && is.finite(s1)) { tn <- as.numeric(s1 - s0); src <- "setup to collection" }
      else { t <- z$time[!is.na(z$time)]; tn <- if (length(t)) max(1, ceiling(as.numeric(difftime(max(t), min(t), units = "days")))) else NA; src <- "first to last photo (minimum)" }
    }
    data.frame(cam = z$cam[1], camId = z$camId[1], site = z$site[1], plot = z$plot[1], trap_nights = tn, tn_source = src, stringsAsFactors = FALSE) }))
  d <- cm[!is.na(cm$species) & cm$species != "" & !is.na(cm$time), , drop = FALSE]
  if (!nrow(d)) return(list(ev = data.frame(), cams = cams))
  d <- d[order(d$cam, d$species, d$time), ]
  newev <- c(TRUE, d$cam[-1] != d$cam[-nrow(d)] | d$species[-1] != d$species[-nrow(d)] |
                   as.numeric(difftime(d$time[-1], d$time[-nrow(d)], units = "mins")) > gap)
  d$event <- cumsum(newev)
  ev <- stats::aggregate(cbind(n = ifelse(is.na(count), 1, count)) ~ event + cam + plot + species, data = d, FUN = max)
  list(ev = ev, cams = cams)
}
# events per 100 trap-nights per plot and animal
an_cam_plot <- function(ce) {
  if (!nrow(ce$cams)) return(data.frame())
  tn <- stats::aggregate(trap_nights ~ plot, data = ce$cams[!is.na(ce$cams$plot) & !is.na(ce$cams$trap_nights), ], FUN = sum)
  if (!nrow(ce$ev)) return(data.frame())
  ev <- ce$ev; ev$events <- 1
  e <- stats::aggregate(events ~ plot + species, data = ev, FUN = sum)
  names(e)[2] <- "animal"
  e <- merge(e, tn, by = "plot"); e$rai <- 100 * e$events / e$trap_nights
  # plots with a camera but no events of an animal: 0
  full <- merge(expand.grid(plot = tn$plot, animal = unique(e$animal), stringsAsFactors = FALSE), e[, c("plot", "animal", "events", "rai")], all.x = TRUE)
  full$events[is.na(full$events)] <- 0; full$rai[is.na(full$rai)] <- 0
  merge(full, tn, by = "plot")
}

# one row per plot: browsing and the animal index (signs counted, or camera events per 100 trap-nights) of one animal or all animals
an_plot_table <- function(b, idx, animal = "All animals", value = "count") {
  pb <- stats::aggregate(cbind(records = 1, a, u) ~ plot, data = b[, c("plot", "a", "u")], FUN = sum)
  pb$rate <- pb$u / pb$a
  if (!nrow(idx)) return(data.frame())
  z <- if (animal == "All animals") stats::aggregate(idx[[value]], list(plot = idx$plot), sum) else { w <- idx[idx$animal == animal, , drop = FALSE]
    if (!nrow(w)) data.frame(plot = character(0), x = numeric(0)) else stats::aggregate(w[[value]], list(plot = w$plot), sum) }
  names(z)[2] <- "index"
  # only plots in sites (signs) or with cameras (camera index) that were surveyed
  surveyed <- if ("sitek" %in% names(idx)) sub(" \\|.*$", "", pb$plot) %in% unique(idx$sitek) else pb$plot %in% unique(idx$plot)
  pb <- pb[surveyed, , drop = FALSE]
  if (!nrow(pb)) return(data.frame())
  out <- merge(pb, z, by = "plot", all.x = TRUE); out$index[is.na(out$index)] <- 0
  lab <- tapply(as.character(b$site), sub(" \\|.*$", "", b$plot), function(v) v[1])   # show the site name as written in the browsing file
  out$site <- unname(lab[sub(" \\|.*$", "", out$plot)]); out$plotid <- sub("^.*\\| ", "", out$plot)
  out[order(out$site, suppressWarnings(as.numeric(out$plotid)), out$plotid), ]
}

# does browsing increase with the animal index? binomial GLM(M) on the records, with plot as random effect
an_test <- function(b, pt) {
  y <- merge(b, pt[, c("plot", "index")], by = "plot")
  if (length(unique(pt$index)) < 2 || nrow(pt) < 4) return(NULL)
  y$lidx <- log1p(y$index)
  r <- cmp_lrt(cbind(u, nu) ~ 1, cbind(u, nu) ~ lidx, y)
  slope <- tryCatch(stats::coef(stats::glm(cbind(u, a - u) ~ lidx, family = stats::binomial, data = y))[["lidx"]], error = function(e) NA)
  sp <- suppressWarnings(stats::cor.test(pt$rate, pt$index, method = "spearman", exact = FALSE))
  list(lrt = r, slope = slope, rho = unname(sp$estimate), rho_p = sp$p.value, n = nrow(pt))
}

# every animal: Spearman correlation between its index and plot browsing, with Benjamini-Hochberg adjusted p-values
an_by_animal <- function(b, idx, value = "count", min_plots = 3) {
  if (!nrow(idx)) return(data.frame())
  res <- do.call(rbind, lapply(sort(unique(idx$animal)), function(an) {
    pt <- an_plot_table(b, idx, an, value)
    if (!nrow(pt)) return(NULL)
    k <- sum(pt$index > 0)
    sp <- if (k >= min_plots && length(unique(pt$index)) > 1 && length(unique(pt$rate)) > 1)
      suppressWarnings(stats::cor.test(pt$rate, pt$index, method = "spearman", exact = FALSE)) else NULL
    pres <- pt$index > 0
    data.frame(animal = an, plots = nrow(pt), plots_present = k, total = sum(pt$index),
               browse_present = if (any(pres)) sum(pt$u[pres]) / sum(pt$a[pres]) else NA,
               browse_absent = if (any(!pres)) sum(pt$u[!pres]) / sum(pt$a[!pres]) else NA,
               rho = if (is.null(sp)) NA else unname(sp$estimate), p = if (is.null(sp)) NA else sp$p.value, stringsAsFactors = FALSE) }))
  if (is.null(res) || !nrow(res)) return(data.frame())
  res$p_adj <- stats::p.adjust(res$p, "BH")
  res[order(-res$rho, -res$total), ]
}

# % browsed per height class in plots with and without one animal
an_height <- function(b, pt, animal) {
  y <- merge(b[!is.na(b$height_class) & b$height_class != "", ], pt[, c("plot", "index")], by = "plot")
  if (!nrow(y)) return(data.frame())
  y$group <- ifelse(y$index > 0, paste(animal, "present"), paste(animal, "not recorded"))
  t <- stats::aggregate(cbind(a, u) ~ group + height_class, data = y[, c("group", "height_class", "a", "u")], FUN = sum)
  t$rate <- t$u / t$a; t$lo <- ci_lo(t$u, t$a); t$hi <- ci_hi(t$u, t$a)
  t$height_class <- factor(t$height_class, levels = hc_levels(t$height_class)); t
}
