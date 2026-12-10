# Reading DaviGherbivores exports and the Excel field sheets into four standard tables:
#   plants (one row per plant), avail (one row per species x height class x plot visit),
#   phen (one row per phenology observation), signs (one row per animal sign record).

empty_data <- function() list(plants = data.frame(), avail = data.frame(), phen = data.frame(), signs = data.frame(),
                              lab = data.frame(), morph = data.frame(), know = data.frame(), bib = data.frame(), cams = data.frame(), ndvi = data.frame(), rasters = data.frame())

merge_data <- function(a, b) {
  for (k in names(a)) if (nrow(b[[k]])) a[[k]] <- bind_rows(a[[k]], b[[k]])   # keep identical rows: they can be real repeat observations
  a
}

# one name per site: "Makuyuni (Tanzania)" and "Makuyuni WP" become the same site (the name without brackets, most rows wins)
harmonize_sites <- function(d) {
  nms <- unlist(lapply(d, function(x) if (nrow(x) && "site" %in% names(x)) as.character(x$site)))
  nms <- nms[!is.na(nms) & nms != "Site not given"]
  if (!length(nms)) return(d)
  k <- site_key(nms); tab <- table(nms)
  canon <- vapply(split(names(tab), site_key(names(tab))), function(v) {
    v2 <- v[!grepl("\\)\\s*$", v)]; if (!length(v2)) v2 <- v
    v2[which.max(tab[v2])] }, "")
  for (t in names(d)) if (nrow(d[[t]]) && "site" %in% names(d[[t]])) {
    s <- as.character(d[[t]]$site); kk <- site_key(s); hit <- !is.na(kk) & kk %in% names(canon) & s != "Site not given"
    s[hit] <- canon[kk[hit]]; d[[t]]$site <- s
  }
  d
}

describe_data <- function(d) {
  n <- vapply(d, nrow, 0L)
  lab <- c(plants = "plant records", avail = "availability rows", phen = "phenology observations", signs = "animal signs",
           lab = "lab measurements", morph = "morphology measurements", know = "species in the knowledge sheet", bib = "references",
           cams = "camera-trap rows", ndvi = "NDVI points (satellite)", rasters = "NDVI map image(s)")
  paste(paste(n[n > 0], lab[names(n)[n > 0]]), collapse = ", ")
}

# ---- small helpers ---------------------------------------------------------
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", gsub("[%[:space:]]", "", as.character(x)))))
int <- function(x) as.integer(round(num(x)))
txt <- function(x) { x <- trimws(as.character(x)); x[x %in% c("", "NA", "null", "undefined")] <- NA; x }
is_yes <- function(x) tolower(txt(x)) %in% c("true", "yes", "y", "1", "x")
season_norm <- function(x) { x <- tolower(txt(x)); ifelse(is.na(x), NA, paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))) }

# first column whose name matches one of the patterns (case-insensitive)
pick <- function(df, ...) {
  for (p in c(...)) {
    i <- which(grepl(p, names(df), ignore.case = TRUE))
    if (length(i)) return(df[[i[1]]])
  }
  rep(NA_character_, nrow(df))
}

parse_date_any <- function(x) {
  x <- txt(x)
  out <- rep(as.Date(NA), length(x))
  serial <- !is.na(x) & grepl("^[0-9]{5}(\\.[0-9]+)?$", x)                      # Excel date number
  out[serial] <- as.Date(as.numeric(x[serial]), origin = "1899-12-30")
  iso <- !is.na(x) & !serial & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)             # 2026-09-22...
  out[iso] <- as.Date(substr(x[iso], 1, 10))
  dmy <- !is.na(x) & !serial & !iso & grepl("^[0-9]{1,2}[/.-][0-9]{1,2}[/.-][0-9]{4}", x)  # 22/09/2026
  out[dmy] <- as.Date(gsub("[.-]", "/", substr(x[dmy], 1, 10)), format = "%d/%m/%Y")
  out
}

# "0-50", "0–50 cm", "150-200cm" -> "0-50"; ordered levels by lower bound
hc_norm <- function(x) {
  nums <- regmatches(as.character(x), gregexpr("[0-9]+(\\.[0-9]+)?", as.character(x)))
  lo <- vapply(nums, function(n) if (length(n)) as.numeric(n[1]) else NA_real_, 0)
  hi <- vapply(nums, function(n) if (length(n) > 1) as.numeric(n[2]) else NA_real_, 0)
  ifelse(is.na(lo), NA, ifelse(is.na(hi), paste0(lo, "+"), paste0(lo, "-", hi)))
}
hc_levels <- function(lab) { u <- unique(na.omit(as.character(lab))); u[order(as.numeric(sub("[-+].*", "", u)))] }

COVER_LEVELS <- c("<5%", "5-24%", "25-49%", "50-74%", "75-94%", "95-100%")
cover_norm <- function(x) {
  x <- txt(x); lo <- num(sub("^[^0-9]*([0-9]+).*$", "\\1", x)); lo[!grepl("[0-9]", x)] <- NA
  lab <- rep(NA_character_, length(x))
  lab[grepl("^<|less", x, ignore.case = TRUE)] <- "<5%"
  pick_lab <- is.na(lab) & !is.na(lo)
  lab[pick_lab] <- as.character(cut(lo[pick_lab], c(-Inf, 4.99, 24.99, 49.99, 74.99, 94.99, Inf), labels = COVER_LEVELS))
  lab
}
COVER_MID <- c("<5%" = 2.5, "5-24%" = 14.5, "25-49%" = 37, "50-74%" = 62, "75-94%" = 84.5, "95-100%" = 97.5)

answer_norm <- function(x) {
  x <- tolower(txt(x))
  ifelse(is.na(x), NA,
    ifelse(x %in% c("yes", "y", "1", "true", "x", "ndiyo"), "yes",
      ifelse(x %in% c("no", "n", "0", "false", "hapana"), "no", "unsure")))
}

# ---- reading ---------------------------------------------------------------
# CSV files saved by Excel on Windows are often not UTF-8 (e.g. Windows-1250 in Hungary)
# and often use ";" between columns. This reads all of these.
read_text_table <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  if (length(bytes) >= 2 && bytes[1] == as.raw(0xff) && bytes[2] == as.raw(0xfe)) {          # UTF-16 ("Unicode text")
    txt <- iconv(list(bytes[-(1:2)]), from = "UTF-16LE", to = "UTF-8", sub = "?")
  } else {
    if (length(bytes) >= 3 && all(bytes[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) bytes <- bytes[-(1:3)]  # UTF-8 BOM
    bytes <- bytes[bytes != as.raw(0)]
    txt <- rawToChar(bytes)
    if (!validUTF8(txt)) {
      enc <- tryCatch(as.character(readr::guess_encoding(path)$encoding[1]), error = function(e) NA_character_)
      if (is.na(enc) || enc %in% c("UTF-8", "ASCII")) enc <- "windows-1250"
      txt2 <- iconv(txt, from = enc, to = "UTF-8")
      txt <- if (is.na(txt2)) iconv(txt, from = "windows-1252", to = "UTF-8", sub = "?") else txt2
    }
  }
  Encoding(txt) <- "UTF-8"
  first <- strsplit(txt, "\r?\n")[[1]][1]
  cnt <- vapply(c(";", ",", "\t"), function(d) length(regmatches(first, gregexpr(d, first, fixed = TRUE))[[1]]), 0L)
  delim <- if (max(cnt) == 0) "," else names(cnt)[which.max(cnt)]
  readr::read_delim(I(txt), delim = delim, col_types = readr::cols(.default = readr::col_character()),
                    name_repair = "minimal", show_col_types = FALSE, progress = FALSE, trim_ws = TRUE)
}

read_raw <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    df <- readxl::read_excel(path, col_types = "text", .name_repair = "minimal")
  } else {
    df <- read_text_table(path)
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  names(df) <- trimws(sub("^﻿", "", names(df)))
  if (!nrow(df)) return(df)
  df <- fix_two_row_header(df)
  keep <- apply(df, 1, function(r) any(!is.na(r) & trimws(r) != ""))
  df[keep, , drop = FALSE]
}

read_dg_file <- function(path, name) {
  if (tolower(tools::file_ext(name)) == "bib" ||
      (tolower(tools::file_ext(name)) == "txt" && any(grepl("^\\s*@[A-Za-z]+\\s*\\{", readLines(path, n = 50, warn = FALSE))))) {
    d <- empty_data(); d$bib <- parse_bib(path)
    if (!nrow(d$bib)) stop("no references found in this BibTeX file.")
    return(d)
  }
  if (tolower(tools::file_ext(name)) %in% c("tif", "tiff")) {    # NDVI image from the Earth Engine script, for maps
    if (!requireNamespace("terra", quietly = TRUE)) stop("the 'terra' package is needed for .tif maps: run Start_here.R again, or install.packages(\"terra\").")
    keep <- file.path(tempdir(), paste0("dg_", basename(name)))
    file.copy(path, keep, overwrite = TRUE)
    r <- tryCatch(terra::rast(keep), error = function(e) stop("this .tif could not be read (", conditionMessage(e), ")."))
    site <- site_from_name(name); if (is.na(site)) site <- sub("_?NDVI.*$", "", tools::file_path_sans_ext(basename(name)))
    d <- empty_data()
    d$rasters <- data.frame(site = site, file = name, path = keep, crs = terra::crs(r, describe = TRUE)$name,
                            epsg = paste0(terra::crs(r, describe = TRUE)$authority, ":", terra::crs(r, describe = TRUE)$code), stringsAsFactors = FALSE)
    return(d)
  }
  raw <- read_raw(path, name)
  if (!nrow(raw)) stop("the file has no data rows.")
  names(raw) <- trimws(gsub("[_.]+", " ", names(raw)))   # shoots_available -> shoots available
  nm <- tolower(names(raw))
  d <- empty_data()
  if ("kind" %in% nm && any(grepl("^createdat$", nm))) {
    d$plants <- std_plants(raw[tolower(raw[[which(nm == "kind")[1]]]) %in% "plant", , drop = FALSE])
    d$signs <- std_signs(raw[tolower(raw[[which(nm == "kind")[1]]]) %in% "sign", , drop = FALSE])
  } else if (any(grepl("^point ?id$", nm)) && any(grepl("^ndvi", nm))) {
    d$ndvi <- std_ndvi(raw, name)                           # Sentinel-2 NDVI per GPS point (Earth Engine script)
  } else if (any(grepl("^cam ?id$|^camera", nm)) && any(grepl("^taken ?at$|^date and time|^date ?time", nm))) {
    d$cams <- std_cams(raw)
  } else if (any(grepl("^animal", nm)) && any(grepl("^count$|^number", nm)) && !any(grepl("^shoots", nm))) {
    d$signs <- std_signs(raw)                               # signs sheet: site, plot, animal, sign type, count
  } else if (any(grepl("^shoots available", nm)) && any(grepl("^height", nm))) {
    # Availability sheet, or a utilization table (habitat, species, height, shoots available, shoots browsed)
    d$avail <- std_avail(raw, name)
  } else if (any(grepl("^do you see", nm))) {
    d$phen <- std_phen(raw)
  } else if (any(grepl(SPECIES_PAT, nm)) && any(grepl("defen[cs]e|palatab", nm))) {
    d$know <- std_know(raw)
  } else if (any(grepl(SPECIES_PAT, nm)) &&
             any(grepl("protein|crude|neutral detergent|acid detergent|\\bcp\\b|ndf|adf|adl|lignin|digest|ivdmd|ivomd|fib(re|er)|\\bash\\b|nitrogen|tannin|phenol|energy|dry matter", nm, perl = TRUE))) {
    d$lab <- std_traits(add_derived_lab(raw), zero_na = TRUE)
  } else if (any(grepl(SPECIES_PAT, nm)) &&
             any(grepl("leaf|shoot|spine|thorn|canopy|stem|branch|bite|twig", nm))) {
    d$morph <- std_traits(raw)
  } else {
    stop("this doesn't look like a DaviGherbivores export or an Availability / Phenology sheet.")
  }
  if (!any(vapply(d, nrow, 0L) > 0)) stop("no usable rows were found.")
  d
}

site_label <- function(df) {
  nm <- txt(pick(df, "^sitename$")); ct <- txt(pick(df, "^country$")); s <- txt(pick(df, "^site"))
  out <- ifelse(!is.na(nm), ifelse(!is.na(ct), paste0(nm, " (", ct, ")"), nm), s)
  out
}

std_plants <- function(df) {
  if (!nrow(df)) return(data.frame())
  out <- data.frame(
    site = site_label(df), plot = txt(pick(df, "^plot")), season = season_norm(pick(df, "^season$")),
    habitat = txt(pick(df, "^habitat$")), date = parse_date_any(pick(df, "^createdat$")),
    species = txt(pick(df, "^species$")), certainty = txt(pick(df, "^certainty$")),
    growth = txt(pick(df, "^growth$")), height = num(pick(df, "^height$")),
    phenology = txt(pick(df, "^phenology$")), used = is_yes(pick(df, "^used$")),
    shootsTotal = int(pick(df, "^shootstotal$")), shootsBrowsed = int(pick(df, "^shootsbrowsed$")),
    intensity = num(pick(df, "^intensity$")), parts = txt(pick(df, "^parts$")),
    lat = num(pick(df, "^lat$")), lon = num(pick(df, "^lon$")),
    stringsAsFactors = FALSE)
  morph <- c("canopy", "stemDiam", "stems", "spineLength", "leafLength", "leafWidth", "leafArea", "browseMin", "browseMax", "biteDiam")
  for (m in morph) out[[m]] <- num(pick(df, paste0("^", m, "$")))
  for (m in c("spines", "leafType", "branching")) out[[m]] <- txt(pick(df, paste0("^", m, "$")))
  out[!is.na(out$species), , drop = FALSE]
}

std_signs <- function(df) {
  if (!nrow(df)) return(data.frame())
  out <- data.frame(
    site = site_label(df), plot = txt(pick(df, "^plot")), season = season_norm(pick(df, "^season$")),
    habitat = txt(pick(df, "^habitat$")), date = parse_date_any(pick(df, "^createdat$")),
    animal = txt(pick(df, "^animal$", "^animal species", "^species$")), signType = txt(pick(df, "^sign ?type$", "^type of sign")),
    count = int(pick(df, "^count$", "^number", "^n$")), freshness = txt(pick(df, "^freshness$")),
    stringsAsFactors = FALSE)
  out$animal[is.na(out$animal)] <- "Unknown"
  out$count[is.na(out$count)] <- 1L
  out
}

# date-time from "2026-08-12T14:03:00", "2026-08-12 14:03", "12/08/2026 14:03" or an Excel number
parse_time_any <- function(x) {
  x <- txt(x); out <- rep(as.POSIXct(NA, tz = "UTC"), length(x))
  serial <- !is.na(x) & grepl("^[0-9]{5}(\\.[0-9]+)?$", x)
  out[serial] <- as.POSIXct(as.numeric(x[serial]) * 86400, origin = "1899-12-30", tz = "UTC")
  iso <- !is.na(x) & !serial & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)
  y <- sub("Z$", "", sub("\\.[0-9]+Z?$", "", sub("T", " ", x[iso])))
  out[iso] <- as.POSIXct(y, tz = "UTC", tryFormats = c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d"), optional = TRUE)
  dmy <- !is.na(x) & !serial & !iso & grepl("^[0-9]{1,2}[/.-][0-9]{1,2}[/.-][0-9]{4}", x)
  y <- gsub("[.-]", "/", x[dmy])
  out[dmy] <- as.POSIXct(y, tz = "UTC", tryFormats = c("%d/%m/%Y %H:%M:%S", "%d/%m/%Y %H:%M", "%d/%m/%Y"), optional = TRUE)
  out
}

# camera-trap detections (the field app's 'Export detections CSV' or the Camera template)
std_cams <- function(df) {
  out <- data.frame(site = site_label(df), plot = txt(pick(df, "^plot")), season = season_norm(pick(df, "^season")),
                    camId = txt(pick(df, "^cam ?id$", "^camera")), time = parse_time_any(pick(df, "^taken ?at$", "^date and time", "^date ?time", "^time")),
                    species = txt(pick(df, "^species$", "^animal")), count = int(pick(df, "^count$", "^number")),
                    trapNights = num(pick(df, "^trap ?nights")), setup = parse_date_any(pick(df, "^cam ?setup", "^setup", "^set up", "^deploy")),
                    collected = parse_date_any(pick(df, "^cam ?collected", "^collected", "^retriev")), stringsAsFactors = FALSE)
  out$site[is.na(out$site)] <- "Site not given"
  out[!is.na(out$camId), , drop = FALSE]
}

site_from_name <- function(name) {
  n <- tolower(if (is.null(name)) "" else name)
  if (grepl("makuyuni", n)) "Makuyuni WP" else if (grepl("arusha", n)) "Arusha NP" else if (grepl("valk", n)) "Valk\u00f3 Forest" else NA_character_
}

std_avail <- function(df, name = "") {
  site <- txt(pick(df, "^site"))
  site[is.na(site)] <- site_from_name(name)
  season <- season_norm(pick(df, "^season"))
  out <- data.frame(
    site = site, plot = txt(pick(df, "^plot")), season = season,
    habitat = txt(pick(df, "^habitat")),
    date = parse_date_any(pick(df, "^date")), species = trimws(gsub("\\s+", " ", txt(pick(df, "^species")))),
    height_class = hc_norm(pick(df, "^height class", "^height")),
    avail = int(pick(df, "^shoots available")), browsed = int(pick(df, "^shoots browsed")),
    part = txt(pick(df, "^part")), stringsAsFactors = FALSE)
  out$browsed[is.na(out$browsed)] <- 0L
  out <- out[!is.na(out$species) & !is.na(out$avail) & out$avail > 0, , drop = FALSE]
  out$browsed <- pmin(out$browsed, out$avail)
  out
}

std_phen <- function(df) {
  qcols <- grep("^do you see", names(df), ignore.case = TRUE, value = TRUE)
  out <- data.frame(
    site = txt(pick(df, "^site")), plot = txt(pick(df, "^plot")), season = season_norm(pick(df, "^season")),
    date = parse_date_any(pick(df, "^date")), species = txt(pick(df, "^species")),
    cover = cover_norm(pick(df, "green", "cover")), stringsAsFactors = FALSE)
  out$cover_mid <- unname(COVER_MID[out$cover])
  for (q in qcols) out[[paste0("ph__", trimws(sub("^do you see:?", "", q, ignore.case = TRUE)))]] <- answer_norm(df[[q]])
  out[!is.na(out$species), , drop = FALSE]
}

# Lab results or morphology sheet: Site, Season, Species (+ sample/plant ID), then one column per measured trait.
# Returned in long format: one row per species x sample x trait.
std_traits <- function(df, zero_na = FALSE) {
  id_pat <- "^(site|plot|season|date|species|sample|plant|scientific|taxon|s/n|sn$|serial|id$|no\\.?$|nr|rep|replicate|notes?|comment|observer|habitat|country|lat|lon|lab)"
  base <- data.frame(site = txt(pick(df, "^site")), plot = txt(pick(df, "^plot")), season = season_norm(pick(df, "^season")),
                     species = txt(pick(df, "^species", "^sample name", "^scientific name", "^plant species", "^plant name", "^taxon")),
                     stringsAsFactors = FALSE)
  rows <- list()
  for (c in names(df)[!grepl(id_pat, names(df), ignore.case = TRUE)]) {
    raw <- txt(df[[c]]); v <- num(raw); ne <- !is.na(raw)
    if (!any(ne) || mean(!is.na(v[ne])) < 0.8) next
    if (zero_na) v[!is.na(v) & v == 0] <- NA   # 0 in a lab result = not detected / not measured
    rows[[c]] <- cbind(base, trait = trimws(c), value = v, stringsAsFactors = FALSE)
  }
  out <- bind_rows(rows)
  if (!nrow(out)) stop("no numeric measurement columns were found.")
  out[!is.na(out$species) & !is.na(out$value), , drop = FALSE]
}

# Fibre fractions and ratios calculated from the lab columns (Van Soest: NDF > ADF > ADL)
#   Cellulose = ADF - ADL, Hemicellulose = NDF - ADF, Lignin in NDF = ADL / NDF,
#   Lignin:N = ADL / N (N = crude protein / 6.25 if no nitrogen column), Protein:NDF = CP / NDF.
# A calculated column is only added when the sheet does not already contain it.
add_derived_lab <- function(df) {
  low <- tolower(names(df))
  # sample preparation written in brackets at the end of a column name, e.g. "Crude protein % (whole)";
  # brackets containing % (units such as "(% DM)") are not a preparation
  has_prep <- grepl("\\(([^)%]*)\\)\\s*$", low)
  prep <- ifelse(has_prep, sub(".*\\(([^)%]*)\\)\\s*$", "\\1", low), "")
  for (g in unique(prep)) {
    idx <- which(prep == g); l <- low[idx]
    col <- function(pat, excl = "ratio|/|:|% of") {
      i <- idx[grepl(pat, l, perl = TRUE) & !grepl(excl, l, perl = TRUE)]
      if (!length(i)) return(NULL)
      v <- num(df[[i[1]]]); v[!is.na(v) & v == 0] <- NA; v
    }
    pos <- function(x) { x[!is.na(x) & x < 0] <- NA; x }
    tag <- if (nzchar(g)) paste0(", ", g) else ""
    ndf <- col("\\bndf\\b|neutral detergent"); adf <- col("\\badf\\b|acid detergent fib")
    adl <- col("\\badl\\b|lignin"); cp <- col("crude protein|\\bcp\\b|^protein"); n <- col("nitrogen|^n\\b")
    if (is.null(n) && !is.null(cp)) n <- cp / 6.25
    if (!is.null(adf) && !is.null(adl) && !any(grepl("cellulose", l) & !grepl("hemi", l)))
      df[[paste0("Cellulose (% DM, calculated ADF-ADL", tag, ")")]] <- pos(adf - adl)
    if (!is.null(ndf) && !is.null(adf) && !any(grepl("hemi", l)))
      df[[paste0("Hemicellulose (% DM, calculated NDF-ADF", tag, ")")]] <- pos(ndf - adf)
    if (!is.null(adl) && !is.null(ndf) && !any(grepl("% of ndf", l)))
      df[[paste0("Lignin (% of NDF, calculated", tag, ")")]] <- ifelse(!is.na(ndf) & ndf > 0, 100 * adl / ndf, NA)
    if (!is.null(adl) && !is.null(n) && !any(grepl("lignin ?(:|/) ?n\\b|lignin.*nitrogen", l)))
      df[[paste0("Lignin:N ratio (calculated", tag, ")")]] <- ifelse(!is.na(n) & n > 0, adl / n, NA)
    if (!is.null(cp) && !is.null(ndf))
      df[[paste0("Protein:NDF ratio (calculated", tag, ")")]] <- ifelse(!is.na(ndf) & ndf > 0, cp / ndf, NA)
  }
  df
}

SPECIES_PAT <- "^species|^sample name|^scientific name|^plant species|^plant name|^taxon"

# Lab sheets often have two heading rows: the measurement on row 1 (merged over several columns)
# and the sample preparation on row 2 (e.g. WHOLE / POWDERED). They become "Crude protein % (whole)".
fix_two_row_header <- function(df) {
  nm <- names(df)
  blank <- is.na(nm) | nm == "" | grepl("^\\.\\.\\.[0-9]+$", nm) | grepl("^X[0-9]*$", nm)
  if (nrow(df) < 2 || mean(blank) < 0.3) return(df)
  first <- txt(unlist(df[1, ], use.names = FALSE))
  filled <- !is.na(first)
  if (mean(filled) < 0.5 || mean(!is.na(num(first[filled]))) > 0.3) return(df)
  top <- nm; top[blank] <- NA
  for (i in seq_along(top)) if (is.na(top[i]) && i > 1 && !is.na(top[i - 1]) && filled[i]) top[i] <- top[i - 1]
  sent <- function(s) paste0(toupper(substr(s, 1, 1)), tolower(substring(s, 2)))
  new <- ifelse(is.na(top), first, ifelse(is.na(first), top, paste0(sent(trimws(top)), " (", tolower(first), ")")))
  new[is.na(new)] <- paste0("col", which(is.na(new)))
  df <- df[-1, , drop = FALSE]
  names(df) <- trimws(new)
  df
}


# Species knowledge sheet: one row per species with defences, palatability, leaf habit and references (filled in by the researcher)
std_know <- function(df) {
  out <- data.frame(species = trimws(gsub("\\s+", " ", txt(pick(df, SPECIES_PAT)))), family = txt(pick(df, "^family")),
                    growth = txt(pick(df, "^growth")), leaf_habit = txt(pick(df, "^leaf habit", "deciduous")),
                    phys_def = txt(pick(df, "^physical")), chem_def = txt(pick(df, "^chemical")),
                    palat = txt(pick(df, "^palatab")), browsers = txt(pick(df, "browser")),
                    reference = txt(pick(df, "^reference", "^source")), stringsAsFactors = FALSE)
  out[!is.na(out$species), , drop = FALSE]
}


# ---- BibTeX (e.g. exported from Mendeley) ----
parse_bib <- function(path) {
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  starts <- gregexpr("@[A-Za-z]+\\s*\\{", txt)[[1]]
  if (starts[1] < 0) return(data.frame())
  ends <- c(starts[-1] - 1, nchar(txt))
  rows <- lapply(seq_along(starts), function(i) {
    e <- substr(txt, starts[i], ends[i])
    type <- tolower(sub("^@([A-Za-z]+).*", "\\1", substr(e, 1, 40)))
    if (type %in% c("comment", "string", "preamble")) return(NULL)
    key <- trimws(sub("^@[A-Za-z]+\\s*\\{\\s*([^,]*),.*", "\\1", e))
    body <- sub("^@[A-Za-z]+\\s*\\{[^,]*,", "", e)
    f <- list(); ch <- strsplit(body, "")[[1]]; n <- length(ch); j <- 1
    while (j <= n) {                      # read  name = {value} | "value" | number
      m <- regexpr("^\\s*,?\\s*([A-Za-z_-]+)\\s*=\\s*", paste(ch[j:min(n, j + 60)], collapse = ""))
      if (m < 0) break
      nm <- tolower(sub("^\\s*,?\\s*([A-Za-z_-]+).*", "\\1", substr(paste(ch[j:min(n, j + 60)], collapse = ""), 1, attr(m, "match.length"))))
      j <- j + attr(m, "match.length"); if (j > n) break
      if (ch[j] == "{") { depth <- 0; k <- j
        repeat { if (ch[k] == "{") depth <- depth + 1 else if (ch[k] == "}") depth <- depth - 1
                 if (depth == 0 || k >= n) break; k <- k + 1 }
        val <- paste(ch[(j + 1):max(j + 1, k - 1)], collapse = ""); if (k == j + 1) val <- ""; j <- k + 1
      } else if (ch[j] == '"') { k <- j + 1; while (k < n && ch[k] != '"') k <- k + 1
        val <- paste(ch[(j + 1):max(j + 1, k - 1)], collapse = ""); j <- k + 1
      } else { k <- j; while (k <= n && !ch[k] %in% c(",", "}", "\n")) k <- k + 1
        val <- trimws(paste(ch[j:max(j, k - 1)], collapse = "")); j <- k }
      f[[nm]] <- trimws(gsub("\\s+", " ", gsub("[{}]", "", val)))
    }
    g <- function(x) if (!is.null(f[[x]]) && nzchar(f[[x]])) f[[x]] else NA_character_
    data.frame(key = key, type = type, author = g("author"), editor = g("editor"), year = sub(".*?(\\d{4}).*", "\\1", g("year")),
               title = g("title"), journal = g("journal"), booktitle = g("booktitle"), publisher = g("publisher"),
               volume = g("volume"), issue = if (!is.na(g("number"))) g("number") else g("issue"), pages = g("pages"),
               doi = g("doi"), url = g("url"), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, Filter(Negate(is.null), rows))
  if (is.null(out)) data.frame() else out[!duplicated(out$key), , drop = FALSE]
}
