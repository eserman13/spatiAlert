# mod_report.R — Report Builder tab
#
# One place for everything about reports. The user chooses which sections,
# maps, layers and tables to include; a live preview shows the interactive HTML
# report; and the same choices drive both downloads:
#   * Interactive report (.html): one self-contained file (Leaflet map, linked
#     tables, school layers). Built from inst/app/www/report_template.html.
#   * Word report (.docx): the existing Word report, now honouring the same choices.
#
# The Results tab keeps only the tables and the results CSV.

REPORT_SECTIONS <- c(summary = "Summary", maps = "Map and tables",
                     about = "About this analysis", methods = "Methods")

# ── Shared title / methods helpers (moved here from mod_results.R) ───────────
get_method_title <- function(method) {
  if (method == "gi_star_consensus") "Getis-Ord Gi* Hotspot Analysis (KNN Consensus)"
  else if (method == "gi_star") "Getis-Ord Gi* Hotspot Analysis"
  else "Local Moran's I Cluster & Outlier Analysis"
}

get_correction_label <- function(correction) {
  switch(correction,
    fdr        = "FDR Corrected",
    bonferroni = "Bonferroni Corrected",
    none       = NULL
  )
}

get_geo_title <- function(geo_level) {
  switch(geo_level,
    county        = "County",
    tract         = "Census Tract",
    `block group` = "Census Block Group",
    tools::toTitleCase(geo_level)
  )
}

get_state_title <- function(state, location = "") {
  if (!is.null(state) && !is.na(state) && nchar(state) > 0) {
    spatialert_state_name(state)
  } else if (nchar(location) > 0) {
    location
  } else {
    NULL
  }
}

build_plot_titles <- function(method, correction, alpha, geo_level, state, location = "") {
  method_title     <- get_method_title(method)
  correction_label <- get_correction_label(correction)
  geo_title        <- get_geo_title(geo_level)
  state_title      <- get_state_title(state, location)

  subtitle <- if (!is.null(state_title)) {
    paste0(state_title, ", ", geo_title)
  } else {
    geo_title
  }

  if (!is.null(correction_label)) {
    subtitle <- paste0(subtitle, " | ", correction_label, ", \u03b1 = ", alpha)
  }

  list(title = method_title, subtitle = subtitle)
}

# ── Methods text ────────────────────────────────────────────────────────────
report_methods_text <- function(rv, location = "") {
  req(rv$results)

  method          <- attr(rv$results, "spatialert_method")     %||% "gi_star"
  correction      <- attr(rv$results, "spatialert_correction") %||% "fdr"
  alpha           <- attr(rv$results, "spatialert_alpha")      %||% 0.05
  geo_level       <- attr(rv$results, "spatialert_geo_level")  %||% "areal unit"
  var_label       <- attr(rv$results, "spatialert_var_label")  %||% "undervaccinated individuals"
  weights_style   <- rv$weights_style %||% "knn"
  weights_type    <- rv$weights_type  %||% "B"
  knn_k           <- rv$knn_k         %||% 8
  knn_k_list      <- rv$knn_k_list    %||% c(4, 6, 8, 10, 12)
  min_specs       <- rv$min_specs     %||% 2
  upload_mode     <- rv$upload_mode   %||% "facility"
  analyze_target  <- rv$analyze_target %||% "undervax_count"
  source_type     <- rv$source_type    %||% "derive"
  n_after_upload  <- if (!is.null(rv$uploaded_data)) nrow(rv$uploaded_data) else NULL
  n_unmatched     <- rv$n_unmatched   %||% 0
  n_dropped       <- rv$n_dropped     %||% 0
  n_final         <- if (!is.null(n_after_upload)) n_after_upload - n_unmatched else NULL

  state_name <- get_state_title(rv$state %||% "", location)

  pkg_ver <- report_app_version()

  method_label <- get_method_title(method)

  correction_label <- switch(correction,
    fdr        = "false discovery rate (Benjamini-Hochberg)",
    bonferroni = "Bonferroni",
    none       = "no"
  )

  geo_label <- switch(geo_level,
    county        = "county",
    tract         = "census tract",
    `block group` = "census block group",
    geo_level
  )

  geo_pl     <- spatialert_pluralize(geo_label)
  cap_geo_pl <- paste0(toupper(substr(geo_pl, 1, 1)), substring(geo_pl, 2))

  weights_type_label <- if (weights_type == "B") "binary" else "row-standardized"

  weights_label <- switch(weights_style,
    queen          = glue::glue("queen contiguity ({weights_type_label} coding)"),
    rook           = glue::glue("rook contiguity ({weights_type_label} coding)"),
    knn            = glue::glue("k-nearest neighbours (k = {knn_k}, {weights_type_label} coding)"),
    knn_consensus  = glue::glue(
      "k-nearest neighbours ({weights_type_label} coding) evaluated at k = ",
      "{paste(knn_k_list, collapse = ', ')}; a unit was classified as a hotspot or ",
      "coldspot only if significant in the same direction in at least {min_specs} ",
      "of the {length(knn_k_list)} specifications"
    ),
    glue::glue("k-nearest neighbours (k = {knn_k}, {weights_type_label} coding)")
  )

  gi_note <- if (method %in% c("gi_star", "gi_star_consensus")) {
    "The Gi* statistic was computed using the localG function with analytical p-values, with each area included in its own neighborhood. "
  } else {
    "Local Moran's I was computed using permutation-based p-values (499 simulations). "
  }

  loc_str <- if (!is.null(state_name)) paste0(" in ", state_name)
             else if (nchar(location) > 0) paste0(" in ", location)
             else ""

  global_note <- if (method %in% c("gi_star", "gi_star_consensus")) {
    global_g_text(rv$global_g, short = FALSE)
  } else ""

  n_small       <- rv$n_small %||% 0
  n_total_excl  <- n_dropped + n_small

  # With a grade column each row is one grade at one school
  by_grade <- !is.null(rv$grade_col)
  rec_one  <- if (by_grade) "school-by-grade record" else "school"
  rec_many <- if (by_grade) "school-by-grade records" else "schools"
  rec_fac  <- if (by_grade) "school-by-grade records" else "schools or facilities"

  # Exclusion sentences
  exclusion_str <- ""
  if (n_dropped > 0) {
    exclusion_str <- paste0(exclusion_str, glue::glue(
      " {scales::comma(n_dropped)} ",
      "{ifelse(n_dropped == 1, paste(rec_one, 'was'), paste(rec_many, 'were'))} excluded due to ",
      "missing or suppressed vaccination or enrollment values."
    ))
  }
  if (n_small > 0) {
    exclusion_str <- paste0(exclusion_str, glue::glue(
      " {scales::comma(n_small)} ",
      "{ifelse(n_small == 1, paste(rec_one, 'was'), paste(rec_many, 'were'))} excluded because ",
      "enrollment was fewer than 10 students; exact enrollment counts are suppressed ",
      "for small schools due to privacy concerns, making accurate estimation of the ",
      "number of undervaccinated students impossible."
    ))
  }
  if (n_unmatched > 0) {
    exclusion_str <- paste0(exclusion_str, glue::glue(
      " An additional {scales::comma(n_unmatched)} ",
      "{ifelse(n_unmatched == 1, paste(rec_one, 'was'), paste(rec_many, 'were'))} excluded as ",
      "{ifelse(n_unmatched == 1, 'it', 'they')} could not be matched to a {geo_label}."
    ))
  }
  # How areas with no schools were treated (set on the Analysis tab)
  ns_opt  <- rv$no_school_opt %||% "zero"
  n_empty <- rv$n_no_school   %||% NA
  zero_what <- if (analyze_target == "undervax_count") "a value of zero undervaccinated students" else "a value of zero"
  empty_str <- if (isTRUE(n_empty == 0)) {
    ""
  } else {
    n_part <- if (!is.na(n_empty)) paste0(scales::comma(n_empty), " ") else ""
    switch(ns_opt,
      exclude = glue::glue("{n_part}{geo_pl} with no schools were excluded from the spatial analysis."),
      mean    = glue::glue("{n_part}{geo_pl} with no schools were assigned the average value across {geo_pl} with schools and were included in the spatial analysis."),
      glue::glue("{cap_geo_pl} with no schools were assigned {zero_what} and were included in the spatial analysis.")
    )
  }
  final_str <- if (!is.null(n_final) && (n_total_excl > 0 || n_unmatched > 0)) {
    n_final_adj <- if (!is.null(n_after_upload)) n_after_upload - n_small - n_unmatched else NULL
    if (!is.null(n_final_adj)) {
      glue::glue(
        " A total of {scales::comma(n_final_adj)} ",
        "{ifelse(n_final_adj == 1, paste(rec_one, 'was'), paste(rec_many, 'were'))} included in the final analysis. ",
        "{empty_str}"
      )
    } else ""
  } else {
    glue::glue("{empty_str}")
  }

  # Data description
  target_desc <- switch(analyze_target,
    undervax_count = "count of undervaccinated students",
    undervax_rate  = "undervaccination rate",
    vax_rate       = "vaccination rate"
  )
  derive_desc <- if (source_type == "derive") {
    " estimated by multiplying the total eligible population by one minus the proportion vaccinated"
  } else {
    ""
  }
  rate_derive_desc <- if (source_type == "derive") {
    " calculated from the number vaccinated (or vaccination rate) and the total eligible population"
  } else {
    ""
  }
  target_calc_desc <- switch(analyze_target,
    undervax_count = derive_desc,
    undervax_rate  = rate_derive_desc,
    vax_rate       = rate_derive_desc
  )

  data_sentence <- if (upload_mode == "facility") {
    n_str <- if (!is.null(n_after_upload)) {
      glue::glue("{scales::comma(n_after_upload + n_dropped)} ")
    } else ""

    agg_desc <- if (analyze_target == "undervax_count") {
      glue::glue(
        " These facility-level counts were then spatially aggregated to the ",
        "{geo_label} level by summing all facilities within each {geo_label}."
      )
    } else if (isTRUE(rv$agg_weighted)) {
      glue::glue(
        " These facility-level rates were then aggregated to the {geo_label} level ",
        "as an eligible-population-weighted average across facilities within each ",
        "{geo_label} (weighted by {rv$eligible_col %||% 'eligible population'})."
      )
    } else {
      glue::glue(
        " These facility-level rates were then aggregated to the {geo_label} level ",
        "as an unweighted average across facilities within each {geo_label} ",
        "(no eligible-population column was provided to weight by \u2014 each facility ",
        "contributed equally to the {geo_label}-level rate regardless of size)."
      )
    }

    glue::glue(
      "Facility-level data for {n_str}{rec_fac}{loc_str} were ",
      "obtained.{exclusion_str}{final_str} The {target_desc} was computed ",
      "per facility{target_calc_desc}.{agg_desc}"
    )
  } else {
    n_str <- if (!is.null(n_after_upload)) {
      glue::glue("{scales::comma(n_after_upload)} ")
    } else ""

    glue::glue(
      "Pre-aggregated data at the {geo_label} level{loc_str} were used ",
      "({n_str}{geo_pl}). The {target_desc} was computed per {geo_label}",
      "{target_calc_desc}."
    )
  }

  grade_sentence <- if (by_grade && upload_mode == "facility") {
    " Each record is one grade at one school, so a school can contribute more than one record; counts of undervaccinated students were summed across records."
  } else {
    ""
  }
  is_census_geo <- geo_level %in% c("tract", "county", "block group")
  geo_source_sentence <- if (is_census_geo) {
    paste0(" ", paste0(toupper(substr(geo_label, 1, 1)), substring(geo_label, 2)),
           " boundaries were obtained from the U.S. Census Bureau ",
           "(cartographic boundary files) using the tigris R package.")
  } else {
    paste0(" Analyses used a user-provided boundary file defining ",
           if (!is.null(rv$geo)) paste0(scales::comma(nrow(rv$geo)), " ") else "",
           geo_pl, ".")
  }
  agg_unmatched_str <- if (upload_mode == "aggregate" && n_unmatched > 0) {
    paste0(" ", scales::comma(n_unmatched), " ",
           ifelse(n_unmatched == 1, "record", "records"),
           " in the uploaded data could not be matched to the boundary file ",
           "and ", ifelse(n_unmatched == 1, "was", "were"), " excluded.")
  } else {
    ""
  }

  glue::glue(
    "{data_sentence}{grade_sentence}{geo_source_sentence}{agg_unmatched_str} ",
    "A {method_label} spatial analysis was then conducted to identify geographic ",
    "clusters of {var_label}. Spatial weights were constructed using {weights_label}. ",
    "{gi_note}{global_note}",
    "Statistical significance was assessed at \u03b1 = {alpha} with ",
    "{correction_label} correction for multiple comparisons. Analysis was conducted ",
    "using spatiAlert (version {pkg_ver}), an R Shiny application."
  )
}


# ── Report data ───────────────────────────────────────────────────────────────

report_inp <- function(input, id, default) {
  v <- input[[id]]
  if (is.null(v) || (length(v) == 1 && is.na(v))) default else v
}

# Enrollment-weighted average vaccination rate (0-100) for each analyzed area,
# used by the "average vaccination rate" / "undervaccination rate" base maps.
report_area_vax <- function(rv) {
  if (!is.null(rv$school_data) && any(!is.na(rv$school_data$.vax_rate))) {
    sd <- rv$school_data
    el <- if (!is.null(rv$eligible_col) && rv$eligible_col %in% names(sd)) sd[[rv$eligible_col]] else rep(NA_real_, nrow(sd))
    df <- data.frame(GEOID = as.character(sd$GEOID), v = sd$.vax_rate, w = el,
                     stringsAsFactors = FALSE)
    df <- df[!is.na(df$v), , drop = FALSE]
    out <- vapply(split(df, df$GEOID), function(d) {
      w <- d$w; w[is.na(w) | w < 0] <- 0
      if (sum(w) > 0) sum(d$v * w) / sum(w) else mean(d$v)
    }, numeric(1))
    return(round(out * 100, 1))
  }
  jd <- rv$joined_data
  if (!is.null(jd) && ".vax_rate" %in% names(jd) && any(!is.na(jd$.vax_rate))) {
    jd <- sf::st_drop_geometry(jd)
    return(round(stats::setNames(jd$.vax_rate * 100, as.character(jd$GEOID)), 1))
  }
  NULL
}

# GeoJSON text for an sf object (coordinates rounded to ~1 m).
report_sf_to_geojson <- function(x) {
  tmp <- tempfile(fileext = ".geojson")
  on.exit(unlink(tmp), add = TRUE)
  sf::st_write(x, tmp, driver = "GeoJSON", quiet = TRUE, delete_dsn = TRUE,
               layer_options = "COORDINATE_PRECISION=5")
  paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

# The part of the report that does not depend on the builder choices: one
# feature per area (classification, statistics, county, vaccination rate) and
# the simplified boundaries. Computed once per analysis and cached by the module.
report_geo_part <- function(rv) {
  geo    <- rv$results
  method <- attr(geo, "spatialert_method") %||% "gi_star"
  is_gi  <- method %in% c("gi_star", "gi_star_consensus")
  d      <- sf::st_drop_geometry(geo)
  geoid  <- as.character(d$GEOID)
  cls_raw <- as.character(if (is_gi) d$hotspot_class else d$lisa_class)
  code   <- ifelse(cls_raw %in% c("Hotspot", "High-High"), "H",
            ifelse(cls_raw %in% c("Coldspot", "Low-Low"),  "C", "N"))
  stat   <- as.numeric(if (is_gi) d$gi_star else d$local_i)
  pcol   <- if (is_gi) "gi_pvalue_adj" else "li_pvalue_adj"
  pval   <- if (pcol %in% names(d)) as.numeric(d[[pcol]]) else rep(NA_real_, nrow(d))
  num_or_na <- function(col) if (col %in% names(d)) as.integer(d[[col]]) else rep(NA_integer_, nrow(d))
  consensus <- identical(method, "gi_star_consensus")

  county <- rep(NA_character_, nrow(d))
  if ("COUNTYFP" %in% names(d)) {
    cn <- tryCatch(add_county_name(data.frame(GEOID = geoid, COUNTYFP = d$COUNTYFP,
                                              stringsAsFactors = FALSE), rv)$county_name,
                   error = function(e) NULL)
    if (!is.null(cn)) county <- as.character(cn)
  }

  vax_map <- report_area_vax(rv)
  vax <- if (is.null(vax_map)) rep(NA_real_, length(geoid)) else unname(vax_map[geoid])

  # Areas with no schools: counted as zero in the analysis (or excluded, see
  # the "no schools" option on the Analysis tab). Shown as "no data" on the rate maps.
  no_school <- rep(FALSE, length(geoid))
  if (!is.null(rv$school_data)) no_school <- !(geoid %in% as.character(rv$school_data$GEOID))

  # Boundaries: simplify in a projected CRS so the file stays small.
  gp <- tryCatch({
    proj <- local_projected_crs(geo)
    g    <- sf::st_transform(sf::st_geometry(geo), proj)
    bb   <- sf::st_bbox(g)
    tol  <- max(sqrt((bb[["xmax"]] - bb[["xmin"]])^2 + (bb[["ymax"]] - bb[["ymin"]])^2) / 8000, 15)
    sf::st_transform(sf::st_simplify(g, dTolerance = tol, preserveTopology = TRUE), 4326)
  }, error = function(e) sf::st_transform(sf::st_geometry(geo), 4326))

  feat <- sf::st_sf(
    id  = geoid, cls = code, lab = cls_raw,
    z   = round(stat, 3), p = round(pval, 4),
    nh  = if (consensus) num_or_na("n_hot_specs")  else rep(NA_integer_, nrow(d)),
    nc  = if (consensus) num_or_na("n_cold_specs") else rep(NA_integer_, nrow(d)),
    nt  = if (consensus) num_or_na("n_specs")      else rep(NA_integer_, nrow(d)),
    c   = county, vax = vax, nd = no_school,
    geometry = gp
  )

  # Areas left out of the analysis are drawn as plain light grey.
  n_excluded <- 0L
  all_geo <- rv$geo
  if (!is.null(all_geo) && "GEOID" %in% names(all_geo) && nrow(all_geo) > nrow(geo)) {
    ex <- all_geo[!as.character(all_geo$GEOID) %in% geoid, ]
    if (nrow(ex) > 0) {
      n_excluded <- nrow(ex)
      exg <- tryCatch({
        proj <- local_projected_crs(geo)
        g <- sf::st_transform(sf::st_geometry(ex), proj)
        sf::st_transform(sf::st_simplify(g, dTolerance = 60, preserveTopology = TRUE), 4326)
      }, error = function(e) sf::st_transform(sf::st_geometry(ex), 4326))
      exf <- sf::st_sf(
        id = as.character(ex$GEOID), cls = "X", lab = "Not analyzed",
        z = NA_real_, p = NA_real_, nh = NA_integer_, nc = NA_integer_, nt = NA_integer_,
        c = NA_character_, vax = NA_real_, nd = TRUE, geometry = exg
      )
      feat <- rbind(feat, exf)
    }
  }

  # County outlines: the same Census county boundaries the app uses for the
  # county geography (cartographic boundary files), for non-county geographies.
  county_geojson <- NULL
  if ("COUNTYFP" %in% names(d) && any(nchar(geoid) > 5)) {
    county_geojson <- tryCatch({
      st_fips <- unique(substr(geoid, 1, 2))
      ct <- do.call(rbind, lapply(st_fips, function(sf_) {
        tigris::counties(state = sf_, cb = TRUE, year = 2020)
      }))
      ct <- ct[ct$COUNTYFP %in% unique(as.character(d$COUNTYFP)), , drop = FALSE]
      if (nrow(ct) == 0) stop("no counties")
      ct <- sf::st_transform(ct[, "NAME"], 4326)
      names(ct)[names(ct) == "NAME"] <- "name"
      report_sf_to_geojson(ct)
    }, error = function(e) NULL)
  }

  list(
    county_geojson = county_geojson,
    geojson    = report_sf_to_geojson(feat),
    id         = geoid, code = code, cls_raw = cls_raw, stat = stat, pval = pval,
    county     = county, vax = vax, no_school = no_school,
    n_excluded = n_excluded, has_vax = !is.null(vax_map) && any(!is.na(vax))
  )
}

# Color-class settings for the Explore base maps: either the Explore tab's
# current settings, or the ones chosen in the builder.
report_bins <- function(input, rv) {
  es <- rv$explore_settings %||% list()
  bm <- report_inp(input, "bin_method", "__explore__")
  if (identical(bm, "__explore__")) {
    return(list(method = es$bin_method %||% "quantile", n = es$bin_n %||% 5,
                custom = es$custom %||% list()))
  }
  ms <- setdiff(names(EXPLORE_MEASURES), "vax_rate")
  list(method = bm, n = report_inp(input, "bin_n", 5),
       custom = stats::setNames(lapply(ms, function(m) explore_parse_breaks(input[[paste0("bin_custom_", m)]])), ms))
}

# ── Static maps for the Word report ─────────────────────────────────────────
# The hotspot map plus every Explore map ticked for the HTML report, drawn with
# ggplot2 (no map tiles). Schools are only drawn when `school_layer` asks for them.
report_static_maps <- function(rv, geo_part, cfg, titles, school_layer = "none") {
  geo <- rv$results
  is_gi <- (attr(geo, "spatialert_method") %||% "gi_star") %in% c("gi_star", "gi_star_consensus")
  cls_col <- if (is_gi) "hotspot_class" else "lisa_class"
  hot_lab <- if (is_gi) "Hotspot" else "High-High"
  cold_lab <- if (is_gi) "Coldspot" else "Low-Low"

  pts <- NULL
  if (!identical(school_layer, "none") && !is.null(rv$school_data)) {
    rec <- tryCatch(report_school_records(rv, geo_part, list(combine = isTRUE(cfg$combine), names = FALSE)),
                    error = function(e) NULL)
    if (!is.null(rec) && nrow(rec) > 0) {
      thr <- cfg$threshold %||% 95
      keep <- switch(school_layer,
        all = rep(TRUE, nrow(rec)),
        hot = rec$h,
        concern = rec$h & (is.na(rec$v) | rec$v < thr),
        rep(FALSE, nrow(rec)))
      rec <- rec[keep, , drop = FALSE]
      if (nrow(rec) > 0) {
        pts <- sf::st_transform(sf::st_as_sf(rec, coords = c("lng", "lat"), crs = 4326), sf::st_crs(geo))
        pts$bin <- as.character(explore_vax_bin(rec$v / 100))
        if (isTRUE(cfg$size_by) && any(!is.na(rec$e))) pts$.size <- rec$e
      }
    }
  }
  layer_txt <- switch(school_layer,
    all = "All schools are shown as points colored by vaccination rate.",
    hot = "Schools located in hotspot areas are shown as points colored by vaccination rate.",
    concern = "Schools of concern are shown as points colored by vaccination rate.",
    "")

  draw <- function(fill_lab, colors, title, subtitle = NULL, legend_title = "") {
    g <- geo[, character(0)]
    g$.fill <- factor(fill_lab, levels = unique(c(names(colors), "No data")))
    cols <- c(colors, "No data" = "#d9d9d9")
    p <- ggplot2::ggplot(g) +
      ggplot2::geom_sf(ggplot2::aes(fill = .fill), color = "white", linewidth = 0.1) +
      ggplot2::scale_fill_manual(values = cols, name = legend_title, drop = TRUE, na.value = "#d9d9d9")
    if (!is.null(pts)) {
      pc <- c(EXPLORE_VAX_COLORS, "NA" = "#7f7f7f")
      pts$bin[is.na(pts$bin)] <- "NA"
      lyr <- if (!is.null(pts$.size)) {
        ggplot2::geom_sf(data = pts, ggplot2::aes(color = bin, size = .size), shape = 19, alpha = 0.95)
      } else {
        ggplot2::geom_sf(data = pts, ggplot2::aes(color = bin), shape = 19, size = 1.3, alpha = 0.95)
      }
      p <- p + lyr +
        ggplot2::scale_color_manual(values = pc, breaks = names(EXPLORE_VAX_COLORS),
                                    name = "School vaccination rate", drop = FALSE)
      if (!is.null(pts$.size)) p <- p + ggplot2::scale_size_continuous(range = c(0.8, 4), guide = "none")
    }
    p <- p + ggplot2::theme_void() +
      ggplot2::theme(legend.position = "bottom", legend.box = "vertical",
                     legend.title = ggplot2::element_text(size = 9),
                     legend.text = ggplot2::element_text(size = 8),
                     plot.title = ggplot2::element_text(size = 11, hjust = 0.5, face = "bold"),
                     plot.subtitle = ggplot2::element_text(size = 9, hjust = 0.5, color = "grey40")) +
      ggplot2::labs(title = title, subtitle = subtitle)
    tmp <- tempfile(fileext = ".png")
    ggplot2::ggsave(tmp, plot = p, width = 6, height = 5, dpi = 150, bg = "white")
    tmp
  }

  out <- list()
  # 1. The hotspot map
  cl <- as.character(geo[[cls_col]])
  lab <- ifelse(cl %in% c("Hotspot", "High-High"), hot_lab,
         ifelse(cl %in% c("Coldspot", "Low-Low"), cold_lab, "Not significant"))
  out[[1]] <- list(
    title = if (is_gi) "Hotspot classification" else "Cluster classification",
    file = draw(lab, c(stats::setNames("#c0392b", hot_lab), stats::setNames("#2980b9", cold_lab),
                       "Not significant" = "#bdc3c7"),
                titles$title, titles$subtitle, "Classification"),
    note = layer_txt)

  # 2. Explore maps chosen in the builder
  for (b in report_explore_bases(rv, geo_part, cfg)) {
    if (identical(b$k, "boundaries")) {
      out[[length(out) + 1]] <- list(
        title = "Area boundaries",
        file = draw(rep("Area", nrow(geo)), c("Area" = "#f1f1f1"), "Area boundaries", NULL, ""),
        note = layer_txt)
      next
    }
    labs <- vapply(b$legend, function(z) z$l, "")
    cols <- stats::setNames(vapply(b$legend, function(z) z$c, ""), labs)
    idx  <- as.integer(b$cls)
    fl   <- ifelse(is.na(idx), "No data", labs[idx + 1L])
    out[[length(out) + 1]] <- list(
      title = b$t,
      file = draw(fl, cols, b$t, "Exploratory map: raw values, not statistically significant clusters.",
                  b$chip),
      note = layer_txt)
  }
  out
}

# ── Explore maps as base maps ────────────────────────────────────────────────

# Which Explore measures can be offered for this data (same rules as Explore).
report_available_measures <- function(rv) {
  sd <- rv$school_data
  if (!is.null(sd) && identical(rv$upload_mode, "facility")) {
    has_rate  <- any(!is.na(sd$.vax_rate))
    has_count <- any(!is.na(sd$.undervax_count))
    has_enr   <- !is.null(rv$eligible_col) && rv$eligible_col %in% names(sd) &&
      any(!is.na(sd[[rv$eligible_col]]))
    return(c(if (has_rate) c("vax_rate", "undervax_rate"),
             if (has_count) "undervax_count",
             "n_schools",
             if (has_enr) "enrolled"))
  }
  jd <- rv$joined_data
  if (!is.null(jd)) {
    jd <- sf::st_drop_geometry(jd)
    return(c(if (".vax_rate" %in% names(jd) && any(!is.na(jd$.vax_rate))) c("vax_rate", "undervax_rate"),
             if (".undervax_count" %in% names(jd) && any(!is.na(jd$.undervax_count))) "undervax_count"))
  }
  character(0)
}

# One value per analyzed area for every Explore measure, in the same order as
# geo_part$id. Mirrors the Explore tab (areas with no schools: 0 schools, no rate).
report_area_frame <- function(rv, ids, grade = "__all__") {
  base <- data.frame(GEOID = as.character(ids), stringsAsFactors = FALSE)
  sd <- rv$school_data
  if (!is.null(sd) && identical(rv$upload_mode, "facility")) {
    sd  <- explore_prep(sd, rv, grade)
    agg <- aggregate_areas(sd, rv$eligible_col)
    out <- merge(base, agg, by = "GEOID", all.x = TRUE, sort = FALSE)
    out <- out[match(base$GEOID, out$GEOID), , drop = FALSE]
    out$.n_schools[is.na(out$.n_schools)] <- 0L
    out$.undervax_count[out$.n_schools == 0] <- 0
    if (!is.null(rv$eligible_col)) out$.enrolled[out$.n_schools == 0] <- 0
    return(out)
  }
  jd <- sf::st_drop_geometry(rv$joined_data)
  jd$GEOID <- as.character(jd$GEOID)
  if (!".undervax_rate" %in% names(jd) && ".vax_rate" %in% names(jd)) jd$.undervax_rate <- 1 - jd$.vax_rate
  for (cn in c(".vax_rate", ".undervax_rate", ".undervax_count", ".n_schools", ".enrolled")) {
    if (!cn %in% names(jd)) jd[[cn]] <- NA_real_
  }
  out <- jd[match(base$GEOID, jd$GEOID), c(".vax_rate", ".undervax_rate", ".undervax_count", ".n_schools", ".enrolled"), drop = FALSE]
  out$GEOID <- base$GEOID
  out
}

# The base maps readers can switch between, classified exactly as on the
# Explore tab. Per area: cls = index into the legend (0-based, null = no data),
# val = the value shown in the tooltip.
report_explore_bases <- function(rv, geo_part, cfg) {
  keys <- intersect(as.character(cfg$bases), c(names(EXPLORE_MEASURES), "boundaries"))
  if (length(keys) == 0) return(list())
  ids <- geo_part$id
  fr  <- tryCatch(report_area_frame(rv, ids, cfg$grade %||% "__all__"), error = function(e) NULL)
  out <- list()
  for (k in keys) {
    if (identical(k, "boundaries")) {
      out[[length(out) + 1]] <- list(k = "boundaries", chip = "Area boundaries",
                                     t = "Area boundaries only", legend = list(),
                                     cls = I(rep(NA_integer_, length(ids))),
                                     val = I(rep(NA_real_, length(ids))), unit = "")
      next
    }
    if (is.null(fr)) next
    def <- EXPLORE_MEASURES[[k]]
    x   <- fr[[def$col]]
    cl  <- explore_classify(x, k, cfg$bins)
    lev <- names(cl$colors)
    idx <- match(as.character(cl$cls), lev) - 1L
    out[[length(out) + 1]] <- list(
      k = k, chip = sub(" \\(%\\)$", "", def$label), t = cl$title,
      legend = lapply(seq_along(lev), function(i) list(l = lev[i], c = unname(cl$colors[[i]]))),
      cls = I(as.integer(idx)),
      val = I(round(as.numeric(x) * def$mult, 1)),
      unit = if (def$mult == 100) "%" else ""
    )
  }
  out
}

# One record per school for the map layers and the schools table.
report_school_records <- function(rv, geo_part, cfg) {
  sd <- rv$school_data
  if (is.null(sd) || nrow(sd) == 0) return(NULL)
  lat <- rv$lat_col %||% "latitude"
  lon <- rv$lon_col %||% "longitude"
  if (!all(c(lat, lon) %in% names(sd))) return(NULL)
  sd$GEOID <- as.character(sd$GEOID)
  has_grades <- FALSE
  if (!is.null(rv$grade_col) && rv$grade_col %in% names(sd) && isTRUE(cfg$combine)) {
    sd <- collapse_schools(sd, rv$school_col, lat, lon, rv$eligible_col, rv$grade_col)
    has_grades <- ".grades" %in% names(sd)
  }
  sd <- sd[!is.na(sd[[lat]]) & !is.na(sd[[lon]]), , drop = FALSE]
  if (nrow(sd) == 0) return(NULL)

  concern <- concern_geoids(rv$results, rv$analyze_target %||% "undervax_count", "concern")
  nm <- if (!is.null(rv$school_col) && rv$school_col %in% names(sd)) as.character(sd[[rv$school_col]]) else rep(NA_character_, nrow(sd))
  if (!isTRUE(cfg$names)) nm <- rep(NA_character_, nrow(sd))
  enr <- if (!is.null(rv$eligible_col) && rv$eligible_col %in% names(sd)) as.numeric(sd[[rv$eligible_col]]) else rep(NA_real_, nrow(sd))
  cty <- unname(stats::setNames(geo_part$county, geo_part$id)[sd$GEOID])

  out <- data.frame(
    n   = nm, t = sd$GEOID, c = cty, e = enr,
    v   = round(sd$.vax_rate * 100, 1),
    u   = round(sd$.undervax_count),
    lat = round(as.numeric(sd[[lat]]), 5), lng = round(as.numeric(sd[[lon]]), 5),
    h   = sd$GEOID %in% concern,
    stringsAsFactors = FALSE
  )
  if (has_grades) out$g <- as.character(sd$.grades)
  attr(out, "has_grades") <- has_grades
  out
}

report_correction_label <- function(correction) {
  switch(correction, fdr = "false discovery rate", bonferroni = "Bonferroni", "no")
}

# Everything the HTML template needs, as a list ready for jsonlite.
report_build_payload <- function(rv, geo_part, cfg) {
  geo        <- rv$results
  method     <- attr(geo, "spatialert_method")     %||% "gi_star"
  correction <- attr(geo, "spatialert_correction") %||% "fdr"
  alpha      <- attr(geo, "spatialert_alpha")      %||% 0.05
  geo_level  <- attr(geo, "spatialert_geo_level")  %||% "areal unit"
  var_label  <- attr(geo, "spatialert_var_label")  %||% "undervaccinated individuals"
  target     <- rv$analyze_target %||% "undervax_count"
  is_gi      <- method %in% c("gi_star", "gi_star_consensus")
  consensus  <- identical(method, "gi_star_consensus")
  location   <- cfg$area
  loc_str    <- if (nzchar(location)) paste0(" in ", location) else ""
  geo_label  <- switch(geo_level, county = "county", tract = "census tract",
                       `block group` = "census block group", geo_level)
  geo_pl     <- spatialert_pluralize(geo_label)
  k_list     <- rv$knn_k_list %||% c(4, 6, 8, 10, 12)

  code <- geo_part$code
  n_hot <- sum(code == "H"); n_cold <- sum(code == "C"); n_ns <- sum(code == "N")
  hot_word  <- if (is_gi) "hotspot"  else "High-High cluster"
  cold_word <- if (is_gi) "coldspot" else "Low-Low cluster"
  concern_class <- if (identical(target, "vax_rate")) "C" else "H"
  concern_word  <- if (identical(target, "vax_rate")) cold_word else hot_word

  schools <- if (isTRUE(cfg$use_schools)) report_school_records(rv, geo_part, cfg) else NULL
  has_grades <- isTRUE(attr(schools, "has_grades"))
  n_schools_all <- if (is.null(schools)) 0L else nrow(schools)
  if (!is.null(schools)) attr(schools, "has_grades") <- NULL

  has_rate  <- !is.null(schools) && any(!is.na(schools$v))
  has_under <- !is.null(schools) && any(!is.na(schools$u))
  has_enrol <- !is.null(schools) && any(!is.na(schools$e))

  # County with the most areas of concern
  top_county <- NULL
  conc_mask <- code == concern_class
  if (any(conc_mask) && any(!is.na(geo_part$county[conc_mask]))) {
    tb <- sort(table(geo_part$county[conc_mask]), decreasing = TRUE)
    top_county <- list(name = names(tb)[1], n = as.integer(tb[[1]]), of = sum(conc_mask))
  }

  # Global clustering test
  gg <- rv$global_g
  global <- if (is_gi && isTRUE(gg$ran)) {
    list(ran = TRUE, sig = gg$p < 0.05, zTxt = sprintf("%.2f", gg$z),
         pTxt = if (gg$p < 0.001) "p < 0.001" else sprintf("p = %.3f", gg$p))
  } else list(ran = FALSE)

  # Areas with no schools
  n_no_school <- sum(geo_part$no_school) + geo_part$n_excluded
  ns_opt <- rv$no_school_opt %||% "zero"
  no_school_note <- switch(ns_opt,
    exclude = "they were left out of the analysis (light grey on the map)",
    mean    = "they were given the average value in the analysis and are shown as no data on the rate maps",
    "they were counted as zero in the analysis and are shown as no data on the rate maps")

  titles <- build_plot_titles(method, correction, alpha, geo_level, rv$state %||% "", location)
  version <- report_app_version()

  z_label <- if (!is_gi) "Local I Statistic" else if (consensus) "Gi* Z-Score (mean across k)" else "Gi* Z-Score"
  id_hdr  <- id_header(rv)
  has_county <- any(!is.na(geo_part$county))

  def_cols <- c(id_hdr, if (has_county) "County", "Classification", z_label,
                if (!consensus) "Adjusted P-Value")
  defs_sig <- build_table_footnotes(def_cols, method, correction, k_list, geo_label, target)
  if (consensus) {
    defs_sig <- c(defs_sig, paste0(
      "k-specs (hot / cold / total): the number of neighbor definitions under which the area was a ",
      "statistically significant hotspot, the number under which it was a coldspot, and the total number ",
      "tested (k = ", paste(k_list, collapse = ", "), " nearest neighbors)."))
  }
  defs_sch <- if (has_under && (rv$source_type %||% "derive") == "derive") {
    "% vacc. = percent vaccinated. Est. under-vacc. = enrolled students × (1 − vaccination rate). Only schools with usable enrollment and vaccination data are listed."
  } else character(0)

  about <- lapply(build_background(
      geo_label = geo_label, geo_pl = geo_pl, var_label = var_label, method = method,
      correction = correction, k_list = k_list, min_specs = rv$min_specs %||% 2,
      target = target, loc_str = loc_str, has_schools = !is.null(schools), global_g = rv$global_g),
    function(s) if (!is.null(s$bullets)) list(h = s$h, bullets = I(s$bullets)) else list(h = s$h, p = s$p))

  summary_text <- as.character(glue::glue(
    "The analysis identified {n_hot} {hot_word} {geo_label}(s) with significantly elevated ",
    "{var_label}{loc_str}, {n_cold} {cold_word} {geo_label}(s) with significantly lower values, ",
    "and {n_ns} {geo_label}(s) that were not statistically significant."))

  list(
    title = cfg$title, date = format(Sys.Date(), "%B %d, %Y"), version = version,
    subtitle = paste0(titles$title, " \u00b7 ", titles$subtitle),
    idHeader = id_hdr, geoNoun = geo_label, geoPl = geo_pl,
    zLabel = z_label, zShort = if (is_gi) "Gi*" else "Local I",
    zMax = max(abs(geo_part$stat), 1, na.rm = TRUE),
    labels = list(
      hot = if (is_gi) "Hotspot" else "High-High cluster",
      cold = if (is_gi) "Coldspot" else "Low-Low cluster",
      hotPl = if (is_gi) "Hotspots" else "High-High clusters",
      coldPl = if (is_gi) "Coldspots" else "Low-Low clusters",
      hotSub = if (identical(target, "vax_rate")) paste(geo_pl, "with significantly higher coverage") else paste(geo_pl, "with significantly more undervaccination"),
      coldSub = if (identical(target, "vax_rate")) paste(geo_pl, "with significantly lower coverage") else paste(geo_pl, "with significantly less undervaccination"),
      mapTitle = if (is_gi) "Hotspot classification" else "Cluster classification"
    ),
    counts = list(hot = n_hot, cold = n_cold, ns = n_ns),
    global = global,
    noSchools = n_no_school, noSchoolsNote = no_school_note,
    nSchoolsAll = n_schools_all,
    hasRate = has_rate, hasVax = isTRUE(geo_part$has_vax), hasUnder = has_under,
    hasCounty = has_county, hasGrades = has_grades, hasEnroll = has_enrol,
    hasKspecs = consensus, hasP = !consensus && any(!is.na(geo_part$pval)),
    hasExcluded = geo_part$n_excluded > 0,
    concernClass = concern_class, concernWord = concern_word,
    topCounty = top_county,
    summaryText = summary_text,
    about = about,
    methods = as.character(report_methods_text(rv, location)),
    defs = list(sig = I(as.character(defs_sig)), sch = I(as.character(defs_sch))),
    schools = if (is.null(schools)) list() else schools,
    countyGeo = if (isTRUE(cfg$county_lines) && !is.null(geo_part$county_geojson)) as.character(geo_part$county_geojson) else NULL,
    bases = report_explore_bases(rv, geo_part, cfg),
    cfg = list(
      sections = I(cfg$sections), layout = cfg$layout,
      sizeBy = isTRUE(cfg$size_by) && has_enrol,
      layers = list(all = isTRUE(cfg$layers$all), hot = isTRUE(cfg$layers$hot), concern = isTRUE(cfg$layers$concern)),
      schoolLayer = cfg$school_layer, threshold = cfg$threshold,
      tables = list(sig = isTRUE(cfg$tables$sig), sch = isTRUE(cfg$tables$sch), schScope = cfg$sch_scope %||% "concern"),
      countyLines = isTRUE(cfg$county_lines) && !is.null(geo_part$county_geojson),
      incNS = isTRUE(cfg$inc_ns), defs = isTRUE(cfg$defs), pageSize = cfg$page_size, csv = isTRUE(cfg$csv)
    )
  )
}


# ── UI ────────────────────────────────────────────────────────────────────────

mod_report_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 380,
      uiOutput(ns("controls"))
    ),
    bslib::card(
      card_header(
        class = "d-flex align-items-center gap-3 flex-wrap",
        style = "background-color: #E9E2F3; border-bottom: 2px solid #4F2D7F;",
        tags$strong(style = "color:#4F2D7F; font-size:1.15rem;", "Live preview"),
        tags$span(class = "small text-muted",
                  "This is what the downloaded file looks like. Try the map, layers and tables.")
      ),
      bslib::card_body(
        class = "p-0",
        # fills the whole card, so no blank band under the preview
        uiOutput(ns("preview"),
                 container = function(...) tags$div(class = "html-fill-item", style = "min-height: 560px; position: relative;", ...))
      ),
      full_screen = TRUE
    )
  )
}


# ── Server ────────────────────────────────────────────────────────────────────

mod_report_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    has_schools <- reactive(!is.null(rv$school_data) && !is.null(rv$results))
    has_rate    <- reactive(has_schools() && any(!is.na(rv$school_data$.vax_rate)))

    # Area-level pieces that do not depend on the builder choices (cached per analysis)
    geo_part <- reactive({
      req(rv$results)
      report_geo_part(rv)
    })

    # ── Section order (checkbox + up/down buttons) ───────────────────────────
    sec_order <- reactiveVal(names(REPORT_SECTIONS))

    output$sec_list <- renderUI({
      ord <- sec_order()
      tags$ul(class = "list-unstyled mb-0 d-flex flex-column gap-2",
        lapply(seq_along(ord), function(i) {
          k <- ord[i]
          tags$li(
            class = "d-flex align-items-center gap-2 border rounded px-2 py-1 bg-white",
            div(class = "flex-grow-1 mb-0",
                checkboxInput(ns(paste0("sec_", k)), REPORT_SECTIONS[[k]],
                              value = isolate(input[[paste0("sec_", k)]]) %||% TRUE)),
            actionButton(ns(paste0("up_", k)), "\u2191", class = "btn-sm btn-outline-primary",
                         `aria-label` = paste("Move", REPORT_SECTIONS[[k]], "up"),
                         disabled = if (i == 1) NA else NULL),
            actionButton(ns(paste0("dn_", k)), "\u2193", class = "btn-sm btn-outline-primary",
                         `aria-label` = paste("Move", REPORT_SECTIONS[[k]], "down"),
                         disabled = if (i == length(ord)) NA else NULL)
          )
        })
      )
    })

    lapply(names(REPORT_SECTIONS), function(k) {
      observeEvent(input[[paste0("up_", k)]], {
        o <- sec_order(); i <- match(k, o)
        if (i > 1) { o[c(i - 1, i)] <- o[c(i, i - 1)]; sec_order(o) }
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("dn_", k)]], {
        o <- sec_order(); i <- match(k, o)
        if (i < length(o)) { o[c(i, i + 1)] <- o[c(i + 1, i)]; sec_order(o) }
      }, ignoreInit = TRUE)
    })

    # ── Controls ──────────────────────────────────────────────────────────────
    output$controls <- renderUI({
      if (is.null(rv$results)) {
        return(div(class = "alert alert-light border", style = "color: #333333;",
                   icon("circle-info"), " ",
                   "Run an analysis on the Analysis tab first. The report is built from its results."))
      }
      sch  <- has_schools()
      rate <- has_rate()
      vax  <- isTRUE(geo_part()$has_vax)
      concern_lbl <- if (identical(rv$analyze_target, "vax_rate")) "Schools in coldspots" else "Schools in hotspots"
      default_area <- get_state_title(rv$state %||% "", "") %||% ""
      grp <- function(title, ...) {
        div(class = "border rounded p-3 bg-white",
            tags$h6(class = "text-uppercase text-muted small fw-bold mb-2", title), ...)
      }
      cond <- function(id) paste0("input['", ns(id), "']")
      meas <- report_available_measures(rv)
      base_choices <- c(
        setNames(meas, vapply(meas, function(m) EXPLORE_MEASURES[[m]]$label, "")),
        "Area boundaries only" = "boundaries")
      grade_lv <- if (!is.null(rv$grade_col) && !is.null(rv$uploaded_data) && rv$grade_col %in% names(rv$uploaded_data))
        sort(unique(as.character(rv$uploaded_data[[rv$grade_col]]))) else NULL
      es <- isolate(rv$explore_settings) %||% list()
      cond_not_custom <- paste0(cond("bin_method"), " != 'custom' && ", cond("bin_method"), " != '__explore__'")
      cond_custom     <- paste0(cond("bin_method"), " == 'custom'")

      tagList(
        div(
          h5("Build your report", class = "text-primary fw-bold mb-1"),
          p(class = "small text-muted mb-0",
            "Choose what goes in. The preview updates as you go. The Word report follows the same choices, with static maps (no schools unless you pick them below).")
        ),
        grp("Title",
          textInput(ns("title"), "Report title", value = "Spatial Hotspot Analysis"),
          textInput(ns("area"), "Study area", value = default_area, placeholder = "e.g. South Carolina")
        ),
        grp("Sections, in order", uiOutput(ns("sec_list"))),
        conditionalPanel(
          condition = cond("sec_maps"),
          grp("Map and tables",
            selectInput(ns("layout"), "Layout",
                        choices = c("Map and table side by side" = "side", "Map above table" = "stack")),
            tags$label(class = "form-label fw-semibold small", "Explore maps readers can switch between"),
            p(class = "small text-muted mb-1",
              "The hotspot map is always included. Tick any of the maps from the Explore tab to add them."),
            checkboxGroupInput(ns("bases"), NULL, choices = base_choices, selected = character(0)),
            if (!is.null(rv$grade_col) && !is.null(grade_lv) && length(base_choices) > 1) {
              selectInput(ns("grade"), "Grade shown on these maps",
                          choices = c("All grades combined" = "__all__", setNames(grade_lv, grade_lv)),
                          selected = keep_val(es$grade, c("__all__", grade_lv), "__all__"))
            },
            if (length(setdiff(meas, "vax_rate")) > 0) {
              conditionalPanel(
                condition = paste0("input['", ns("bases"), "'] && input['", ns("bases"), "'].length > 0"),
                selectInput(ns("bin_method"), "Color classes (all maps except vaccination rate)",
                            choices = c("Same as the Explore tab" = "__explore__", EXPLORE_BIN_METHODS),
                            selected = "__explore__"),
                conditionalPanel(
                  condition = cond_not_custom,
                  sliderInput(ns("bin_n"), "Number of classes", min = 3, max = 8, step = 1,
                              value = es$bin_n %||% 5)
                ),
                conditionalPanel(
                  condition = cond_custom,
                  lapply(setdiff(meas, "vax_rate"), function(m) {
                    textInput(ns(paste0("bin_custom_", m)),
                              paste0("Thresholds: ", EXPLORE_MEASURES[[m]]$label),
                              placeholder = "e.g. 5, 10, 25, 50")
                  })
                )
              )
            },
            if (!is.null(geo_part()$county_geojson)) {
              checkboxInput(ns("county_lines"), "Let readers show county boundaries (thin black lines)", TRUE)
            },
            if (sch) tagList(
              tags$label(class = "form-label fw-semibold small", "School layers readers can switch on"),
              checkboxInput(ns("lay_all"), "All schools", TRUE),
              checkboxInput(ns("lay_hot"), concern_lbl, TRUE),
              checkboxInput(ns("lay_concern"), "Schools of concern", TRUE),
              selectInput(ns("school_layer"), "Map opens with",
                          choices = c("No schools" = "off", "Schools of concern" = "concern",
                                      "All schools" = "all", setNames("hot", concern_lbl)),
                          selected = "off"),
              if (rate) numericInput(ns("threshold"), "Schools of concern: below this % vaccinated",
                                     value = 95, min = 0, max = 100, step = 1),
              if ("enrolled" %in% meas) {
                checkboxInput(ns("size_by"), "Size school points by enrollment",
                              value = isTRUE(es$size_by))
              },
              selectInput(ns("word_layer"), "Schools on the Word report's maps",
                          choices = c("None (default)" = "none", "Schools of concern" = "concern",
                                      "All schools" = "all", setNames("hot", concern_lbl)),
                          selected = "none")
            ),
            tags$label(class = "form-label fw-semibold small mt-2", "Tables"),
            checkboxInput(ns("tbl_sig"), "Statistically significant areas", TRUE),
            div(class = "ms-4",
                checkboxInput(ns("tbl_ns"), "Also list the not-significant areas (larger file)", FALSE)),
            if (sch) checkboxInput(ns("tbl_sch"), "Schools table", TRUE),
            if (sch) {
              conditionalPanel(
                condition = paste0("input['", ns("tbl_sch"), "']"),
                div(class = "ms-4",
                    selectInput(ns("sch_scope"), "Schools listed",
                                choices = c("Schools of concern" = "concern",
                                            setNames("hot", concern_lbl),
                                            "All schools (larger file)" = "all"),
                                selected = "concern"))
              )
            },
            if (sch && !is.null(rv$grade_col)) checkboxInput(ns("combine"), "Combine grades (one row per school)", TRUE),
            checkboxInput(ns("defs"), "Short footnote under the tables", TRUE),
            selectInput(ns("page_size"), "Rows per page", choices = c(10, 25, 50), selected = 10)
          )
        ),
        grp("Sharing",
          if (sch) checkboxInput(ns("names"), "Show school names", TRUE),
          checkboxInput(ns("csv"), "Add CSV download buttons to the tables", TRUE),
          uiOutput(ns("size_note"))
        ),
        div(class = "d-flex flex-column gap-2",
          downloadButton(ns("dl_html"), "Download interactive report (.html)", class = "btn-primary w-100"),
          downloadButton(ns("dl_docx"), "Download Word report (.docx)", class = "btn-outline-primary w-100")
        )
      )
    })

    # ── Choices as one list ───────────────────────────────────────────────────
    report_cfg <- reactive({
      req(rv$results)
      ord <- sec_order()
      on  <- vapply(ord, function(k) isTRUE(report_inp(input, paste0("sec_", k), TRUE)), logical(1))
      sch <- has_schools()
      lay <- list(all  = sch && isTRUE(report_inp(input, "lay_all", TRUE)),
                  hot  = sch && isTRUE(report_inp(input, "lay_hot", TRUE)),
                  concern = sch && isTRUE(report_inp(input, "lay_concern", TRUE)))
      tbl <- list(sig = isTRUE(report_inp(input, "tbl_sig", TRUE)),
                  sch = sch && isTRUE(report_inp(input, "tbl_sch", TRUE)))
      start <- report_inp(input, "school_layer", "off")
      if (!identical(start, "off") && !isTRUE(lay[[start]])) start <- "off"
      thr <- suppressWarnings(as.numeric(report_inp(input, "threshold", 95)))
      if (is.na(thr)) thr <- 95
      list(
        title = report_inp(input, "title", "Spatial Hotspot Analysis"),
        area  = report_inp(input, "area", ""),
        sections = ord[on],
        layout = report_inp(input, "layout", "side"),
        bases = as.character(input$bases %||% character(0)),
        grade = report_inp(input, "grade", "__all__"),
        bins  = report_bins(input, rv),
        size_by = isTRUE(input$size_by),
        layers = lay, school_layer = start, threshold = thr, tables = tbl,
        inc_ns = isTRUE(input$tbl_ns), defs = isTRUE(report_inp(input, "defs", TRUE)),
        page_size = as.integer(report_inp(input, "page_size", 10)),
        csv = isTRUE(report_inp(input, "csv", TRUE)),
        names = isTRUE(report_inp(input, "names", TRUE)),
        combine = isTRUE(report_inp(input, "combine", TRUE)),
        sch_scope = report_inp(input, "sch_scope", "concern"),
        county_lines = isTRUE(report_inp(input, "county_lines", TRUE)),
        use_schools = sch
      )
    })
    report_cfg_slow <- debounce(report_cfg, 700)

    report_html <- reactive({
      cfg <- report_cfg_slow()
      payload <- report_build_payload(rv, geo_part(), cfg)
      build_html_report(payload, geo_part()$geojson, title = cfg$title)
    })

    output$preview <- renderUI({
      if (is.null(rv$results)) {
        return(div(class = "p-4 text-muted", "The preview appears here once an analysis has been run."))
      }
      tags$iframe(
        srcdoc = report_html(),
        title  = "Report preview",
        style  = "position: absolute; inset: 0; width: 100%; height: 100%; border: 0; background: #fff;"
      )
    })

    output$size_note <- renderUI({
      req(rv$results)
      mb <- tryCatch(nchar(report_html(), type = "bytes") / 1024^2, error = function(e) NA)
      if (is.na(mb)) return(NULL)
      div(class = "small text-muted", sprintf("File size: about %.1f MB.", mb))
    })

    # ── Interactive HTML download ─────────────────────────────────────────────
    output$dl_html <- downloadHandler(
      filename = function() paste0("spatialert_report_", Sys.Date(), ".html"),
      content  = function(file) {
        req(rv$results)
        cfg  <- report_cfg()
        html <- build_html_report(report_build_payload(rv, geo_part(), cfg),
                                  geo_part()$geojson, title = cfg$title)
        writeBin(charToRaw(enc2utf8(html)), file)
      }
    )

    # ── Word download (same choices) ──────────────────────────────────────────
    output$dl_docx <- downloadHandler(
      filename = function() paste0("spatialert_report_", Sys.Date(), ".docx"),
      content  = function(file) {
        req(rv$results)
        want <- function(id) isTRUE(input[[id]] %||% TRUE)

        method     <- attr(rv$results, "spatialert_method")     %||% "gi_star"
        correction <- attr(rv$results, "spatialert_correction") %||% "fdr"
        alpha      <- attr(rv$results, "spatialert_alpha")      %||% 0.05
        geo_level  <- attr(rv$results, "spatialert_geo_level")  %||% "areal unit"
        var_label  <- attr(rv$results, "spatialert_var_label")  %||% "undervaccinated individuals"
        location   <- input$area %||% ""

        methods_txt <- report_methods_text(rv, location)

        geo_label <- switch(geo_level,
          county = "county", tract = "census tract",
          `block group` = "census block group", geo_level
        )
        loc_str <- if (nchar(location) > 0) paste0(" in ", location) else ""

        # Summary counts
        if (method %in% c("gi_star", "gi_star_consensus")) {
          n_hot  <- sum(rv$results$hotspot_class == "Hotspot",         na.rm = TRUE)
          n_cold <- sum(rv$results$hotspot_class == "Coldspot",        na.rm = TRUE)
          n_ns   <- sum(rv$results$hotspot_class == "Not significant", na.rm = TRUE)
          cls_label <- "hotspot"
        } else {
          n_hot  <- sum(rv$results$lisa_class == "High-High", na.rm = TRUE)
          n_cold <- sum(rv$results$lisa_class == "Low-Low",   na.rm = TRUE)
          n_ns   <- nrow(rv$results) - n_hot - n_cold
          cls_label <- "High-High cluster"
        }

        # Plot titles
        titles <- build_plot_titles(
          method     = method,
          correction = correction,
          alpha      = alpha,
          geo_level  = geo_level,
          state      = rv$state %||% "",
          location   = location
        )

        geo_pl      <- spatialert_pluralize(geo_label)
        target_now  <- rv$analyze_target %||% "undervax_count"
        has_schools <- isTRUE(input$tbl_sch) && !is.null(rv$school_data)
        # Static maps: the hotspot map plus every Explore map ticked for the HTML report
        cfg_now  <- report_cfg()
        gp_now   <- geo_part()
        word_layer <- input$word_layer %||% "none"
        static_maps <- tryCatch(
          report_static_maps(rv, gp_now, cfg_now, titles, word_layer),
          error = function(e) list())

        # Build Word document
        doc <- officer::read_docx()

        doc <- officer::body_add_par(
          doc, input$title %||% "Spatial Hotspot Analysis",
          style = "heading 1"
        )
        doc <- officer::body_add_par(
          doc, format(Sys.Date(), "%B %d, %Y"), style = "Normal"
        )
        doc <- officer::body_add_par(doc, " ", style = "Normal")

        blk_summary <- function(doc) {
        doc <- officer::body_add_par(doc, "Summary", style = "heading 2")
        doc <- officer::body_add_par(doc,
          glue::glue(
            "The analysis identified {n_hot} {cls_label} {geo_label}(s) with ",
            "significantly elevated {var_label}{loc_str}, {n_cold} coldspot ",
            "{geo_label}(s) with significantly lower values, and {n_ns} ",
            "{geo_label}(s) that were not statistically significant."
          ),
          style = "Normal"
        )
        doc <- officer::body_add_par(doc, " ", style = "Normal")
        
        doc
        }
        blk_about <- function(doc) {
        # ── About this analysis (plain language) ──────────────────────────────
        bg <- build_background(
          geo_label   = geo_label, geo_pl = geo_pl, var_label = var_label,
          method      = method, correction = correction,
          k_list      = rv$knn_k_list %||% c(4, 6, 8, 10, 12),
          min_specs   = rv$min_specs %||% 2,
          target      = target_now, loc_str = loc_str,
          has_schools = has_schools, global_g = rv$global_g
        )
        if (length(bg) > 0) doc <- officer::body_add_par(doc, "About this analysis", style = "heading 2")
        for (sec in bg) {
          doc <- officer::body_add_par(doc, sec$h, style = "heading 3")
          if (!is.null(sec$p)) doc <- officer::body_add_par(doc, sec$p, style = "Normal")
          for (b in sec$bullets) {
            doc <- officer::body_add_par(doc, paste0("• ", b), style = "Normal")
          }
        }
        doc <- officer::body_add_par(doc, " ", style = "Normal")

        doc
        }
        blk_sig_table <- function(doc) {
        # ── Results table, with column definitions underneath ─────────────────
        if (isTRUE(input$tbl_sig %||% TRUE)) {
        doc <- officer::body_add_par(doc, "Statistically significant areas", style = "heading 2")

        # Only areas classified as a hotspot or coldspot (not "Not significant")
        sig_all <- build_results_df(rv)
        sig_all <- sig_all[sig_all$Classification %in%
                             c("Hotspot", "Coldspot", "High-High", "Low-Low"), , drop = FALSE]
        n_sig   <- nrow(sig_all)
        cap_sig <- 30

        if (n_sig == 0) {
          doc <- officer::body_add_par(doc, paste0(
            "No ", geo_pl, " were classified as statistically significant hotspots or coldspots."),
            style = "Normal")
        } else {
          doc <- officer::body_add_par(doc, paste0(
            "This table lists the ", n_sig, " ", if (n_sig == 1) geo_label else geo_pl,
            " classified as a hotspot or coldspot, ordered by the strength of the result. ",
            "Areas that were not significant are not shown",
            if (n_sig > cap_sig) paste0("; the first ", cap_sig, " are listed here") else "",
            ". The full results can be downloaded as a CSV from the app."),
            style = "Normal")

          # With school data: show each area's school counts (as in the HTML report).
          idh <- id_header(rv)
          thr_w <- cfg_now$threshold %||% 95
          rec_w <- if (!is.null(rv$school_data)) {
            tryCatch(report_school_records(rv, gp_now, list(combine = isTRUE(cfg_now$combine), names = FALSE)),
                     error = function(e) NULL)
          } else NULL
          if (!is.null(rec_w) && nrow(rec_w) > 0 && idh %in% names(sig_all)) {
            conc_w <- rec_w$h & (is.na(rec_w$v) | rec_w$v < thr_w)
            n_by <- table(rec_w$t); c_by <- table(rec_w$t[conc_w])
            tbl_data <- sig_all[, intersect(c(idh, "County", "Classification"), names(sig_all)), drop = FALSE] |>
              head(cap_sig) |> as.data.frame()
            ids_w <- as.character(tbl_data[[idh]])
            tbl_data$Schools <- as.integer(ifelse(is.na(n_by[ids_w]), 0L, n_by[ids_w]))
            tbl_data[["Of concern"]] <- as.integer(ifelse(is.na(c_by[ids_w]), 0L, c_by[ids_w]))
            school_cols_w <- TRUE
          } else {
            school_cols_w <- FALSE
            tbl_data <- sig_all |>
              head(cap_sig) |>
              as.data.frame() |>
              dplyr::mutate(dplyr::across(where(is.numeric), ~ round(.x, 2)))
          }

          ft <- flextable::flextable(tbl_data) |>
            flextable::theme_vanilla() |>
            flextable::fontsize(size = 8, part = "all") |>
            flextable::padding(padding = 3, part = "all") |>
            fit_report_table()

          doc <- flextable::body_add_flextable(doc, ft)

          if (school_cols_w) {
            is_gi_w <- method %in% c("gi_star", "gi_star_consensus")
            cw_w <- if (identical(target_now, "vax_rate")) { if (is_gi_w) "coldspot" else "Low-Low" } else { if (is_gi_w) "hotspot" else "High-High" }
            doc <- add_small_par(doc, paste0(
              "Of concern: schools in a ", cw_w, " ", geo_label, " that are below ", thr_w, "% vaccinated. ",
              "The Gi* z-scores and p-values are in the results CSV."))
          } else {
            notes <- build_table_footnotes(
              cols = names(tbl_data), method = method, correction = correction,
              k_list = rv$knn_k_list %||% c(4, 6, 8, 10, 12),
              geo_label = geo_label, target = target_now
            )
            doc <- add_small_par(doc, "Column definitions", bold = TRUE)
            for (nt in notes) doc <- add_small_par(doc, nt)
          }
        }
        doc <- officer::body_add_par(doc, " ", style = "Normal")
        }

        doc
        }
        blk_school_table <- function(doc) {
        # ── Schools of concern (optional; Mode A only) ────────────────────────
        if (has_schools) {
          thr <- input$threshold %||% 95
          if (is.na(thr)) thr <- 95
          sc_choice <- input$sch_scope %||% "concern"
          st <- tryCatch(
            build_school_table(
              rv, scope = if (identical(sc_choice, "all")) "all" else "concern",
              threshold = if (identical(sc_choice, "concern")) thr else 101, area_pick = "__all__",
              extras = school_extra_default(rv$school_data),
              combine = isTRUE(input$combine)
            ),
            error = function(e) e
          )
          doc <- officer::body_add_par(doc, if (identical(sc_choice, "concern")) "Schools of concern" else "Schools", style = "heading 2")

          if (inherits(st, "error")) {
            doc <- officer::body_add_par(doc, paste0(
              "The schools list could not be built: ", conditionMessage(st)), style = "Normal")
          } else {
            is_gi <- method %in% c("gi_star", "gi_star_consensus")
            concern_name <- if (identical(target_now, "vax_rate")) {
              if (is_gi) "coldspot" else "Low-Low"
            } else {
              if (is_gi) "hotspot" else "High-High"
            }
            scope_txt <- paste0(concern_name, " ", geo_pl)

            cap   <- 50
            n_all <- nrow(st$table)
            if (!identical(sc_choice, "concern")) {
              intro <- paste0("This table lists ", if (identical(sc_choice, "all")) "all schools" else paste0("schools located in ", scope_txt),
                              ", ordered by the strength of the area result and then by the estimated number of undervaccinated students (",
                              n_all, " record(s)",
                              if (n_all > cap) paste0("; the first ", cap, " are shown. Download the schools CSV from the interactive report for the full list.") else ".", ")")
              if (n_all <= cap) intro <- sub("\\.\\)$", ").", intro)
            } else if (n_all == 0) {
              intro <- if (st$has_rate) {
                paste0("No schools located in ", scope_txt, " had a vaccination rate below ",
                       st$threshold, "% (", st$n_in_areas, " school records are located in ",
                       "these areas).")
              } else {
                paste0("No schools are located in ", scope_txt, ".")
              }
            } else {
              intro <- if (st$has_rate) {
                paste0("This table lists schools located in ", scope_txt,
                       " with a vaccination rate below ", st$threshold, "%, ordered by ",
                       "the strength of the area result and then by the estimated number ",
                       "of undervaccinated students. ", n_all, " record(s) met these criteria")
              } else {
                paste0("This table lists schools located in ", scope_txt, " (", n_all, " record(s)")
              }
              intro <- paste0(intro, if (n_all > cap) {
                paste0("; the first ", cap, " are shown. Download the schools list (CSV) ",
                       "from the app for the full list.")
              } else {
                "."
              })
            }
            doc <- officer::body_add_par(doc, intro, style = "Normal")

            if (n_all > 0) {
              keep <- c(id_header(rv), "School", "Grade", "Grades", "County", "county",
                        if (!identical(sc_choice, "concern")) "Area classification",
                        "Enrolled", "% vaccinated", "Est. undervaccinated students")
              sch  <- st$table[, names(st$table) %in% keep, drop = FALSE] |> head(cap)
              fts  <- flextable::flextable(sch) |>
                flextable::theme_vanilla() |>
                (function(x) {
                  lab <- list("% vaccinated" = "% vacc.",
                              "Est. undervaccinated students" = "Est. under-vacc.")
                  lab <- lab[names(lab) %in% names(sch)]
                  if (length(lab)) flextable::set_header_labels(x, values = lab) else x
                })() |>
                flextable::fontsize(size = 8, part = "all") |>
                flextable::padding(padding = 3, part = "all") |>
                fit_report_table(widths = school_report_widths(names(sch), id_header(rv)))
              doc <- flextable::body_add_flextable(doc, fts)
              if ((rv$source_type %||% "derive") == "derive" &&
                  "Est. undervaccinated students" %in% names(sch)) {
                doc <- add_small_par(doc, paste0(
                  "% vacc. = percent vaccinated. Est. under-vacc. = enrolled students × ",
                  "(1 − vaccination rate). Only schools with usable enrollment and ",
                  "vaccination data are listed."))
              }
            }
          }
          doc <- officer::body_add_par(doc, " ", style = "Normal")
        }

        doc
        }
        blk_methods <- function(doc) {
          doc <- officer::body_add_par(doc, "Methods", style = "heading 2")
          doc <- officer::body_add_par(doc, methods_txt, style = "Normal")
        
        doc
        }
        blk_maps <- function(doc) {
          if (length(static_maps) > 0) {
            doc <- officer::body_add_par(doc, "Maps", style = "heading 2")
            for (m in static_maps) {
              doc <- officer::body_add_par(doc, m$title, style = "heading 3")
              doc <- officer::body_add_img(doc, src = m$file, width = 6, height = 5)
              if (nzchar(m$note)) doc <- add_small_par(doc, m$note)
            }
            doc <- officer::body_add_par(doc, " ", style = "Normal")
          }
          doc <- blk_sig_table(doc)
          doc <- blk_school_table(doc)
          doc
        }
        ord <- sec_order()
        for (k in ord) {
          if (!isTRUE(input[[paste0("sec_", k)]] %||% TRUE)) next
          doc <- switch(k,
            summary = blk_summary(doc),
            maps    = blk_maps(doc),
            about   = blk_about(doc),
            methods = blk_methods(doc),
            doc)
        }

        print(doc, target = file)
      }
    )
  })
}
