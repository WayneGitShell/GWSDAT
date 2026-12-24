
latlon_to_xy <- function(lat, lon, lat0, lon0) {
  
  R <- 6371000  # Earth radius, metres
  
  x <- R * (lon - lon0) * pi / 180 * cos(lat0 * pi / 180)
  y <- R * (lat - lat0) * pi / 180
  
  data.frame(XCoord = x, YCoord = y)
}

xy_to_latlon <- function(x, y, lat0, lon0) {
  
  R <- 6371000
  
  lat <- lat0 + (y / R) * 180 / pi
  lon <- lon0 + (x / (R * cos(lat0 * pi / 180))) * 180 / pi
  
  list(LATITUDE = lat, LONGITUDE = lon)
}






make_raster_surface <- function(dat, crs = "EPSG:4326") {
  dat1 <- expand.grid(x = dat$x, y = dat$y)
  dat1$z <- as.numeric(dat$z)
  
  r <- raster::raster(raster::extent(dat1[, c("x", "y")]), ncol = 100, nrow = 100)
  r <- raster::rasterize(dat1[, c("x", "y")], r, dat1$z, fun = mean)
  #raster::crs(r) <- sp::CRS("EPSG:4269")
  raster::crs(r) <- crs
  #crs(r) <- "+init=epsg:4269"
  r
}

sharpen_leaflet_surface <- function(surface, factor = 5L) {
  nr <- nrow(surface)
  nc <- ncol(surface)
  values <- matrix(raster::values(surface), nrow = nr, ncol = nc, byrow = TRUE)
  x <- pmin(nc, pmax(1, (seq_len(nc * factor) - 0.5) / factor + 0.5))
  y <- pmin(nr, pmax(1, (seq_len(nr * factor) - 0.5) / factor + 0.5))
  x0 <- floor(x)
  y0 <- floor(y)
  x1 <- pmin(x0 + 1L, nc)
  y1 <- pmin(y0 + 1L, nr)
  dx <- x - x0
  dy <- y - y0

  weighted <- matrix(0, length(y), length(x))
  total_weight <- weighted
  for (row in 0:1) {
    for (col in 0:1) {
      samples <- values[if (row == 0) y0 else y1, if (col == 0) x0 else x1, drop = FALSE]
      weights <- outer(if (row == 0) 1 - dy else dy, if (col == 0) 1 - dx else dx)
      weights[is.na(samples)] <- 0
      samples[is.na(samples)] <- 0
      weighted <- weighted + samples * weights
      total_weight <- total_weight + weights
    }
  }
  interpolated <- weighted / total_weight
  # Keep the original footprint; missing neighbours must not erase valid edge cells.
  interpolated[is.na(values[round(y), round(x), drop = FALSE])] <- NA_real_
  result <- raster::disaggregate(surface, fact = factor)
  raster::setValues(result, as.vector(t(interpolated)))
}

leaflet_concentration_colours <- function(csite, substance, prediction) {
  contour <- csite$ui_attr$contour_selected
  scale_to_data <- csite$ui_attr$spatial_options["Scale colours to Data"] &&
    prediction$Do.Image && !grepl("-Circles$", contour)
  if (scale_to_data) {
    if (!any(is.finite(prediction$data$z))) {
      stop("Cannot scale the colour key: the concentration surface has no finite values.")
    }
    levels <- pretty(range(prediction$data$z, finite = TRUE), 20)
  } else {
    if (!is.null(csite$ui_attr$lev_cut_by_solute)) {
      levels <- csite$ui_attr$lev_cut_by_solute[[substance]]
      levels[levels > 10^6] <- 10^6
      levels <- sort(unique(c(na.omit(levels), 10^6)))
    } else {
      levels <- csite$ui_attr$lev_cut
    }
    if (csite$ui_attr$pred_interval == "% sd") {
      levels <- csite$ui_attr$sd_lev_cut
    } else {
      if (csite$ui_attr$conc_unit_selected == "mg/l") levels <- levels / 10
      if (csite$ui_attr$conc_unit_selected == "ng/l") levels <- levels * 10
    }
  }

  n.col <- length(levels) - 1
  colours <- switch(sub("-Circles$", "", contour),
    "Conc-Terrain" = if (scale_to_data) terrain.colors(n.col) else terrain.colors(n.col + 1)[seq_len(n.col)],
    "Conc-Topo" = topo.colors(n.col),
    "Conc-GreyScale" = GWSDAT.GrayScale(n.col),
    stop("Unsupported concentration plot type: ", contour)
  )
  pal <- leaflet::colorBin(colours, bins = levels, right = TRUE, na.color = "#00000000")
  labels <- paste(utils::head(levels, -1), utils::tail(levels, -1), sep = " - ")
  if (!scale_to_data) labels[length(labels)] <- paste0("> ", levels[length(levels) - 1])
  list(palette = pal, colours = colours, labels = labels, levels = levels)
}

leaflet_napl_colours <- function(csite) {
  napl_data <- csite$All.Data$NAPL.Thickness.Data
  if (is.null(napl_data)) {
    stop("NAPL thickness data are unavailable for the NAPL-Circles plot.")
  }
  levels <- attr(napl_data, "lev_cuts")
  if (!is.numeric(levels) || length(levels) < 2L ||
      any(!is.finite(levels)) || any(diff(levels) <= 0)) {
    stop("NAPL thickness colour breaks must be finite and strictly increasing.")
  }
  colours <- grDevices::heat.colors(length(levels) - 1L)
  labels <- paste(utils::head(levels, -1), utils::tail(levels, -1), sep = " - ")
  labels[length(labels)] <- paste0("> ", levels[length(levels) - 1L])
  list(
    colours = colours,
    labels = labels,
    levels = levels,
    title = paste0("NAPL Thickness (", csite$All.Data$NAPL.Units, ")")
  )
}

format_leaflet_ticks <- function(ticks) {
  for (digits in 12:17) {
    labels <- format(ticks, trim = TRUE, digits = digits)
    if (!anyDuplicated(labels)) return(labels)
  }
  labels
}

leaflet_groundwater_contours <- function(flows) {
  warn <- getOption("warn")
  on.exit(options(warn = warn), add = TRUE)
  surface <- GWSDAT.GW.Contour(flows)
  options(warn = warn)
  grDevices::contourLines(surface)
}

# georeferenced selects geographic basemaps; FALSE uses the site's planar coordinates.
create_leaflet_map_unified <- function(csite, substance, timepoint, UseReducedWellSet,
                                       sample_Omitted_Wells, georeferenced,
                                       plume_threshold = csite$ui_attr$plume_thresh[substance],
                                       proxy = NULL, session = NULL, surface_opacity = 0.7) {
  if (!is.logical(georeferenced) || length(georeferenced) != 1L || is.na(georeferenced)) {
    stop("georeferenced must be a single TRUE or FALSE value.")
  }
  if (!is.numeric(surface_opacity) || length(surface_opacity) != 1L ||
      !is.finite(surface_opacity) || surface_opacity < 0 || surface_opacity > 1) {
    stop("surface_opacity must be a single finite number between 0 and 1.")
  }
  coords <- csite$All.Data$sample_loc$data
  x <- coords$XCoord
  y <- coords$YCoord
  contour <- csite$ui_attr$contour_selected
  napl_plot <- identical(contour, "NAPL-Circles")
  map_title <- paste0(
    if (substance != " ") paste0(substance, if (napl_plot) paste0(" (", csite$ui_attr$conc_unit_selected, ")"), " : "),
    pasteAggLimit(timepoint, csite$GWSDAT_Options$Aggby),
    if (csite$Aquifer != "") paste0(" : Aquifer-", csite$Aquifer)
  )
  concentration_circle_plot <- contour %in% c(
    "Conc-Terrain-Circles", "Conc-Topo-Circles", "Conc-GreyScale-Circles"
  )
  circle_plot <- concentration_circle_plot || napl_plot
  concentration_group <- if (napl_plot) {
    "NAPL circles"
  } else if (circle_plot) {
    "Concentration circles"
  } else {
    "Concentration surface"
  }
  napl_data <- NULL
  napl_observations <- NULL
  napl_wells <- character()
  if (napl_plot) {
    napl_data <- csite$All.Data$NAPL.Thickness.Data
    if (is.null(napl_data)) {
      stop("NAPL thickness data are unavailable for the NAPL-Circles plot.")
    }
    required_columns <- c("AggDate", "Result.Corr.ND", "XCoord", "YCoord", "WellName")
    if (!all(required_columns %in% names(napl_data)) ||
        !is.numeric(napl_data$Result.Corr.ND) ||
        !is.numeric(napl_data$XCoord) || !is.numeric(napl_data$YCoord)) {
      stop("NAPL thickness data must contain numeric values and coordinates.")
    }
    napl_observations <- napl_data[napl_data$AggDate == timepoint, , drop = FALSE]
    napl_wells <- attr(napl_data, "NAPL.Wells")
    if (is.null(napl_wells)) napl_wells <- unique(as.character(napl_data$WellName))
  }
  if (!georeferenced &&
      (!is.numeric(x) || !is.numeric(y) || length(x) == 0 ||
       any(!is.finite(x)) || any(!is.finite(y)))) {
    stop("Site XCoord and YCoord must contain finite numeric coordinates.")
  }

  prediction <- interpConc(csite, substance, timepoint, UseReducedWellSet)
  plume_stats <- NULL
  if (isTRUE(csite$ui_attr$spatial_options["Plume Diagnostics"])) {
    plume_stats <- getPlumeStats(
      csite, substance, timepoint, prediction$data, plume_threshold,
      csite$ui_attr$ground_porosity, UseReducedWellSet
    )
    plume_contours <- if (!circle_plot && any(is.finite(prediction$data$z))) {
      grDevices::contourLines(prediction$data, levels = plume_stats$conc_thresh)
    } else {
      list()
    }
  }
  if (!georeferenced &&
      (!is.numeric(prediction$data$x) || !is.numeric(prediction$data$y) ||
       length(prediction$data$x) < 2 || length(prediction$data$y) < 2 ||
       any(!is.finite(prediction$data$x)) || any(!is.finite(prediction$data$y)) ||
       diff(range(prediction$data$x)) <= 0 || diff(range(prediction$data$y)) <= 0)) {
    stop("The concentration surface must have finite, non-degenerate x and y coordinates.")
  }
  if (georeferenced) {
    latlon <- xy_to_latlon(prediction$data$x, prediction$data$y, coords$LAT0[1], coords$LON0[1])
    prediction$data$x <- latlon$LONGITUDE
    prediction$data$y <- latlon$LATITUDE
    x <- coords$LONGITUDE
    y <- coords$LATITUDE
  }

  if (!circle_plot) {
    surface_crs <- NA_character_
    if (georeferenced) {
      coord_unit <- csite$All.Data$sample_loc$coord_unit
      if (is.null(coord_unit) || length(coord_unit) == 0 ||
          is.na(coord_unit[1]) || !nzchar(trimws(as.character(coord_unit[1])))) {
        surface_crs <- "EPSG:4326"
      } else {
        coord_unit <- trimws(as.character(coord_unit[1]))
        if (!grepl("^epsg:[0-9]+$", coord_unit, ignore.case = TRUE)) {
          stop("Georeferenced coordinate units must be an EPSG code.")
        }
        surface_crs <- sub("^epsg:", "EPSG:", coord_unit, ignore.case = TRUE)
      }
    }
    surface <- make_raster_surface(prediction$data, crs = surface_crs)
  }
  colour_key <- if (napl_plot) {
    leaflet_napl_colours(csite)
  } else {
    leaflet_concentration_colours(csite, substance, prediction)
  }
  options <- if (georeferenced) {
    leaflet::leafletOptions(zoomControl = TRUE, preferCanvas = TRUE)
  } else {
    leaflet::leafletOptions(
      crs = leaflet::leafletCRS(crsClass = "L.CRS.Simple"),
      minZoom = -100, maxZoom = 100, zoomSnap = 0.1, zoomDelta = 0.1,
      zoomControl = TRUE, preferCanvas = TRUE)
  }
  is_proxy <- !is.null(proxy)
  map <- if (is_proxy) {
    leaflet::invokeMethod(proxy, NULL, "gwsdatSetConcentrationGroup", concentration_group) |>
      leaflet::invokeMethod(NULL, "gwsdatSetMapTitle", map_title) |>
      leaflet::clearGroup("time-dependent") |>
      leaflet::clearGroup(concentration_group) |>
      leaflet::removeControl("concentration-legend") |>
      leaflet::removeControl("plume-summary") |>
      leaflet::removeControl("well-redundancy-note")
  } else {
    leaflet::leaflet(options = options)
  }
  if (georeferenced && !is_proxy) {
    map <- map |>
      leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "Aerial",
                                options = leaflet::providerTileOptions(crossOrigin = TRUE, maxZoom = 22)) |>
      leaflet::addProviderTiles(leaflet::providers$OpenStreetMap.Mapnik, group = "Street map",
                                options = leaflet::providerTileOptions(
                                  crossOrigin = TRUE, maxZoom = 22, maxNativeZoom = 19
                                ))
  }
  if (!is_proxy) {
    # EasyPrint supplies the browser-side image capture and file-saving libraries.
    map <- leaflet.extras2::addEasyprint(
      map, options = leaflet.extras2::easyprintOptions(
        sizeModes = "CurrentSize", exportOnly = TRUE, hidden = TRUE,
        hideControlContainer = FALSE, filename = "GWSDAT_Map"
      )
    )
    map <- map |>
      leaflet::addMapPane("surface", zIndex = 410) |>
      leaflet::addMapPane("gw-contours", zIndex = 413) |>
      leaflet::addMapPane("plume-contours", zIndex = 414) |>
      leaflet::addMapPane("flows", zIndex = 415) |>
      leaflet::addMapPane("wells", zIndex = 420)
  }

  flow_mode <- csite$ui_attr$gw_selected
  flows <- if (UseReducedWellSet) csite$Reduced.Fitted.Data.GW.Flows else csite$GW.Flows
  if (!is.null(csite$GW.Flows) && !is.null(flows)) {
    flows <- flows[which(flows$AggDate == timepoint), , drop = FALSE]
  } else {
    flows <- NULL
  }
  flow_arrows <- list()
  if (!is.null(flows) && !is.null(flow_mode) && flow_mode != "None") {
    if (nrow(flows) > 0) {
      flow_length <- 0.05 * sqrt(diff(prediction$Contour.xlim)^2 + diff(prediction$Contour.ylim)^2)
      magnitude <- if (flow_mode == "Same Length") rep(0.65, nrow(flows)) else flows$R
      if (length(flow_length) != 1L || !is.finite(flow_length) ||
          length(magnitude) != nrow(flows) || any(!is.finite(magnitude)) ||
          length(flows$XCoord) != nrow(flows) || length(flows$YCoord) != nrow(flows) ||
          length(flows$RAD) != nrow(flows) ||
          any(!is.finite(flows$XCoord)) || any(!is.finite(flows$YCoord)) ||
          any(!is.finite(flows$RAD))) {
        stop("Groundwater flow arrows require finite coordinates, directions and lengths.")
      }
      nonzero <- which(magnitude != 0 & flow_length != 0)
      if (length(nonzero) > 0) {
        x0 <- flows$XCoord[nonzero]
        y0 <- flows$YCoord[nonzero]
        x1 <- x0 + flow_length * magnitude[nonzero] * cos(flows$RAD[nonzero])
        y1 <- y0 + flow_length * magnitude[nonzero] * sin(flows$RAD[nonzero])
        if (georeferenced) {
          flow_coords <- xy_to_latlon(c(x0, x1), c(y0, y1), coords$LAT0[1], coords$LON0[1])
          n <- length(nonzero)
          x0 <- flow_coords$LONGITUDE[seq_len(n)]
          y0 <- flow_coords$LATITUDE[seq_len(n)]
          x1 <- flow_coords$LONGITUDE[n + seq_len(n)]
          y1 <- flow_coords$LATITUDE[n + seq_len(n)]
        }
        if (length(x0) != length(nonzero) || length(y0) != length(nonzero) ||
            length(x1) != length(nonzero) || length(y1) != length(nonzero) ||
            any(!is.finite(c(x0, y0, x1, y1)))) {
          stop("Groundwater flow arrow coordinates could not be calculated.")
        }
        flow_arrows <- lapply(seq_along(x0), function(i) {
          list(start = c(y0[i], x0[i]), end = c(y1[i], x1[i]))
        })
      }
    }
  }

  if (isTRUE(csite$ui_attr$spatial_options["Show GW Contour"]) &&
      !is.null(flows) && nrow(flows) > 0) {
    contours <- leaflet_groundwater_contours(flows)
    if (length(contours) > 0) {
      label_x <- label_y <- numeric(length(contours))
      for (i in seq_along(contours)) {
        line <- contours[[i]]
        if (georeferenced) {
          latlon <- xy_to_latlon(line$x, line$y, coords$LAT0[1], coords$LON0[1])
          line$x <- latlon$LONGITUDE
          line$y <- latlon$LATITUDE
        }
        if (length(line$x) < 2 || length(line$x) != length(line$y) ||
            any(!is.finite(line$x)) || any(!is.finite(line$y))) {
          stop("Groundwater contour coordinates could not be calculated.")
        }
        map <- leaflet::addPolylines(
          map, lng = line$x, lat = line$y, color = "black", weight = 1,
          opacity = 1, smoothFactor = 0, group = "time-dependent",
          options = leaflet::pathOptions(pane = "gw-contours", interactive = FALSE)
        )
        middle <- ceiling(length(line$x) / 2)
        label_x[i] <- line$x[middle]
        label_y[i] <- line$y[middle]
      }
      map <- leaflet::addLabelOnlyMarkers(
        map, lng = label_x, lat = label_y,
        label = format(vapply(contours, function(line) line$level, numeric(1)), trim = TRUE),
        labelOptions = leaflet::labelOptions(
          permanent = TRUE, direction = "center", textOnly = TRUE,
          style = list(color = "black", "text-shadow" = "0 0 3px white")
        ),
        options = leaflet::markerOptions(interactive = FALSE, keyboard = FALSE),
        group = "time-dependent"
      )
    }
  }

  if (!is.null(plume_stats)) {
    if (length(plume_contours) > 0) {
      label_x <- label_y <- numeric(length(plume_contours))
      for (i in seq_along(plume_contours)) {
        line <- plume_contours[[i]]
        if (georeferenced) {
          latlon <- xy_to_latlon(line$x, line$y, coords$LAT0[1], coords$LON0[1])
          line$x <- latlon$LONGITUDE
          line$y <- latlon$LATITUDE
        }
        if (length(line$x) < 2 || length(line$x) != length(line$y) ||
            any(!is.finite(line$x)) || any(!is.finite(line$y))) {
          stop("Plume contour coordinates could not be calculated.")
        }
        map <- leaflet::addPolylines(
          map, lng = line$x, lat = line$y, color = "red", weight = 2,
          opacity = 1, smoothFactor = 0, group = "time-dependent",
          options = leaflet::pathOptions(pane = "plume-contours", interactive = FALSE)
        )
        middle <- ceiling(length(line$x) / 2)
        label_x[i] <- line$x[middle]
        label_y[i] <- line$y[middle]
      }
      map <- leaflet::addLabelOnlyMarkers(
        map, lng = label_x, lat = label_y,
        label = format(vapply(plume_contours, function(line) line$level, numeric(1)), trim = TRUE),
        labelOptions = leaflet::labelOptions(
          permanent = TRUE, direction = "center", textOnly = TRUE,
          style = list(color = "red", "text-shadow" = "0 0 3px white")
        ),
        options = leaflet::markerOptions(interactive = FALSE, keyboard = FALSE),
        group = "time-dependent"
      )
    }

    centre_x <- plume_stats$mass_centre_x
    centre_y <- plume_stats$mass_centre_y
    if (!(is.na(centre_x) && is.na(centre_y))) {
      if (georeferenced) {
        latlon <- xy_to_latlon(centre_x, centre_y, coords$LAT0[1], coords$LON0[1])
        centre_x <- latlon$LONGITUDE
        centre_y <- latlon$LATITUDE
      }
      if (length(centre_x) != 1L || length(centre_y) != 1L ||
          !is.finite(centre_x) || !is.finite(centre_y)) {
        stop("Plume mass centre coordinates could not be calculated.")
      }
      map <- leaflet::addLabelOnlyMarkers(
        map, lng = centre_x, lat = centre_y, label = "+",
        labelOptions = leaflet::labelOptions(
          permanent = TRUE, direction = "center", textOnly = TRUE, textsize = "20px",
          style = list(color = "red", "font-weight" = "bold")
        ),
        options = leaflet::markerOptions(interactive = FALSE, keyboard = FALSE),
        group = "time-dependent"
      )
    }
    units <- PlumeUnitHandlingFunc(
      csite$All.Data$sample_loc$coord_unit, csite$ui_attr$conc_unit_selected,
      plume_stats$mass, plume_stats$area
    )
    summary <- paste0(
      "Plume Mass=", signif(units$PlumeMass, 5), units$PlumeMassUnits,
      "; Plume Area=", signif(units$PlumeArea, 5), units$PlumeAreaUnits
    )
    map <- leaflet::addControl(
      map, html = as.character(htmltools::tags$div(summary)),
      position = "bottomleft", layerId = "plume-summary"
    )
  }
  if (UseReducedWellSet) {
    map <- leaflet::addControl(
      map,
      html = as.character(htmltools::tags$div(
        "Note: Well Redundancy Active",
        style = "font-weight:bold;color:blue"
      )),
      position = "topleft", layerId = "well-redundancy-note"
    )
  }

  omitted <- UseReducedWellSet & coords$WellName %in% sample_Omitted_Wells
  valid_wells <- is.finite(x) & is.finite(y)
  show_labels <- isTRUE(csite$ui_attr$spatial_options["Show Well Labels"])
  show_values <- isTRUE(csite$ui_attr$spatial_options["Show Conc. Values"])
  bad_wells <- rep(FALSE, nrow(coords))
  if (circle_plot || show_values || (show_labels && prediction$Do.Image)) {
    fitted <- if (UseReducedWellSet) csite$Reduced.Fitted.Data else csite$Fitted.Data
    observations <- fitted[[substance]]$Cont.Data
    observations <- observations[which(observations$AggDate == timepoint), , drop = FALSE]
  }
  if (show_labels && prediction$Do.Image && !circle_plot) {
    residual <- log(observations$Result.Corr.ND) - log(observations$ModelPred)
    bad_wells <- coords$WellName %in% observations$WellName[which(residual > 1.75)]
  }
  label_colour <- ifelse(bad_wells, "red", ifelse(omitted, "grey", "black"))
  well_labels <- as.character(coords$WellName)
  well_labels[bad_wells] <- paste0("<", well_labels[bad_wells], ">")

  if (napl_plot && nrow(napl_observations) > 0) {
    values <- napl_observations$Result.Corr.ND
    bins <- as.integer(cut(values, breaks = colour_key$levels))
    selected <- which(
      is.finite(values) & is.finite(napl_observations$XCoord) &
        is.finite(napl_observations$YCoord) & !is.na(bins)
    )
    if (length(selected) > 0) {
      sizes <- 1.5 + bins[selected] / 2
      circle_order <- order(sizes, decreasing = TRUE)
      selected <- selected[circle_order]
      sizes <- sizes[circle_order]
      circle_x <- napl_observations$XCoord[selected]
      circle_y <- napl_observations$YCoord[selected]
      if (georeferenced) {
        circle_coords <- xy_to_latlon(circle_x, circle_y, coords$LAT0[1], coords$LON0[1])
        circle_x <- circle_coords$LONGITUDE
        circle_y <- circle_coords$LATITUDE
      }
      if (length(circle_x) != length(selected) || length(circle_y) != length(selected) ||
          any(!is.finite(circle_x)) || any(!is.finite(circle_y))) {
        stop("NAPL circle coordinates could not be calculated.")
      }
      map <- leaflet::addCircleMarkers(
        map, lng = circle_x, lat = circle_y, radius = 2.7 * sizes,
        group = concentration_group, color = "black", weight = 1, opacity = surface_opacity,
        fillColor = colour_key$colours[bins[selected]], fillOpacity = surface_opacity,
        options = leaflet::pathOptions(pane = "surface", interactive = FALSE)
      )
    }
  }

  for (colour in c("black", "grey", "red")) {
    selected <- valid_wells & label_colour == colour
    if (any(selected)) {
      map <- leaflet::addCircleMarkers(
        map, lng = x[selected], lat = y[selected], radius = 2,
        color = ifelse(napl_plot & coords$WellName[selected] %in% napl_wells,
                       "red", ifelse(omitted[selected], "grey", "black")),
        stroke = FALSE, fillOpacity = 1,
        label = if (show_labels) well_labels[selected] else NULL,
        labelOptions = leaflet::labelOptions(
          permanent = TRUE, direction = "bottom", textOnly = TRUE,
          offset = c(0, -3), style = list(color = colour)
        ),
        options = leaflet::pathOptions(pane = "wells"),
        group = "time-dependent"
      )
    }
  }

  samples <- csite$All.Data$Cont.Data
  samples <- samples[which(as.character(samples$Constituent) == substance &
                             samples$AggDate == timepoint), , drop = FALSE]
  sample_wells <- match(samples$WellName, coords$WellName)
  if (anyNA(sample_wells)) {
    stop("Concentration observations contain wells without site coordinates.")
  }
  sample_values <- format_spatial_results(samples$Result, samples$ND, csite$ui_attr$conc_unit_selected)
  samples_by_well <- split(seq_len(nrow(samples)), sample_wells)
  hover_labels <- vapply(seq_len(nrow(coords)), function(i) {
    sample_index <- as.character(i)
    sample_indices <- if (sample_index %in% names(samples_by_well)) {
      samples_by_well[[sample_index]]
    } else {
      integer()
    }
    napl_indices <- if (napl_plot) {
      which(as.character(napl_observations$WellName) == as.character(coords$WellName[i]) &
              is.finite(napl_observations$Result.Corr.ND))
    } else {
      integer()
    }
    details <- if (length(sample_indices) == 0) {
      "No samples at this time point."
    } else {
      paste0("Sampled: ", format(samples$SampleDate[sample_indices], "%d-%b-%Y"),
             "\nConcentration: ", sample_values[sample_indices], " ",
             csite$ui_attr$conc_unit_selected, collapse = "\n")
    }
    napl_details <- if (length(napl_indices) > 0) {
      paste0(
        "\n",
        paste0(
          "NAPL Thickness: ",
          format(napl_observations$Result.Corr.ND[napl_indices], trim = TRUE),
          " ", csite$All.Data$NAPL.Units,
          collapse = "\n"
        )
      )
    } else {
      ""
    }
    paste0("Well: ", coords$WellName[i], "\n", details, napl_details)
  }, character(1))
  if (any(valid_wells)) {
    map <- leaflet::addCircleMarkers(
      map, lng = x[valid_wells], lat = y[valid_wells], radius = 7,
      stroke = FALSE, fillOpacity = 0, label = hover_labels[valid_wells],
      labelOptions = leaflet::labelOptions(
        direction = "right", style = list("white-space" = "pre")
      ),
      options = leaflet::pathOptions(pane = "wells"),
      group = "time-dependent"
    )
  }
  if (show_values && nrow(observations) > 0) {
    well_index <- match(observations$WellName, coords$WellName)
    if (anyNA(well_index)) {
      stop("Concentration observations contain wells without site coordinates.")
    }
    values <- format_spatial_results(observations$Result, observations$ND, csite$ui_attr$conc_unit_selected)
    for (nd in c(FALSE, TRUE)) {
      selected <- which(!is.na(observations$ND) & observations$ND == nd &
                          !is.na(values) & valid_wells[well_index])
      if (length(selected) > 0) {
        map <- leaflet::addLabelOnlyMarkers(
          map, lng = x[well_index[selected]], lat = y[well_index[selected]],
          label = values[selected],
          labelOptions = leaflet::labelOptions(
            permanent = TRUE, direction = "top", textOnly = TRUE,
            offset = c(0, 0), style = list(color = if (nd) "black" else "red")
          ),
          options = leaflet::markerOptions(interactive = FALSE, keyboard = FALSE),
          group = "time-dependent"
        )
      }
    }
  }
  if (concentration_circle_plot && nrow(observations) > 0) {
    concentration <- observations$Result.Corr.ND
    displayed_concentration <- switch(csite$ui_attr$conc_unit_selected,
      "mg/l" = concentration / 1000,
      "ng/l" = concentration * 1000,
      concentration
    )
    size_factor <- if (csite$ui_attr$conc_unit_selected %in% c("mg/l", "ng/l")) 0.5 else 0.8
    selected <- which(is.finite(concentration) & concentration >= 0 &
                        is.finite(observations$XCoord) & is.finite(observations$YCoord))
    if (length(selected) > 0) {
      sizes <- pmax(1.5, size_factor * log(concentration[selected]))
      circle_order <- order(sizes, decreasing = TRUE)
      selected <- selected[circle_order]
      sizes <- sizes[circle_order]
      bins <- as.integer(cut(displayed_concentration[selected], breaks = colour_key$levels))
      fills <- colour_key$colours[bins]
      fills[is.na(fills)] <- "transparent"
      circle_x <- observations$XCoord[selected]
      circle_y <- observations$YCoord[selected]
      if (georeferenced) {
        circle_coords <- xy_to_latlon(circle_x, circle_y, coords$LAT0[1], coords$LON0[1])
        circle_x <- circle_coords$LONGITUDE
        circle_y <- circle_coords$LATITUDE
      }
      if (length(circle_x) != length(selected) || length(circle_y) != length(selected) ||
          any(!is.finite(circle_x)) || any(!is.finite(circle_y))) {
        stop("Concentration circle coordinates could not be calculated.")
      }
      # Match the default 72-dpi spatial image's pch circle size in CSS pixels.
      map <- leaflet::addCircleMarkers(
        map, lng = circle_x, lat = circle_y, radius = 2.7 * sizes,
        group = concentration_group, color = "black", weight = 1, opacity = surface_opacity,
        fillColor = fills, fillOpacity = surface_opacity,
        options = leaflet::pathOptions(pane = "surface", interactive = FALSE)
      )
    }
  }
  image <- bounds <- NULL
  if (georeferenced) {
    if (!circle_plot) {
      map <- leaflet::addRasterImage(
        map, surface, colors = colour_key$palette, group = concentration_group,
        opacity = surface_opacity, options = leaflet::gridOptions(pane = "surface")
      )
    }
    xlim <- c(min(x, na.rm = TRUE) - 0.00015, max(x, na.rm = TRUE) + 0.00015)
    ylim <- c(min(y, na.rm = TRUE) - 0.00012, max(y, na.rm = TRUE) + 0.00012)
  } else {
    if (!circle_plot) {
      surface <- sharpen_leaflet_surface(surface)
      pixels <- as.raw(grDevices::col2rgb(colour_key$palette(raster::values(surface)), alpha = TRUE))
      dim(pixels) <- c(4, ncol(surface), nrow(surface))
      image <- xfun::base64_uri(png::writePNG(pixels), "image/png")
      bounds <- list(
        list(raster::ymin(surface), raster::xmin(surface)),
        list(raster::ymax(surface), raster::xmax(surface))
      )
      if (is_proxy) {
        map <- leaflet::invokeMethod(
          map, NULL, "gwsdatAddPlanarImage", image, bounds, concentration_group, surface_opacity
        )
      }
    }
    xlim <- range(x, prediction$data$x)
    ylim <- range(y, prediction$data$y)
    x_padding <- 0.05 * diff(xlim)
    y_padding <- 0.05 * diff(ylim)
    xlim <- xlim + c(-x_padding, x_padding)
    ylim <- ylim + c(-y_padding, y_padding)
    xticks <- pretty(xlim, n = 5)
    xticks <- xticks[xticks >= xlim[1] & xticks <= xlim[2]]
    yticks <- pretty(ylim, n = 5)
    yticks <- yticks[yticks >= ylim[1] & yticks <= ylim[2]]
    xlabels <- format_leaflet_ticks(xticks)
    ylabels <- format_leaflet_ticks(yticks)
    ytitle_offset <- max(70, 23 + 7 * max(nchar(ylabels), 0))
  }
  axes <- if (!georeferenced) list(
    frame = list(list(ylim[1], xlim[1]), list(ylim[2], xlim[2])),
    xticks = I(xticks), yticks = I(yticks),
    xlabels = I(xlabels), ylabels = I(ylabels), ytitleOffset = ytitle_offset,
    xmid = xlim[1] / 2 + xlim[2] / 2, ymid = ylim[1] / 2 + ylim[2] / 2
  ) else NULL
  if (is_proxy && !georeferenced) {
    map <- leaflet::invokeMethod(map, NULL, "gwsdatUpdateAxes", axes)
  }
  map <- leaflet::addLegend(
    map,
    colors = colour_key$colours, labels = colour_key$labels,
    title = if (napl_plot) colour_key$title else csite$ui_attr$conc_unit_selected,
    opacity = if (circle_plot) 1 else 0.7,
    layerId = "concentration-legend"
  )
  if (is_proxy) {
    map <- leaflet::invokeMethod(map, NULL, "gwsdatSyncLegend")
  }
  if (!is_proxy) {
    map <- map |>
      leaflet::fitBounds(
        xlim[1], ylim[1], xlim[2], ylim[2],
        options = if (georeferenced) list(maxZoom = 18) else
          list(paddingTopLeft = c(ytitle_offset + 40, 30), paddingBottomRight = c(30, 75))
      ) |>
      leaflet::addLayersControl(
        baseGroups = if (georeferenced) c("Aerial", "Street map") else character(),
        overlayGroups = concentration_group,
        options = leaflet::layersControlOptions(collapsed = FALSE)
      )
  }

  if (!is_proxy) {
    map <- htmlwidgets::onRender(map, "
      function(el, x, data) {
        var map = this;
        map.gwsdatConcentrationGroup = data.imageGroup;
        LeafletWidget.methods.gwsdatSetMapTitle = function(title) {
          var container = this.getContainer();
          var label = container.querySelector('.gwsdat-map-title');
          var wrapper = container.querySelector('.gwsdat-map-title-wrapper');
          if (!label) {
            wrapper = document.createElement('div');
            wrapper.className = 'gwsdat-map-title-wrapper';
            wrapper.style.cssText = 'position:absolute;top:10px;left:0;right:0;' +
              'z-index:800;text-align:center;pointer-events:none';
            label = document.createElement('span');
            label.className = 'gwsdat-map-title';
            label.style.cssText = 'display:inline-block;box-sizing:border-box;max-width:60%;' +
              'padding:5px 10px;overflow-wrap:anywhere;' +
              'background:rgba(255,255,255,0.9);border-radius:4px;' +
              'font-weight:bold;font-size:14px;line-height:1.3';
            wrapper.appendChild(label);
            container.appendChild(wrapper);
          }
          label.textContent = title;
          if (data.frame) {
            var xmid = data.frame[0][1] / 2 + data.frame[1][1] / 2;
            var positionTitle = function() {
              var point = map.latLngToContainerPoint([data.frame[1][0], xmid]);
              wrapper.style.top = point.y + 'px';
              wrapper.style.left = point.x + 'px';
              wrapper.style.right = 'auto';
              wrapper.style.transform = 'translate(-50%, -100%)';
            };
            positionTitle();
            if (!map.gwsdatTitlePositionHandler) {
              map.gwsdatTitlePositionHandler = positionTitle;
              map.on('move zoom resize', map.gwsdatTitlePositionHandler);
            }
          }
        };
        LeafletWidget.methods.gwsdatSetMapTitle.call(map, data.title);
        LeafletWidget.methods.gwsdatExportMap = function(format) {
          var map = this;
          function report(message) {
            Shiny.setInputValue('leaflet_export_error', message, {priority: 'event'});
          }
          if (format !== 'png' && format !== 'jpg' && format !== 'pptx') {
            report('Unsupported map image format.');
            return;
          }
          var container = map.getContainer();
          var size = map.getSize();
          if (!size.x || !size.y || !container.isConnected) {
            report('The map is not ready to export.');
            return;
          }
          var images = container.querySelectorAll('img');
          for (var i = 0; i < images.length; i++) {
            if (!images[i].complete || !images[i].naturalWidth) {
              report('Map images are still loading or could not be loaded. Please try again.');
              return;
            }
          }
          if (map.gwsdatExporting) return;
          map.gwsdatExporting = true;
          var options = {
            width: size.x, height: size.y, bgcolor: 'white',
            filter: function(node) {
              return !node.classList || (
                !node.classList.contains('leaflet-control-layers') &&
                !node.classList.contains('leaflet-control-zoom')
              );
            }
          };
          var capture = format === 'jpg' ? domtoimage.toJpeg : domtoimage.toPng;
          Promise.resolve().then(function() {
            return capture(container, options);
          }).then(function(dataUrl) {
            if (format === 'pptx') {
              if (dataUrl.length > 28 * 1024 * 1024) {
                throw new Error('The map image is too large for PowerPoint export.');
              }
              Shiny.setInputValue('leaflet_pptx_image', dataUrl, {priority: 'event'});
              return null;
            }
            return fetch(dataUrl);
          }).then(function(response) {
            if (format === 'pptx') return null;
            if (!response.ok) throw new Error('Could not create the image file.');
            return response.blob();
          }).then(function(blob) {
            if (format !== 'pptx') saveAs(blob, 'GWSDAT_Map.' + format);
          }).catch(function(error) {
            console.error('Map export failed:', error);
            report('Map export failed: ' + (error.message || 'Check that the map images are accessible.'));
            map.gwsdatExporting = false;
          }).then(function() {
            if (format !== 'pptx') map.gwsdatExporting = false;
          });
        };
        LeafletWidget.methods.gwsdatSetConcentrationGroup = function(group) {
          var previous = this.gwsdatConcentrationGroup;
          if (previous === group) return;
          var oldLayer = this.layerManager.getLayerGroup(previous, true);
          var visible = this.hasLayer(oldLayer);
          var newLayer = this.layerManager.getLayerGroup(group, true);
          this.layerManager.clearGroup(previous);
          this.removeLayer(oldLayer);
          if (!visible) this.removeLayer(newLayer);
          else if (!this.hasLayer(newLayer)) this.addLayer(newLayer);
          if (this.currentLayersControl) {
            this.currentLayersControl.removeLayer(oldLayer);
            this.currentLayersControl.addOverlay(newLayer, group);
          }
          this.gwsdatConcentrationGroup = group;
        };
        LeafletWidget.methods.gwsdatAddPlanarImage = function(uri, bounds, group, opacity) {
          var image = L.imageOverlay(uri, bounds, {
            opacity: opacity, pane: 'surface'
          });
          this.layerManager.addLayer(image, 'image', null, group);
        };
        LeafletWidget.methods.gwsdatSetSurfaceOpacity = function(opacity) {
          var group = this.layerManager.getLayerGroup(this.gwsdatConcentrationGroup, false);
          if (group) {
            group.eachLayer(function(layer) {
              if (typeof layer.setOpacity === 'function') {
                layer.setOpacity(opacity);
              } else if (typeof layer.setStyle === 'function') {
                layer.setStyle({opacity: opacity, fillOpacity: opacity});
              }
            });
          }
        };
        LeafletWidget.methods.gwsdatSyncLegend = function() {
          var legend = this.controls.get('concentration-legend');
          var group = this.layerManager.getLayerGroup(this.gwsdatConcentrationGroup, false);
          if (legend && legend.getContainer()) {
            legend.getContainer().style.display = group && this.hasLayer(group) ? '' : 'none';
          }
        };
        LeafletWidget.methods.gwsdatUpdateAxes = function(axes) {
          var map = this;
          if (!map.gwsdatAxes) {
            map.getContainer().style.backgroundColor = 'white';
            map.createPane('axes');
            map.getPane('axes').style.zIndex = 430;
            map.gwsdatAxes = L.layerGroup().addTo(map);
          }
          var axisLayer = map.gwsdatAxes;
          axisLayer.clearLayers();
          L.rectangle(axes.frame, {
            color: '#333', weight: 1, fill: false, interactive: false, pane: 'axes'
          }).addTo(axisLayer);

          function axisLabel(position, text, labelStyle, tickStyle) {
            var container = document.createElement('div');
            container.style.cssText = 'position:relative;font:12px sans-serif;color:#333;pointer-events:none';
            if (tickStyle) {
              var tick = document.createElement('span');
              tick.style.cssText = 'position:absolute;' + tickStyle;
              container.appendChild(tick);
            }
            var label = document.createElement('span');
            label.textContent = text;
            label.style.cssText = 'position:absolute;white-space:nowrap;' + labelStyle;
            container.appendChild(label);
            L.marker(position, {
              interactive: false, keyboard: false,
              icon: L.divIcon({className: '', iconSize: [0, 0], iconAnchor: [0, 0], html: container.outerHTML})
            }).addTo(axisLayer);
          }
          axes.xticks.forEach(function(value, i) {
            axisLabel([axes.frame[0][0], value], axes.xlabels[i],
              'top:7px;left:0;transform:translateX(-50%)',
              'top:0;left:0;height:5px;border-left:1px solid #333');
          });
          axes.yticks.forEach(function(value, i) {
            axisLabel([value, axes.frame[0][1]], axes.ylabels[i],
              'right:8px;top:0;transform:translateY(-50%)',
              'top:0;right:0;width:5px;border-top:1px solid #333');
          });
          axisLabel([axes.frame[0][0], axes.xmid], '',
            'top:27px;left:0;transform:translateX(-50%)');
          axisLabel([axes.ymid, axes.frame[0][1]], '',
            'right:' + axes.ytitleOffset + 'px;top:0;transform:translateY(-50%) rotate(-90deg)');
        };

        el.gwsdatActiveMap = map;
        if (window.Shiny && !window.gwsdatPptxHandlerRegistered) {
          window.gwsdatPptxHandlerRegistered = true;
          Shiny.addCustomMessageHandler('gwsdatLeafletPptxReady', function(message) {
            var target = document.getElementById('LeafletMap');
            if (target && target.gwsdatActiveMap) target.gwsdatActiveMap.gwsdatExporting = false;
            if (message.ready) {
              var download = document.getElementById('download_leaflet_pptx');
              if (download) download.click();
              else Shiny.setInputValue('leaflet_export_error',
                'The PowerPoint download is unavailable.', {priority: 'event'});
            }
          });
        }
        el.gwsdatPendingArrows = null;
        el.gwsdatUpdateFlowArrows = function(arrows) {
          el.gwsdatPendingArrows = arrows;
        };
        if (window.Shiny && !window.gwsdatFlowHandlerRegistered) {
          window.gwsdatFlowHandlerRegistered = true;
          Shiny.addCustomMessageHandler('gwsdatLeafletFlowArrows', function(message) {
            var target = document.getElementById(message.mapId);
            if (target && target.gwsdatUpdateFlowArrows) {
              target.gwsdatUpdateFlowArrows(message.arrows);
            }
          });
        }
        // Leaflet defers layer creation while the widget is hidden.
        map.whenReady(function() {
          setTimeout(function() {
            if (el.gwsdatActiveMap !== map || !el.isConnected) return;
            map.on('overlayadd overlayremove groupadd groupremove', function() {
              LeafletWidget.methods.gwsdatSyncLegend.call(map);
            });
            var imageGroup = map.layerManager.getLayerGroup(data.imageGroup, false);
            var hasImage = false;
            if (imageGroup) imageGroup.eachLayer(function(layer) {
              if (layer instanceof L.ImageOverlay) hasImage = true;
            });
            if (data.image && !hasImage && map.gwsdatConcentrationGroup === data.imageGroup) {
              LeafletWidget.methods.gwsdatAddPlanarImage.call(
                map, data.image, data.bounds, data.imageGroup, data.surfaceOpacity
              );
            }
            LeafletWidget.methods.gwsdatSyncLegend.call(map);
            var flowLayer = L.layerGroup().addTo(map);
            var currentArrows = [];
            function updateHeads() {
              currentArrows.forEach(function(arrow) {
                var start = map.latLngToLayerPoint(arrow.start);
                var end = map.latLngToLayerPoint(arrow.end);
                var dx = end.x - start.x, dy = end.y - start.y;
                var length = Math.sqrt(dx * dx + dy * dy);
                if (!length) {
                  arrow.head.setLatLngs([]);
                  return;
                }
                var ux = dx / length, uy = dy / length;
                var size = Math.min(9.6, length * 0.45);
                var c = Math.sqrt(3) / 2, s = 0.5;
                var left = L.point(end.x - size * (c * ux - s * uy),
                                   end.y - size * (c * uy + s * ux));
                var right = L.point(end.x - size * (c * ux + s * uy),
                                    end.y - size * (c * uy - s * ux));
                arrow.head.setLatLngs([map.layerPointToLatLng(left), arrow.end,
                                       map.layerPointToLatLng(right)]);
              });
            }
            function updateFlowArrows(arrows) {
              flowLayer.clearLayers();
              currentArrows = arrows;
              arrows.forEach(function(arrow) {
                L.polyline([arrow.start, arrow.end], {
                  color: 'blue', weight: 2, opacity: 1, pane: 'flows', interactive: false
                }).addTo(flowLayer);
                arrow.head = L.polyline([], {
                  color: 'blue', weight: 2, opacity: 1, pane: 'flows', interactive: false
                }).addTo(flowLayer);
              });
              updateHeads();
            }
            el.gwsdatUpdateFlowArrows = updateFlowArrows;
            updateFlowArrows(el.gwsdatPendingArrows || data.arrows);
            el.gwsdatPendingArrows = null;
            map.on('zoomend', updateHeads);
            if (data.axes && !map.gwsdatAxes) {
              LeafletWidget.methods.gwsdatUpdateAxes.call(map, data.axes);
            }
          }, 0);
        });
      }
    ", data = list(
      arrows = flow_arrows, title = map_title,
      image = image, bounds = bounds, imageGroup = concentration_group,
      surfaceOpacity = surface_opacity,
      axes = axes,
      frame = if (!georeferenced) list(list(ylim[1], xlim[1]), list(ylim[2], xlim[2])) else NULL,
      xticks = if (!georeferenced) I(xticks) else NULL,
      yticks = if (!georeferenced) I(yticks) else NULL,
      xlabels = if (!georeferenced) I(xlabels) else NULL,
      ylabels = if (!georeferenced) I(ylabels) else NULL,
      ytitleOffset = if (!georeferenced) ytitle_offset else NULL,
      xmid = if (!georeferenced) xlim[1] / 2 + xlim[2] / 2 else NULL,
      ymid = if (!georeferenced) ylim[1] / 2 + ylim[2] / 2 else NULL
    ))
  } else if (!is.null(session)) {
    session$sendCustomMessage("gwsdatLeafletFlowArrows", list(
      mapId = "LeafletMap", arrows = flow_arrows
    ))
  }
  map
}

# create_leaflet_map <- function(csite, substance, timepoint, UseReducedWellSet, sample_Omitted_Wells) {
#   create_leaflet_map_unified(csite, substance, timepoint, UseReducedWellSet,
#                              sample_Omitted_Wells, georeferenced = TRUE)
# }
# 
# create_leaflet_map_cartesian <- function(csite, substance, timepoint, UseReducedWellSet, sample_Omitted_Wells) {
#   create_leaflet_map_unified(csite, substance, timepoint, UseReducedWellSet,
#                              sample_Omitted_Wells, georeferenced = FALSE)
# }
