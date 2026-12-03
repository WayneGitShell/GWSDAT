
# make_raster_surface <- function(csite,substance, timepoint, UseReducedWellSet,
#                                 dat = interpConc(csite, substance, timepoint, UseReducedWellSet)$data) {
#   dat1 <- expand.grid(x = dat$x, y = dat$y)
#   dat1$z <- as.numeric(dat$z)
#   
#   r <- raster::raster(raster::extent(dat1[, c("x", "y")]), ncol = 100, nrow = 100)
#   r <- raster::rasterize(dat1[, c("x", "y")], r, dat1$z, fun = mean)
#   #raster::crs(r) <- sp::CRS("EPSG:4269")
#   raster::crs(r) <- "+init=epsg:4326"
#   #crs(r) <- "+init=epsg:4269"
#   r
#}

make_raster_surface <- function(dat ) {
  dat1 <- expand.grid(x = dat$x, y = dat$y)
  dat1$z <- as.numeric(dat$z)
  
  r <- raster::raster(raster::extent(dat1[, c("x", "y")]), ncol = 100, nrow = 100)
  r <- raster::rasterize(dat1[, c("x", "y")], r, dat1$z, fun = mean)
  #raster::crs(r) <- sp::CRS("EPSG:4269")
  raster::crs(r) <- "+init=epsg:4326"
  #crs(r) <- "+init=epsg:4269"
  r
}





create_leaflet_map <- function(csite,substance, timepoint, UseReducedWellSet,sample_Omitted_Wells) {
  
  print("In leaflet Plot")
  x <- csite$All.Data$sample_loc$data$XCoord
  y <- csite$All.Data$sample_loc$data$YCoord
  contour <- csite$ui_attr$contour_selected
  if (contour == "NAPL-Circles") {
    stop("The concentration raster cannot use the NAPL thickness colour key.")
  }
  prediction <- interpConc(csite, substance, timepoint, UseReducedWellSet)

  
  if("LATITUDE" %in% names(csite$All.Data$sample_loc$data)){#Using Lat Lon Coordinates?
    
    
    LatLonCoords<-xy_to_latlon(prediction$data$x,prediction$data$y,csite$All.Data$sample_loc$data$LAT0[1],csite$All.Data$sample_loc$data$LON0[1])
    prediction$data$x<-LatLonCoords$LONGITUDE
    prediction$data$y<-LatLonCoords$LATITUDE
    x <- csite$All.Data$sample_loc$data$LONGITUDE
    y <- csite$All.Data$sample_loc$data$LATITUDE
    
    
  }#Using Lat Lon Coordinates?
  
  
  surface <- make_raster_surface(prediction$data)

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
  labels <- paste(head(levels, -1), tail(levels, -1), sep = " - ")
  if (!scale_to_data) labels[length(labels)] <- paste0("> ", levels[length(levels) - 1])
  
  leaflet::leaflet(
    options = leaflet::leafletOptions(
      zoomControl = TRUE,
      preferCanvas = TRUE
    )
  ) |>
    leaflet::addProviderTiles(
      leaflet::providers$Esri.WorldImagery,
      group = "Aerial"
    ) |>
    leaflet::addProviderTiles(
      leaflet::providers$OpenStreetMap,
      group = "Street map"
    ) |>
    leaflet::addMapPane(
      "surface",
      zIndex = 410
    ) |>
    leaflet::addMapPane(
      "wells",
      zIndex = 420
    ) |>
    leaflet::addRasterImage(
      surface,
      colors = pal,
      group = "Concentration surface",
      opacity = 0.7,
      options = leaflet::gridOptions(pane = "surface")
    ) |>
    leaflet::addLegend(
      colors = colours,
      labels = labels,
      title = csite$ui_attr$conc_unit_selected,
      opacity = 0.7,
      group = "Concentration surface"
    ) |>
    leaflet::fitBounds(
      min(x, na.rm = TRUE) - 0.00015,
      min(y, na.rm = TRUE) - 0.00012,
      max(x, na.rm = TRUE) + 0.00015,
      max(y, na.rm = TRUE) + 0.00012
    ) |>
    leaflet::addLayersControl(
      baseGroups = c("Aerial", "Street map"),
      overlayGroups = "Concentration surface",
      options = leaflet::layersControlOptions(
        collapsed = FALSE
      )
    )
}
