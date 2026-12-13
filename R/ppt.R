
existsPPT <- function() {

  return(TRUE)

}


existsPPT_RDCOMClient <- function() {
  
  # CRAN just doesn't like RDCOMClient so I turn it off for now.
  return(FALSE)
  
  
  
  # This would be the way to go, if RDCOMClient would be part of the 
  # official CRAN, but it is not (anymore), thus I can't put RDCOMClient
  # into the Suggests tag of the DESCRIPTIONS file and requireNamespace()
  # throws a warning with devtools::check(). 
  # does_exist <- requireNamespace("RDCOMClient", quietly = TRUE)

  
  tryCatch(
    res <- find.package("RDCOMClient"),
    error = function(e) {
      cat("Info: RDCOMClient package not installed: Saving to Powerpoint is disabled. If on Windows, use install.packages(\"RDCOMClient\") to install it.\n")
      
    }
  )
  
  if (exists("res"))
    return(TRUE)
  else return(FALSE)

  
}


initPPT <- function() {
  
  #my_pres <- read_pptx()
  
  return(read_pptx())
  
}

initPPT_RDCOMClient <- function() {
  
  if (existsPPT()) {
  
  
    
    # tryCatch(
    #   ppt <- RDCOMClient::COMCreate("PowerPoint.Application"),
    #   error = function(e) {
    #     showNotification("Initializing RDCOMClient failed: Package is probably not loaded. Use require(RDCOMClient) before launching the app.", type = "error", duration = 10)    
    #     
    #   }
    # )
    # 
    # # Variable 'ppt' will not exist if an error occurs in the tryCatch() above.
    # if (exists("ppt")) {  
    #   ppt[["Visible"]] <- TRUE
    # 
    #   myPres <- ppt[["Presentations"]]$add()
    #   mySlides <- myPres[["Slides"]]
    # 
    #   return(list(ppt = ppt, pres = myPres, slides = mySlides))
    # }
  }
  
  return(NULL)
  
}

#' @import officer
addPlotPPT <- function(imgfile, ppt_pres, width, height) {
  
  ppt_pres <- officer::add_slide(ppt_pres, layout = "Title and Content", master = "Office Theme")
  ppt_pres <- officer::ph_with(x=ppt_pres,external_img(src = imgfile),location = ph_location_type(type = "body"))
  
  # if(utils::packageVersion("officer")>'0.3.7'){
  #   
  #   ## ph_with_img is defunct and replaced with ph_with
  #   #ppt_pres <- officer::ph_with(x=ppt_pres,external_img(src = imgfile,  width = width / 90 * 0.7, height = height / 90 * 0.7),location = ph_location_left(),use_loc_size = FALSE)
  #   ppt_pres <- officer::ph_with(x=ppt_pres,external_img(src = imgfile),location = ph_location_type(type = "body"))
  #   
  # }else{
  #   
  #   ppt_pres <- officer::ph_with_img(ppt_pres, src = imgfile, height = height / 90 * 0.7, width = width / 90 * 0.7 )
  #   
  # }
  
  return(ppt_pres)

}

writeLeafletMapPPT <- function(image, file) {
  image_file <- tempfile(fileext = ".png")
  on.exit(unlink(image_file), add = TRUE)
  writeBin(image, image_file)
  dimensions <- dim(png::readPNG(image_file, native = TRUE))
  if (length(dimensions) != 2L || any(dimensions <= 0)) {
    stop("The captured map image has invalid dimensions.")
  }

  presentation <- officer::read_pptx()
  slide <- officer::slide_size(presentation)
  scale <- min(slide$width / dimensions[2], slide$height / dimensions[1])
  width <- dimensions[2] * scale
  height <- dimensions[1] * scale
  presentation <- officer::add_slide(presentation, layout = "Blank", master = "Office Theme")
  presentation <- officer::ph_with(
    presentation, officer::external_img(image_file),
    location = officer::ph_location(
      left = (slide$width - width) / 2, top = (slide$height - height) / 2,
      width = width, height = height
    )
  )
  print(presentation, target = file)
}

leafletPPTServer <- function(input, output, session) {
  presentation <- shiny::reactiveVal(NULL)
  output$download_leaflet_pptx <- shiny::downloadHandler(
    filename = function() "GWSDAT_Map.pptx",
    content = function(file) {
      image <- presentation()
      shiny::req(image)
      writeBin(image, file)
    },
    contentType = "application/vnd.openxmlformats-officedocument.presentationml.presentation"
  )
  shiny::outputOptions(output, "download_leaflet_pptx", suspendWhenHidden = FALSE)

  shiny::observeEvent(input$leaflet_pptx_image, {
    result <- tryCatch({
      data <- input$leaflet_pptx_image
      prefix <- "data:image/png;base64,"
      if (!is.character(data) || length(data) != 1L || is.na(data) ||
          !startsWith(data, prefix) || nchar(data, type = "bytes") > 28 * 1024^2) {
        stop("The captured map image is invalid or too large.")
      }
      image <- xfun::base64_decode(substring(data, nchar(prefix) + 1L, nchar(data)))
      file <- tempfile(fileext = ".pptx")
      on.exit(unlink(file), add = TRUE)
      writeLeafletMapPPT(image, file)
      readBin(file, "raw", n = file.info(file)$size)
    }, error = function(e) {
      shiny::showNotification(paste("PowerPoint export failed:", conditionMessage(e)),
                              type = "error", duration = 10)
      NULL
    })
    if (!is.null(result)) presentation(result)
    session$sendCustomMessage("gwsdatLeafletPptxReady", list(ready = !is.null(result)))
  }, ignoreInit = TRUE)
}

addPlotPPT_RDCOMClient <- function(imgfile, ppt_lst, width, height) {
  
  slide <- ppt_lst$pres[["Slides"]]$add(as.integer(max(1, ppt_lst$pres[["Slides"]]$Count() + 1)), 
                                        as.integer(12))
  shapes <- slide$Shapes()
 
  shapes$AddPicture(imgfile, LinkToFile = FALSE, SaveWithDocument = TRUE, 
                    Top = 1, Left = 20, Width = width * 0.7, Height = height * 0.7)
  slide$Select()
  
  return(ppt_lst)
}

