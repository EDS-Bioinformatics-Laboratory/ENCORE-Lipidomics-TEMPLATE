

#' Create all tic plots (if they do not exist yet)
#'
#' @param raw_data mass-spectrometry raw data files as 'MSnExp' instance
#' @param mode measurement mode "NP_Neg", "NP_Pos", "RP_Neg" or "RP_Pos"
#' @param pth A list of paths inside the ENCORE sFSS for quick access
#' @param pptx open powerpoint file handle if NOT NULL creates a new slide 
#' with this plot in the corresponding presentation
#'
#' @return nothing
#' @export
#'
maketicplots_msnexp <- function(raw_data,mode,pth,pptx=NULL) {
  load(pth$logging)
  aggregation = "sum"
  print("maketicplots - start")
  ticfile <- paste(pth$preprocessing$mode,"/TICsplot",mode,".png",sep = "")
  if (!file.exists(ticfile)) {
    # Create Overlay TICs Plot
    png(file=ticfile,
        width=29.21, height=12.09, units = "cm", res = 600)
    if(!exists("tics")) {
      tics <- get_tics(raw_data,aggregation)
      # tics <- chromatogram(raw_data, aggregationFun = "sum")
    }
    logging$tics[[mode]]$limits<-draw.ticplot_msnexp(tics,aggregation=aggregation,groups = raw_data$sample_group)
    dev.off()
    print("maketicplots - all tics single plot done")
  }
  if(!is.null(pptx)) {
    mode <- gsub("_Neg", "-", mode)
    mode <- gsub("_Pos", "+", mode)
    
    pptx <- add_slide(pptx, layout="Title and Content", master = "Office Theme")
    pptx <- ph_with(x = pptx, value = paste("Total Ion Current (TIC) Chromatograms", mode, sep=" "),
                    location = ph_location_type(type = "title"))
    pptx <- ph_with(x = pptx, external_img(ticfile),
                    location = ph_location_type(type = "body"), use_loc_size = TRUE)
    return()
  }
  
  pngfiles <- list.files(setdir(pth$preprocessing$mode, "TICs"),
                         full.names=TRUE,pattern="*.png")
  if(length(pngfiles)<1) {
    if(!exists("tics")) {
      tics <- get_tics(raw_data,aggregation)
      # tics <- chromatogram(raw_data, aggregationFun = "sum")
    }
    limits <- logging$tics[[mode]]$limits
    # Create Individual TIC Plots for each sample
    par(fig=c(0,1,0,1), mar=c(5, 4, 1, 1), xpd=TRUE, cex = .5)
    pd <- raw_data@phenoData@data
    for(i in 1:length(tics)) {
      png(file=paste(setdir(pth$preprocessing$mode, "TICs"), "/", pd$File.Name[i],".png",sep = ""),
          width=29.21, height=12.09, units = "cm", res = 200)
      if(1) {
        xcms::plot(tics[[i]],col=1,lwd=1.5,main=paste(pd$Comment[i],pd$Sample.Name[i],pd$File.Name[i]),
                   xlim=limits[1:2],ylim=limits[3:4],xaxs='i',yaxs='i')
      } else {
        plot(tics[[i]],col=1,lwd=1.5,main=paste(pd$Comment[i],pd$Sample.Name[i],pd$File.Name[i]))
      }
      dev.off()
    }
  }
  save(logging,file=pth$logging)
}



#' Draw TICs or Base Peak Chromatograms
#'
#' @param raw_data mass-spectrometry raw data files as 'MSnExp' instance
#' @param aggregation function "sum" creates TICs, "max" creates Base Peak Chromatogram
#' @param title information string with
#'
#' @return tics or Base Peak Chromatogram chromatogram structure
#' @export
#'
draw.ticplot_msnexp <- function(tics, aggregation="sum", groups = NULL, title=F) {
  ttl = ''
  
  #  print("draw.ticplot_msnexp: start make tics")
  # tics <- get_tics(raw_data,aggregation)
  #  print("draw.ticplot_msnexp: end make tics")
  
  if(aggregation=="sum") {
    if(title==T)
      ttl = 'Total Ion Current Chromatogram'
  } else if(aggregation=="max") {
    if(title==T)
      ttl = 'Base Peak Chromatogram'
  } else {
    ttl = ''
  }
  unigroups <- unique(groups)
  ngroups<-length(unigroups)
  
  # name the colors
  group_colors <- palette()
  group_colors <- group_colors[1:ngroups]
  names(group_colors) <- unigroups
  
  print("1")
  
  # setup figure layout
  par(fig=c(0,0.7,0,1), mar=c(5, 4, 1, 1), xpd=TRUE, cex = .8)
  print("2")
  print(groups)
  print("2")
  print(group_colors)
  print("2")
  print(group_colors[groups])
  print("3")
  print(tics)
  
  print("3")
  ## Plot all total ion current chromatograms.
  xcms::plot(tics, main = ttl, col = group_colors[groups])
  #  xcms::plot(tics, main = ttl)
  print("2")
  print("hallo")
  limits <- par("usr")
  
  # mar: bottom, left, top, right
  par(fig=c(0.7,1,0,1), mar=c(0, 0, 1, 1), xpd=TRUE, cex = .8, new=TRUE)
  plot.new()
  legend("topleft",  legend=gsub("_", " ",unigroups), col = group_colors, lty = 1, cex=0.8,bg="transparent",lwd=2)
  
  return(limits)
}

#' create tics or Base Peak Chromatogram chromatogram structure
#'
#' @param raw_data mass-spectrometry raw data files as 'MSnExp' instance
#' @param aggregation function "sum" creates TICs, "max" creates Base Peak Chromatogram
#'
#' @return tics or Base Peak Chromatogram chromatogram structure
#' @export
#'
get_tics_msnexp <- function(raw_data, aggregation = "sum") {
  tryCatch(
    {
      tics <- chromatogram(raw_data, aggregationFun = aggregation,
                           BPPARAM=BiocParallel::bparam())
      return(tics)
    },
    error = function(e) {
      message('WARNING: Could not create TICS in parallel mode. Switching to serial')
      message('This can take considerable time')
      tics <- chromatogram(raw_data, aggregationFun = aggregation,
                           BPPARAM=BiocParallel::SerialParam())
      return(tics)
    }
  )
}


#' Imports mass-spectrometry raw data files as 'MSnExp' instances
#'     https://lgatto.github.io/MSnbase/reference/readMSData.html
#'
#' @param mode measurement mode "NP_Neg", "NP_Pos", "RP_Neg" or "RP_Pos"
#' @param pth A list of paths inside the ENCORE sFSS for quick access
#' @param samplelist list of all measurements in all modes
#' @param force TRUE: recreates 'MSnExp' instance overwrites previous 'MSnExp' instance
#'             FALSE: loads 'MSnExp' instance from file if file exists otherwise recreates
#'
#' @return mass-spectrometry raw data files as 'MSnExp' instance
#' @export
#'
loadrawdata <- function(mode,pth,samplelist,force=FALSE) {
  rawname <- paste(pth$preprocessing$mode,"/","raw_data",mode,".Rdata",sep="")
  
  # Attempt to load raw_data. raw_data is only usable when absolute paths match
  if (file.exists(rawname) && force==FALSE) {
    load(rawname)
    # check whether directories match if TRUE: return raw_data
    #                                   FALSE: create and save raw_data
    # 'MSnExp' 'onDisk' experiment uses absolute paths changing
    # these inside current raw_data didn't work
    if("root" %in% names(raw_data@experimentData@other) &&
       raw_data@experimentData@other$root == pth$root) {
      return(raw_data)
    }
  }
  
  
  # (re) create raw data
  
  # only consider samples for this mode
  samplelist <- samplelist[samplelist$Mode == mode, ]
  
  #print(pth)
  # set directories
  #location of mzML/mzXML files for current mode
  xmlfiles <- list.files(pth$data$processed,recursive=TRUE, full.names=TRUE,
                         pattern="\\.(mzML|mzXML)$", ignore.case = TRUE)

  # measurement file names without directories or extenxion now they can match samplelist$File.Name
  basenames <- sub("\\.(mzML|mzXML)$", "", basename(xmlfiles), ignore.case = TRUE)
  
  pd <- samplelist[samplelist$File.Name %in% basenames, ]
  
  pd$sample_name = pd$File.Name
  pd$sample_group <- pd$Comment
  
  # check if all match
  TF <- all(pd$File.Name==basenames)
  #pd
  raw_data <- readMSData(files = xmlfiles, pdata = new("NAnnotatedDataFrame", pd),
                         mode = "onDisk")
  
  # this would be the preferred way for use on multiple OS's but files are too big  and processing takes too long
  #                         msLevel=1,mode = "inMemory")
  
  # save some extra variables
  raw_data@experimentData@other$root <- pth$root
  raw_data@experimentData@other$os <- Sys.info()['sysname']
  
  # store for future use
  save(raw_data, file = rawname)
  return(raw_data)
}


