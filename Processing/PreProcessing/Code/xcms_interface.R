
#' XCMS preprocessing
#'
#' @param mode measurement mode "NP_Neg", "NP_Pos", "RP_Neg" or "RP_Pos"
#' @param pth A list of paths inside the ENCORE sFSS for quick access
#' @param samplelist list of all measurements in all modes
#' @param xcms_pars list with all xcms parameters read from "xcms.tsv"
#'
#' @return xsetfinal - preprocessing results structure
#' @export
#'
runmodifiedxcms <- function(mode,pth,samplelist,xcms_pars,verbose = TRUE) {
  options(digits = 15)
  options(max.print = 40000)
  
  load(pth$logging)
  if(!("xcms" %in% names(logging))) {
    logging$xcms <- list()
  }
  if(!("duration" %in% names(logging$xcms))) {
    logging$xcms$duration <- 0
  }
  
  # peak finding
  modpath <- paste(pth$preprocessing$code, "modifiedRcode_XCMS318", sep = "/")
  modified_xcms <- paste(modpath, "modified_xcmsfunctions_318.R", sep = "/")
  source(file = modified_xcms)
  
  # Results of a step that are already present are loaded instead of computed again.
  # loadxset() makes the stored data file paths local, so a project can be moved or
  # renamed between runs.
  rawname <- xsetfile(pth, mode, "findpeaks")
  # create raw data
  xset <- loadxset(pth, mode, step = "findpeaks")
  if (is.null(xset)) {

    logging <- startlogging3(pth, "xcms", mode, child = "s1_findpeaks")

    if(!("data" %in% names(logging$xcms))) {
      logging$xcms$data <- logging$data
    }
  # get files for this mode
  samplelist <- samplelist[samplelist$Mode == mode, ]


  # single regex: "LIPIDS3_20260504_2011|LIPIDS3_20260504_2014|..."
pat <- paste(samplelist$File.Name, collapse = "|")

xmlfiles <- list.files(
  file.path(pth$data$processed, mode),
  recursive  = TRUE,
  full.names = TRUE,
  pattern    = pat,
  ignore.case = TRUE
)

# Only mzML/mzXML:
xmlfiles <- xmlfiles[grepl("\\.(mzML|mzXML)$", xmlfiles, ignore.case = TRUE)]

  # === Check if mzXML/mzML files already exist ===
#  xmlfiles <- list.files(file.path(pth$data$processed, mode), recursive = TRUE, full.names = TRUE,
#                         pattern = "\\.(mzML|mzXML)$", ignore.case = TRUE)

                                        # measurement file names without directories or extenxion now they
      #can match samplelist$File.Name
#     basenames <- sub( pattern = "\\.(mzML|mzXML)$", replacement = "", x = basename(xmlfiles))
    
#    pd <- samplelist[samplelist$File.Name %in% basenames, ]
     pd <- samplelist
    pd$sample_name = pd$File.Name
    pd$sample_group <- pd$Comment

    # don't include outliers
    #xmlfiles <- xmlfiles[basenames %in% samplelist$File.Name]
    # check if all match
    # TF <- all(pd$File.Name==basenames)
    #pd
    
    xsetInit <- xcmsSet.modXCMS318(xmlfiles,
                                   BPPARAM = BiocParallel::bpparam(),
                                   method='centWave',
                                   ppm=xcms_pars$ppm,
                                   peakwidth=xcms_pars$peakwidth,
                                   snthresh=xcms_pars$snthresh,
                                   prefilter=xcms_pars$prefilter)
    xset <- deDuper(xsetInit, mz.abs = 0.001, rt.abs = 1)
    xset <- setPhenoDataFromSampleList(xset, samplelist)
    # count number of peaks
    xset@phenoData$npeaks <- 0
    nsamples <- dim(xset@phenoData)[1]
    for(i in 1:nsamples) {
      p <- subset(peaks(xset), peaks(xset)[ ,"sample"] == i)
      xset@phenoData$npeaks[i] <- dim(p)[1]
    }
    # xset@phenoData <- xsetsetpheno(pth,xset,samplelist)
      
    logging <- stoplogging3(pth, "xcms", mode, child = "s1_findpeaks",logging = logging)
    save(xset, file = rawname)
  }
  # Also under windows? 
  source(file=paste(modpath,"functions-utils.R", sep="/")) 
  
  # retention time correction
  corrname <- xsetfile(pth, mode, "retcor")
  # create rt corrected data
  xset2 <- loadxset(pth, mode, step = "retcor")
  if (is.null(xset2)) {
    if(xcms_pars$rtcorr[[mode]] == FALSE) {
      message(modeformat(mode, 0), ": Skipping RT correction (and blank RT interpolation)")
      xset2 <- xset
    } else {
      
      logging <- startlogging3(pth, "xcms", mode, child = "s2_retcor")
      if(xcms_pars$center == -1) { # When possible: use most central QC
          lst <- returnmiddleQC(xset, sorton = xcms_pars$meaorder)
          if(verbose) warning("attempting rt correction on most central QC")
          if(lst$idx <= 0) { # no QCs detected
              if(verbose) warning("no QCs detected")
              xcms_pars$center <- 0 # take sample with most peaks default xcms behaviour
          } else if(lst$iscentral || xcms_pars$noncenterQC) {
              if(verbose) warning("rt correction on QC sample index: ", lst$idx)
              xcms_pars$center <- lst$idx
          } else {
              if(verbose) warning("no central QCs detected")
              xcms_pars$center <- 0 # take sample with most peaks default xcms behaviour
          }
      }
      if(xcms_pars$center == 0) { # take sample with most peaks default xcms behaviour
          if(verbose) warning("rt correction on sample with most peaks")
          xset2 <- retcor(xset, method="obiwarp", plottype=c("deviation"))
      } else {
          if(verbose) warning("rt correction on sample index: ", xcms_pars$center)
          xset2 <- retcor(xset, method="obiwarp", plottype=c("deviation"),
                          center = xcms_pars$center)
      }
      # blank interpolation only together with retention time correction
      if(xcms_pars$interpblank == TRUE) {
          if(verbose) warning("Blank sample RT interpolation")
          xset2 <- rtinterpblanks(xset2, xset, sorton = xcms_pars$meaorder)
      }
      logging <- stoplogging3(pth, "xcms", mode, child = "s2_retcor",logging = logging)
    }

    save(xset2, file = corrname)
  }
  # record whether retention time correction ran for this mode: the RT
  # correction plot and the EIC axis labels depend on it
  load(pth$logging)
  logging$xcms[[mode]]$rtcorr <- !(xcms_pars$rtcorr[[mode]] == FALSE)
  save(logging, file = pth$logging)

  groupedname <- xsetfile(pth, mode, "group")
  # create grouped peaks data
  xset3 <- loadxset(pth, mode, step = "group")
  if (is.null(xset3)) {
    logging <- startlogging3(pth, "xcms", mode, child = "s3_grouppeaks")
    xset3 <- group(xset2,
                   minfrac=xcms_pars$minFraction2,
                   bw=xcms_pars$bandwidth ,
                   mzwid=xcms_pars$binSize)  
    logging <- stoplogging3(pth, "xcms", mode, child = "s3_grouppeaks",logging = logging)
    save(xset3,file = groupedname)
  }
  filledname <- xsetfile(pth, mode, "fill")
  # create filled peaks data
  xsetfinal <- loadxset(pth, mode, step = "fill")
  if (is.null(xsetfinal)) {
    logging <- startlogging3(pth, "xcms", mode, child = "s4_fillpeaks")    
    lst <- safe_fillpeaks(xset3)
    xsetfinal <- lst$xsetfinal
    logging$xcms[[mode]]$s4_fillpeaks$parallel <- lst$log$parallel
    
    logging <- stoplogging3(pth, "xcms", mode, child = "s4_fillpeaks",logging = logging)
    
    save(xsetfinal,file = filledname)
  }
  return(xsetfinal)
}




