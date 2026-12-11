fillreadme <- function(htmlfile,pth) {
  # Home/Processing/Preprocessing/Results/0_README.html HTML FILE Results DIRECTORY  
  load(pth$logging)
  modes <- intersect(c("NP_Neg", "NP_Pos", "RP_Neg", "RP_Pos"),
                     list.dirs(pth$preprocessing$results,recursive = FALSE, full.names = FALSE))
  
  peaklists <- list.files(pth$preprocessing$results,pattern="(NP|RP).*\\.txt",recursive=TRUE)
  
  if(length(peaklists)>0) {
    npeaks <- NULL
    for(mode in modes) {
      npeaks <- c(npeaks,sprintf("%d peak groups", logging$xcms[[mode]]$npeaks))
    }
    str <- sprintf("\n<br>In total %d peakgroups were identified.<br>\n",
                   logging$xcms$npeaks)
    replacetag(htmlfile,"PEAKLIST",paste(str, liformat(peaklists,peaklists,listtype="UL",
                                                       description=npeaks),sep=""),
               TRUE)  
  }
  
  str<-filelist2html(pth$preprocessing$results,"results","project",pth$projectname,"0_README.html")
  if (!nzchar(trimws(str))) {
    # the results are in the mode directories
    str <- "The files are listed on the page of each measurement mode (see above)."
  }
  replacetag(htmlfile,"FILELIST",str,TRUE)
  
  # wall-clock hours of a logged process: earliest tstart to latest tend at any
  # level (the summed durations miss steps whose end was not logged)
  wallhours <- function(proc) {
    stamps <- function(x, field) {
      out <- NULL
      if (is.list(x) && !is.data.frame(x)) {
        if (inherits(x[[field]], "POSIXct")) out <- as.numeric(x[[field]])
        for (el in x) out <- c(out, stamps(el, field))
      }
      out
    }
    ts <- stamps(proc, "tstart")
    te <- stamps(proc, "tend")
    if (length(ts) == 0 || length(te) == 0) return(0)
    (max(te) - min(ts)) / 3600
  }

  cumtime = 0
  if("msconvert" %in% names(logging)) {
    replacetag(htmlfile,"MSCONVERT",logprocess(logging$msconvert,pth,
                                               "Raw to <!-- MSFORMAT -->mzML<!-- MSFORMAT --> Conversion"))
    cumtime = cumtime + wallhours(logging$msconvert)
  }

  if("tics" %in% names(logging)) {
    replacetag(htmlfile,"TICS",logmodes(logging,"tics",htmlfile,pth,"Create TIC Plots"),
               replaceempty=FALSE)
    cumtime = cumtime + wallhours(logging$tics)
  }

  # the IS plots are logged under logging$preprocessing$iss
  if("iss" %in% names(logging$preprocessing)) {
    replacetag(htmlfile,"ISS",logmodes(logging$preprocessing,"iss",htmlfile,pth,"Create IS Plots"),
               replaceempty=FALSE)
    cumtime = cumtime + wallhours(logging$preprocessing$iss)
  }
  if("xcms" %in% names(logging)) {

    replacetag(htmlfile,"XCMS",logxcms(logging$xcms,htmlfile,pth))
    cumtime = cumtime + wallhours(logging$xcms)
    if("data" %in% names(logging$xcms)) {
      if("samplelist" %in% names(logging$xcms$data)) {
        samplelist <- logging$xcms$data$samplelist
        str <- "The preprocessing input dataset consists of"
        nremoved <- "no"
        if("removed" %in% names(logging$xcms$data)) {
          nremoved <- nrow(logging$data$removed)
        }
        replacetag(htmlfile,"DATASET",
                   mealist.html(logging$xcms$data$samplelist,
                                startline = str,
                                caption = paste("Table 1: ",logging$project$title,
                                                " LC-MS lipidomics dataset (",
                                                nremoved," samples removed)",sep="")),
                   rmtags=TRUE)
        
      }
    }
  }
  replacetag(htmlfile,"RUNTIME",format(round(cumtime, 1), nsmall = 1),
             replaceempty=FALSE)
  
  # HTML FILES Results/Mode DIRECTORIES
  # this for loop creates a html file for each mode subdirectory in
  # /Processing/PreProcessing/Results
  
  # read all samplelists into one big data frame
  #    samplelist <- readsamplelists(pth,NULL)
  samplelist <- logging$xcms$data$samplelist
  # determine measurement modes
  #  modes <- unique(samplelist$Mode)
  
  headers <- c("Results Index",modeformat(modes,2))
  listtype <- "ul"
  listattr <- "class='nav nav-underline'"
  
  modestr <- liformat(headers,
                      link = c('',paste(modes,"0_README.html",sep='/')),
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'")
  replacetag(htmlfile,"MODES",modestr,replaceempty=FALSE)
  
  for (mode in modes) {
    startreadme(paste("Processing/PreProcessing/Results",mode,sep = "/"),
                setpaths(mode),verbose = TRUE, subs = modes)
  }
  
}
