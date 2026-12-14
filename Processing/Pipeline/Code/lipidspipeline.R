# lipidspipeline.R - runs the automated steps of the ENCORE Lipidomics Pipeline
# Which steps run, and under which operating system: ../Settings/lipidspipeline.tsv
# Windows: open in RStudio and press Source, or run: Rscript lipidspipeline.R
# Linux, WSL or HPC cluster: bash ./lipidspipeline.sh (runs this script in the Apptainer image)

# In RStudio (interactive) work in the directory of this script
  if(interactive()==TRUE) {
    setwd(utils::getSrcDirectory(function(){}))
  }


source("init_lipidspipeline.R")


## STEP: Read lipids template and log information
# stop("this is no error just a stop")
initproject(pth)


## STEP: Format conversion RAW -> mzXML
# run msconvert: convert *.raw to *.mzxml
if(run$msconvert==TRUE) {
  message("START: msconvert")
  msconvert(pth,samplelist,FALSE)
  message("END: msconvert")
  # msconvert(pth,samplelist,TRUE)
}

load(pth$logging)
if(!("instrument" %in% names(logging))) {

  # === Check if mzXML/mzML files already exist ===
  xmlfiles <- list.files(pth$data$processed, recursive = TRUE, full.names = TRUE,
                         pattern = "\\.mzML|mzXML$", ignore.case = TRUE)
  meta_data<-extract_all_metadata(xmlfiles[1])
  
  logging$instrument <- list("model" = meta_data$instrument_info$model,
                             "manufacturer" = meta_data$instrument_info$manufacturer)
  save(logging,file=pth$logging)
}

## STEP: create TICs
# debug just one mode
#modes<-"NP_Neg"

if(run$ticplots==TRUE) {
  message("START: ticplots")
  ticopts <- lipidomics_settings0(filename = "tics.tsv",
                                  filepath = pth$pipeline$settings)
  if(ticopts$forceall) {
    ticopts$forceimg  <- ticopts$forceall
  }
  
  for (mode in modes) {
    
    pth <- setpaths(mode)
    TICs <- get_tics(mode, pth, samplelist, force = ticopts$forceall)
    maketicplots(TICs,pth,mode=mode,ylimits=ticopts$ylimits, force = ticopts$forceimg)
  }
  message("END: ticplots")
}


## STEP: Preprocessing
# finished when every mode has its final xcmsSet; a mode without one runs again
# (the steps already saved for it are loaded, not computed again)
preprocessing_finished <- xcms_finished(pth, modes, verbose = run$xcms)
if(preprocessing_finished==FALSE && run$xcms==TRUE) {
  message("START: preprocessing")
  # run modified xcms for all modes
  for (mode in modes) {
    message("START: ",mode)
    pth <- setpaths(mode)
    
    # create tic plots
    #only creates the plots if they do not exist yet (to recreate: remove them first)
    savedwd <- getwd()
    setwd(pth$preprocessing$code)
    source(paste(pth$preprocessing$code,"xcms_interface.R",sep="/"))
    start_time <- Sys.time()
    # read xcms parameters from file
    xcms_pars <- lipidomics_settings0("xcms.tsv", filepath = pth$preprocessing$settings,
                                      as.list = TRUE, numeric = TRUE)
    if(length(xcms_pars$rtcorr) == 4) {
      names(xcms_pars$rtcorr) <- c('NP_Neg', 'NP_Pos', 'RP_Neg', 'RP_Pos')
    } else {
      stop(
        "Error: The 'rtcorr' parameter must have exactly 4 values (one for each mode: NP_Neg, NP_Pos, RP_Neg, RP_Pos).\n",
        "Retention time correction can be set per mode. For modes that are absent, the corresponding value will be ignored.\n",
        "Please check your 'xcms.tsv' settings file and ensure that 'rtcorr' contains 4 values separated by '|'."
      )
    }
    
    xsetfinal <- runmodifiedxcms(mode,pth,samplelist,xcms_pars, verbose = TRUE)
    setwd(savedwd)
    #    xset <- xsetpeakfinding(mode,pth,samplelist,xcms_pars)
    #    xset2 <- xsetrtcorrection(xset,mode,pth)
    #    xset3 <- xsetpeakgrouping(xset2,mode,pth,xcms_pars)
    #    xsetfinal <- xsetpeakfilling(xset3,mode,pth)
    reporttab <- xsetreporttable(xsetfinal,mode,pth)
    stop_time <- Sys.time()
    modestr <- paste(mode, ': ',
                     format(stop_time, "%b %d %H:%M:%S %Y"),
                     '  Runtime: ',
                     format(difftime(stop_time,start_time,units="mins")),sep="")
    print(modestr)
    if( file.exists(paste(pth$preprocessing$code,"/Rplots.pdf",sep = "" )))
      file.rename(paste(pth$preprocessing$code,
                        "/Rplots.pdf",sep = "" ),paste(pth$preprocessing$mode,"/Rplots.pdf",sep = ""))
    message("END: ",mode)
  }
  message("END: preprocessing")
  
  # modified code interferes with standard xcms 
  # clear everything and restart
  rm(list=ls())
  lapply(paste("package:", names(sessionInfo()$otherPkgs), sep=""), 
         detach, 
         character.only = TRUE, 
         unload = TRUE)
  source("init_lipidspipeline.R")
}


## STEP: create RT correction and IS EIC plots after preprocessing
preprocessing_finished <- xcms_finished(pth, modes)

## STEP: sample lists (xlsx) and internal_standards.tsv from Data/Meta to Annotation for MATLAB
if(preprocessing_finished==TRUE) {
  prepare_annotation(pth, verbose = verbose)
}

if(preprocessing_finished==TRUE) {
  message("START: making plots retention time correction and Internal Standard Extracted Ion Chromatograms after preprocessing")
  
  # second modes loop make plots
  for (mode in modes) {
    pth <- setpaths(mode)
    
    makeretcorplot(mode,pth)
    if(run$eicspreprocessing == TRUE) {    
      eic_pars <- lipidomics_settings0("eics_preprocessing.tsv",
                                       filepath = pth$pipeline$settings)
      
      makeEICplots(pth, mode, processing="preprocessing",
                   outdir="ISs",
                   mz_delta = eic_pars$mz_delta,
                   mz_widen = eic_pars$mz_widen,
                   mz_ppm = eic_pars$mz_ppm,
                   RT_delta = eic_pars$RT_delta,
                   RT_deltacalc = eic_pars$RT_deltacalc,
                   corrected = eic_pars$correctedRT,
                   force = eic_pars$forceall,
                   forceimg = eic_pars$forceimg,
                   filters = eic_pars$filters)
      #makeEICplots(pth, mode, processing="preprocessing",
      #             outdir="ISs")
    }
  }
  # EICsIS <- getEICs(pth,mode="NP_Pos")
  message("END: making plots retention time correction and Internal Standard Extracted Ion Chromatograms after preprocessing")
}


## STEP: create IS EIC plots after annotation
# create annotated ISs eic plots
msdataname <- paste(pth$Annotation,"/MS_data.xlsx",sep="")
annotation_finished <- file.exists(msdataname)
if(annotation_finished) {
  # next steps require this directory to exist
  setdir(pth$Annotation,"Results")
}
if (run$eicsannotation == TRUE && preprocessing_finished == TRUE && annotation_finished == TRUE) {
  for (mode in modes) {
    message(sprintf("START: Making Internal Standard Extracted Ion Chromatograms %s after annotation",mode))
    pth <- setpaths(mode)
    
    eic_pars <- lipidomics_settings0("eics_annotation.tsv", filepath = pth$pipeline$settings)
    makeEICplots(pth, mode, processing="annotation",
                 outdir="ISs",
                 mz_delta = eic_pars$mz_delta,
                 mz_widen = eic_pars$mz_widen,
                 mz_ppm = eic_pars$mz_ppm,
                 RT_delta = eic_pars$RT_delta,
                 RT_deltacalc = eic_pars$RT_deltacalc,
                 corrected = eic_pars$correctedRT,
                 force = eic_pars$forceall,
                 forceimg = eic_pars$forceimg,
                 other = eic_pars$other,
                   filters = eic_pars$filters)
    #      makeISplots(MS_data, raw_data, mode, pth, NULL)
    print(sprintf("Making EICplts for %s finished",mode))
    message(sprintf("END: Making Internal Standard Extracted Ion Chromatograms %s after annotation",mode))
  }
}
if (run$eicsexported == TRUE && preprocessing_finished == TRUE && annotation_finished == TRUE) {

  eic_pars <- lipidomics_settings0("eics_exportedpeaks.tsv",
                                   filepath = pth$pipeline$settings)
  # eic_pars$exported_peaks <- eic_pars$exported_peaks[2]
  for(file in eic_pars$exported_peaks) {
    peakfile <- file.path(pth$Annotation, file)
    outdir <- sub(pattern = "(.*)\\.(.*$)", replacement = "\\1", basename(peakfile))
    if(dir.exists(peakfile)) {
      peakdir <- peakfile
      peakfile <- list.files(peakdir,full.names = TRUE, pattern = "^.*\\.tsv$")
      print(peakfile)
      print(peakdir)
    }
    if(file.exists(peakfile)) {
      makeEICplots(pth, mode = NULL, processing="annotation",
                   outdir=outdir,
                   mz_delta = eic_pars$mz_delta,
                   mz_widen = eic_pars$mz_widen,
                   mz_ppm = eic_pars$mz_ppm,
                   RT_delta = eic_pars$RT_delta,
                   RT_deltacalc = eic_pars$RT_deltacalc,
                   corrected = eic_pars$correctedRT,
                   force = eic_pars$forceall,
                   forceimg = eic_pars$forceimg,
                   filters = eic_pars$filters,
                   exported_peaks = peakfile)
    }
  }
  
}
if(run$statistics == TRUE && statistics_finished(pth) == FALSE) {
  msdatafile <- paste(pth$statistics$data,"MS_data.xlsx",sep = "/")
  # the statistics pipeline reads its own copy of MS_data.xlsx, without the
  # groups it cannot handle (blanks, see statistics.tsv); an existing copy is used as it is
  if(file.exists(msdatafile)==FALSE && annotation_finished == TRUE) {
    stat_pars <- lipidomics_settings0("statistics.tsv", filepath = pth$pipeline$settings)
    msdata_for_statistics(msdataname, msdatafile,
                          readsamplelists(pth, erroronmissing = TRUE),
                          filters = stat_pars$filters)
  } else if(file.exists(msdatafile)==TRUE) {
    message("Statistics uses the existing ", msdatafile)
  }
  if(file.exists(msdatafile)==TRUE) {
    
    message("START: Running Statistics Pipeline")
    
    # statistics pipeline doesn't run without errors from here clear everything (except pth) first
    rmlist <- ls()
    
    startlogging(pth, "statistics")
    #    rmlist <- rmlist[rmlist!="pth"]
    rmlist <- rmlist[!(rmlist %in% c("pth", "logging"))]
    remove(list = rmlist)
    lapply(paste("package:", names(sessionInfo()$otherPkgs), sep=""), 
           detach, 
           character.only = TRUE, 
           unload = TRUE)
    
    
    stats_script <- list.files(pth$statistics$code,
                               pattern="^Current.*\\.R$",full.names = TRUE)
    
    setwd(pth$statistics$code)
    source(stats_script)
    setwd(pth$pipeline$code)
    
    # statistics pipeline leaves a lot in memory clear everything and reinit
    remove(list = ls())
    lapply(paste("package:", names(sessionInfo()$otherPkgs), sep=""), 
           detach, 
           character.only = TRUE, 
           unload = TRUE)
    message("END: Running Statistics Pipeline")
    source("init_lipidspipeline.R")
    stoplogging(pth, "statistics")
  }
}



## STEP: create RT correction and IS EIC plots after preprocessing
preprocessing_finished <- xcms_finished(pth, modes)
## STEP: create Significant lipids EIC plots after statistics
if(preprocessing_finished && statistics_finished(pth) == TRUE) {
  
  if(statistics_finished(pth)) {
    # next steps require this directory to exist
    setdir(pth$Statistics,"Results")
  }
  if(run$eicsstatistics == TRUE) {
    message("START:making Extracted Ion Chromatograms after statistics")
    eic_pars <- lipidomics_settings0("eics_statistics.tsv", filepath = pth$pipeline$settings)
    
    # get the Group comparison directories
    pat <- "(\\d+\\s+Group\\_\\d+\\_)([a-zA-Z0-9_]+\\s+)(vs)(\\s+)(Group\\_\\d+\\_)([a-zA-Z0-9_]+)(\\.*)"
    
    # this also works but more lines of code
    #dirs <- list.dirs(pth$statistics$results,recursive = FALSE, full.names = FALSE)
    #matches <- str_detect(dirs,pat)
    #dirs <- dirs[matches]
    
    dirs <- list.files(pth$statistics$results,recursive = FALSE, full.names = FALSE,
                       pattern = pat)
    
    for (dr in dirs) {
      message(sprintf("Making statistics EICplts for %s",dr))
      if(is.null(eic_pars)) {
        makeEICplots(pth, mode=dr, processing="statistics",outdir="EICs",
                     grouplabels = c(str_split_i(dr," ",2),
                                     str_split_i(dr," ",4)))
      } else {
        print(as.numeric(eic_pars$top))
        makeEICplots(pth, mode=dr, processing="statistics",outdir="EICs",
                     grouplabels = c(str_split_i(dr," ",2),
                                     str_split_i(dr," ",4)),
                     srt = eic_pars$statistic,
                     nlipids = as.numeric(eic_pars$top),
                     mz_delta = eic_pars$mz_delta,
                     mz_widen = eic_pars$mz_widen,
                     mz_ppm = eic_pars$mz_ppm,
                     RT_delta = eic_pars$RT_delta,
                     RT_deltacalc = eic_pars$RT_deltacalc,
                     corrected = eic_pars$correctedRT,
                     force = eic_pars$forceall,
                     forceimg = eic_pars$forceimg,
                     other = eic_pars$other,
                     filters = eic_pars$filters)
        makeEICplots(pth, mode=dr, processing="statistics",outdir="NEICs",
                     grouplabels = c(str_split_i(dr," ",2),
                                     str_split_i(dr," ",4)),
                     srt = eic_pars$statistic,
                     nlipids = eic_pars$top,
                     mz_delta = eic_pars$mz_delta,
                     mz_widen = eic_pars$mz_widen,
                     mz_ppm = eic_pars$mz_ppm,
                     RT_delta = eic_pars$RT_delta,
                     RT_deltacalc = eic_pars$RT_deltacalc,
                     corrected = eic_pars$correctedRT,
                     force = eic_pars$forceall,
                     forceimg = eic_pars$forceimg,normalised=TRUE,
                     other = eic_pars$other,
                     filters = eic_pars$filters)
      }                    
      message(sprintf("Making statistics EICplts for %s finished",dr))
    }
    message("END:making Extracted Ion Chromatograms after statistics")
  }
  
}

## STEP: Create powerpoint summary
#only creates the plots if they do not exist yet (to recreate: remove them first)
if(run$pptx==TRUE) {
  pipeline_running <- TRUE
  message("START: creating/updating powerpoint")
  source(paste(pth$pipeline$code,"makeppt.R",sep = '/'))
  message("END: creating/updating powerpoint")
}

## STEP: Create HTML
if(run$html==TRUE) {
  message("START: creating/updating html")
  source(paste(pth$pipeline$code,"makehtml.R",sep = '/'))
  message("END: creating/updating html")
}


jsonfile <-file(pth$jsonlogging)
load(pth$logging)
# JSON has no time units: write every duration in seconds
durations_in_secs <- function(x) {
  if (inherits(x, "difftime")) return(as.numeric(x, units = "secs"))
  if (is.list(x) && !is.data.frame(x)) x[] <- lapply(x, durations_in_secs)
  x
}
writeLines(rjson::toJSON(durations_in_secs(logging),1), jsonfile)
close(jsonfile)
pipeline_running <- NULL

