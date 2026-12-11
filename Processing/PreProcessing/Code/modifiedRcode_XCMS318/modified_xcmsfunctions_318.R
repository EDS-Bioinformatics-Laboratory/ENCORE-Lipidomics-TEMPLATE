##### Modified XCMS functions for XCMS v 3.18 (like in modified_xcmsfunctions_BPPARAM.R) ####

# The xcms 3.18 code below defines methods for generics from ProtGenerics (e.g. polarity<-).
# MSnbase attached ProtGenerics up to Bioconductor 3.23; from 3.24 on it has to be attached here.
suppressPackageStartupMessages(library(ProtGenerics))

modifications <- "modifiedRcode_XCMS318"
wd <- getwd()


    try(if(basename(wd)!="Code") {
            print(paste("Working Directory:",wd))
            stop("ERROR modified_xcmsfunctions318_Windows.R: Working Directory should end in 'Code'")
        }
        )

configdir <<- paste(wd,modifications,sep='/')

# source edited XCMS files, in this order. Files are from XCMS version 3.18 (2022)
source(paste(configdir, "/c.R", sep="")) # unmodified. Necessary functions.
source(paste(configdir, "/modified_cwTools_XCMS318.R", sep="")) # modified estimateChromNoise function
#source(paste(configdir, "/modified_methods-xcmsRaw.R", sep="")) # functions taken up into this file 
source(paste(configdir, "/combined_Rscripts_XCMS3.18.R", sep=""))
source(paste(configdir, "/functions-ProcessHistory.R", sep="")) # unmodified
source(paste(configdir, "/methods-ProcessHistory.R", sep="")) # unmodified

#### MPR added functions from cwTools ####
# From https://rdrr.io/bioc/xcms/src/R/cwTools.R#sym-estimateChromNoise
estimateChromNoise <- function(x, trim=0.05, minPts=20) {
  # gz <- which(x > 0)
  gz <- 1:length(x) 
  if (length(gz) < minPts)
    return(mean(x))
  
  mean(x[gz], trim=trim)
}

# MPR: added function that could not be found
.narrow_rt_boundaries <- function(lm, d, thresh = 1) {
  lm_seq <- lm[1]:lm[2]
  above_thresh <- d[lm_seq] >= thresh
  if (any(above_thresh)) {
    ## Expand by one on each side to be consistent with old code.
    above_thresh <- above_thresh | c(above_thresh[-1], FALSE) |
      c(FALSE, above_thresh[-length(above_thresh)])
    lm <- range(lm_seq[above_thresh], na.rm = TRUE)
  }
  lm
}

# modified version of function fillPeaksChromPar
## findPeaks slave function for parallel execution
fillPeaksChromPar.modXCMS318 <- function(arg) {
  
  ## MPR changed:
  # require(xcms) # into
  suppressPackageStartupMessages(require(xcms))
    wd <- getwd()

    try(if(basename(wd)!="Code") {
            print(paste("Working Directory[2]:",wd))
            stop("ERROR modified_xcmsfunctions_318.R: Working Directory should end in 'Code'")
        }
        )

  source(file=paste(wd,"/modifiedRcode_XCMS318/modified_xcmsfunctions_318.R",sep=""))
  
  params <- arg$params
  myID <- arg$id
  cat(arg$file, "\n")
  
  prof <- params$prof
  rtcor <- params$rtcor
  peakrange <- params$peakrange
  expand.mz <- params$expand.mz
  expand.rt <- params$expand.rt
  gvals <- params$gvals$gvals
  
  lcraw <- xcmsRaw(arg$file, profmethod=params$prof$method, profstep = 0)
  
  if (length(params$dataCorrection) > 1) {
    ## Note: dataCorrection (as set in the xcmsSet function) is either
    ## 1 for all or for none.
    if (any(params$dataCorrection == 1))
      lcraw <- stitch(lcraw, AutoLockMass(lcraw))
  }
  
  if (exists("params$polarity") && length(params$polarity) >0) {
    if (length(params$polarity) > 0) {
      ## Retain wanted polarity only
      lcraws <- split(lcraw, lcraw@polarity, DROP=TRUE)
      lcraw <- lcraws[[params$polarity]]
    }
  }
  
  if (length(prof) > 2)
    lcraw@profparam <- prof[seq(3, length(prof))]
  if (length(rtcor) == length(lcraw@scantime) ) {
    lcraw@scantime <- rtcor
  } else {
    warning("(corrected) retention time vector length mismatch for ", basename(arg$file))
  }
  
  
  ## Expanding the peakrange
  incrMz <- (peakrange[, "mzmax"] - peakrange[, "mzmin"]) / 2 * (expand.mz - 1)
  peakrange[, "mzmax"] <- peakrange[, "mzmax"] + incrMz
  peakrange[, "mzmin"] <- peakrange[, "mzmin"] - incrMz
  incrRt <- (peakrange[, "rtmax"] - peakrange[, "rtmin"]) / 2 * (expand.rt - 1)
  peakrange[, "rtmax"] <- peakrange[, "rtmax"] + incrRt
  peakrange[, "rtmin"] <- peakrange[, "rtmin"] - incrRt
  
  naidx <- which(is.na(gvals[,myID]))
  
  library(xcms)
  
    wd <- getwd()
    
    try(if(basename(wd)!="Code") {
            print(paste("Working Directory[5]:",wd))
            stop("ERROR modified_xcmsfunctions_318.R: Working Directory should end in 'Code'")
        }
        )

    source(file=paste(wd,"/modifiedRcode_XCMS318/modified_xcmsfunctions_318.R",sep=""))
 
  
  newpeaks <- getPeaks(lcraw, peakrange[naidx,,drop=FALSE], step = prof$step)
  
  list(myID=myID, newpeaks=cbind(newpeaks, sample=myID))
}

# MPR: changed step from 0.1 to 0.01: NB: function repeated at end of file
.getPeaks_new.modXCMS318 <- function(object, peakrange, step = 0.01) {
  print("nu in .getPeaks_new.modXCMS318")
  ## Here we're avoiding the profFun call.
  if (all(c("mzmin","mzmax","rtmin","rtmax") %in% colnames(peakrange)))
    peakrange <- peakrange[,c("mzmin","mzmax","rtmin","rtmax"),drop=FALSE]
  stime <- object@scantime
  
  pi <- profinfo(object)
  method <- pi$method
  if (missing(step))
    step <- pi$step
  ## MPR modified default step=0.1 to step=0.01
  if (step == 0)
    step <- 0.01
  step <- 0.01
  cat("Modified step: ", step, "\n")
  baselevel <- pi$baselevel
  basespace <- pi$basespace
  vps <- diff(c(object@scanindex, length(object@env$mz)))
  
  cat("method: ", method, "\n")
  cat("step: ", step, "\n")
  ## Create the profile matrix:
  ## MPR added:
print(paste("configdir[1]:",configdir))
  source(file=paste(configdir,"/functions-utils.R", sep="")) # unmodified
  
  pMat <- .createProfileMatrix(mz = object@env$mz, int = object@env$intensity,
                               valsPerSpect = vps,
                               method = method,
                               step = step,
                               baselevel = baselevel,
                               basespace = basespace,
                               returnBreaks = TRUE,
                               baseValue = 0,
                               mzrange. = NULL)
  brks <- pMat$breaks
  pMat <- pMat$profMat  ## rows are masses, cols are retention times/scans.
  bin_size <- diff(brks[1:2])
  bin_half <- bin_size / 2
  ## Calculate the mean mass per bin using the breaks used for the binning.
  ## Note: these define the real mass breaks as they have been used for the
  ## binning. Simply using seq(floor...) as in the original code is wrong
  ## because the mass bins are calculated wrongly. The bin size is != step,
  ## bin size is marginally smaller and, for larger mz the correct mass
  ## bin will be wrongly identified.
  mass <- brks[-length(brks)] + bin_half ## midpoint for the breaks
  mass_range <- range(mass)
  
  ## Prepare the result matrix.
  cnames <- c("mz", "mzmin", "mzmax", "rt", "rtmin", "rtmax", "into", "maxo")
  rmat <- matrix(nrow = nrow(peakrange), ncol = length(cnames))
  colnames(rmat) <- cnames
  
  for (i in order(peakrange[, 1])) {
    imz <- findRange(mass, c(peakrange[i, 1] - bin_half,
                             peakrange[i, 2] + bin_half), TRUE)
    iret <- findRange(stime, peakrange[i, 3:4], TRUE)
    idx_imz <- imz[1]:imz[2]
    idx_iret <- iret[1]:iret[2]
    ## Extract the intensity matrix for the mz-rt range: rows are mz, cols
    ## rt values.
    ymat <- pMat[idx_imz, idx_iret, drop = FALSE]
    ## Define the maximum intensity, is one value per mz.
    ymax <- colMax(ymat)
    iymax <- which.max(ymax)
    
    ## The width in rt.
    pwid <- diff(stime[iret])/diff(iret)
    
    ## Calculate sum across rt. For each mz we get one value.
    rosm <- rowSums(ymat)
    limz <- length(idx_imz)
    if (length(rosm) != limz) { ## that happens for some reason
      warning("weighted.mean  : x and w must have the same length \n")
      rosm <- rep(1, limz)  ## fallback to mean
    }
    ## mean mz:
    rmat[i, 1] <- weighted.mean(mass[idx_imz], rosm) ## mz; its not the
    ## position of the largest intensity!
    if (is.nan(rmat[i,1]) || is.na(rmat[i,1])) ##  R2.11 :  weighted.mean()
      ## results in NA (not NaN) for zero weights
      rmat[i, 1] <- mean(peakrange[i, 1:2])
    
    rmat[i, 2:3] <- peakrange[i, 1:2]            ## mzmin, mzmax
    rmat[i, 4] <- stime[idx_iret][iymax] ## rt
    rmat[i, 5:6] <- peakrange[i, 3:4]            ## rtmin, rtmax
    
    if (peakrange[i, 3] <  stime[1] ||
        peakrange[i, 4] > stime[length(stime)] ||
        is.nan(pwid)) {
      warning("getPeaks: Peak  m/z:", peakrange[i, 1], "-",
              peakrange[i, 2], ",  RT:", peakrange[i, 3], "-",
              peakrange[i, 4], "is out of retention time range for ",
              "this sample (", object@filepath,
              "), using zero intensity value.\n")
      rmat[i, 7:8] <- 0
    } else {
      rmat[i, 7] <- pwid * sum(ymax)  ## into
      rmat[i, 8] <- ymax[iymax]       ## maxo
    }
  }
  invisible(rmat)
}

## This should at some point be replaced by a call that does not need
## parameter lists and getting options from the environment.
findPeaksPar.modXCMS318 <- function(arg) {
  # require(xcms)
  print("nu in modified findPeaksPar XCMS v 318")
  
    suppressPackageStartupMessages(require(xcms))
    
    wd <- getwd()
    

    try(if(basename(wd)!="Code") {
            print(paste("Working Directory[2]:",wd))
            stop("ERROR modified_xcmsfunctions_318.R: Working Directory should end in 'Code'")
        }
        )

    source(file=paste(wd,"/modifiedRcode_XCMS318/modified_xcmsfunctions_318.R",sep=""))
    
  #print("after source")
  
  procDate <- date()
  params <- arg$params
  myID <- arg$id
  #if (is.null(params$method))
  #  params$method <- getOption("BioC")$xcms$findPeaks.method
  method <- "centWave.modXCMS318" # method <- "centWave"  #match.arg(params$method, getOption("BioC")$xcms$findPeaks.methods)
  if (is.na(method))
    stop("unknown method : ", method)
  method <- paste("findPeaks", method, sep=".")
  print(method)
  
  ## What about using the getXcmsRaw call here???
  xRaw <- xcmsRaw(arg$file, profmethod=params$profmethod,
                  profparam=params$profparam, profstep = 0,
                  includeMSn=params$includeMSn, mslevel=params$mslevel,
                  scanrange=params$scanrange)
  if(params$lockMassFreq == TRUE){
    xRaw <- stitch(xRaw, AutoLockMass(xRaw))
  }
  #print("after xRaw")
  ## remove parameters which are not used by method() from the parameter list
  params["method"] <- NULL
  params["id"] <- NULL
  params["profmethod"] <- NULL
  params["profparam"] <- NULL
  params["includeMSn"] <- NULL
  params["lockMassFreq"] <- NULL
  params["mslevel"] <- NULL
  params["scanrange"] <- NULL ## avoid filtering scanrange twice.
  #print("before peaks")
  peaks <- do.call(method, args = c(list(object = xRaw), params))
  #print("after peaks")
  ## Ensure to remove data to avoid memory accumulation.
  scanT <- xRaw@scantime
  rm(xRaw)
  gc()
  peaks <- cbind(peaks, sample = rep.int(myID, nrow(peaks)))
  ## Ensure that last column is named "sample" even if we didn't find
  ## anything (issue #220)
  colnames(peaks)[ncol(peaks)] <- "sample"
  list(scantime = scanT,
       peaks = peaks,
       date = procDate)
}

## functions for xcmsSet objects from functions-xcmsSet.R.
#' @include DataClasses.R do_findChromPeaks-functions.R

## The "new" xcmsSet method using BiocParallel.
xcmsSet.modXCMS318 <- function(files = NULL, snames = NULL, sclass = NULL,
                    phenoData = NULL, profmethod = "bin",
                    profparam = list(), polarity = NULL,
                    lockMassFreq=FALSE, mslevel=NULL, nSlaves=0,
                    progressCallback=NULL, scanrange=NULL,
                    BPPARAM=bpparam(), stopOnError = TRUE, ...) {
  print("nu in xcmsSet.modXCMS318")
  if (nSlaves != 0) {
    message("Use of argument 'nSlaves' is deprecated,",
            " please use 'BPPARAM' instead.")
    options(mc.cores = nSlaves)
  }
  if (!is.logical(stopOnError))
    stop("'stopOnError' has to be a logical.")
  ## Overwriting the stop.on.error in BPPARAM:
  ## bpstopOnError(BPPARAM) <- stopOnError
  orig <- bpstopOnError(BPPARAM)
  on.exit(BPPARAM@.xData$stop.on.error <- orig)
  BPPARAM@.xData$stop.on.error <- stopOnError
  
  object <- new("xcmsSet")
  
  ## initialise progress information
  xcms.options <- getOption("BioC")$xcms
  xcms.methods <- c(paste("group", xcms.options$group.methods,sep="."),
                    paste("findPeaks", xcms.options$findPeaks.methods,sep="."),
                    paste("retcor", xcms.options$retcor.methods,sep="."),
                    paste("fillPeaks", xcms.options$fillPeaks.methods,sep="."))
  eval(parse(text=paste("object@progressInfo <- list(",paste(xcms.methods,"=0",
                                                             sep="",collapse=","),")") ))
  
  if (is.function(progressCallback))
    object@progressCallback <- progressCallback
  
  filepattern <- c("[Cc][Dd][Ff]", "[Nn][Cc]", "([Mm][Zz])?[Xx][Mm][Ll]",
                   "[Mm][Zz][Dd][Aa][Tt][Aa]", "[Mm][Zz][Mm][Ll]")
  filepattern <- paste(paste("\\.", filepattern, "$", sep = ""), collapse = "|")
  if (is.null(files))
    files <- getwd()
  info <- file.info(files)
  if (any(info$isdir)) {
    message("Scanning files in directory ", files[info$isdir], " ... ",
            appendLF = FALSE)
    listed <- list.files(files[info$isdir], pattern = filepattern,
                         recursive = TRUE, full.names = TRUE)
    message("found ", length(listed), " files")
    files <- c(files[!info$isdir], listed)
  }
  ## try making paths absolute
  files_abs <- file.path(getwd(), files)
  exists <- file.exists(files_abs)
  files[exists] <- files_abs[exists]
  if (length(files) == 0 | all(is.na(files)))
    stop("No NetCDF/mzXML/mzML files were found.\n")
  
  if(lockMassFreq==TRUE){
    ## remove the 02 files if there here
    lockMass.files<-grep("02.CDF", files)
    if(length(lockMass.files) > 0){
      files<-files[-lockMass.files]
    }
  }
  filepaths(object) <- files
  
  ## determine experimental design
  fromPaths <- phenoDataFromPaths(files)
  if (is.null(snames)) {
    snames <- rownames(fromPaths)
  } else {
    rownames(fromPaths) <- snames
  }
  pdata <- phenoData
  if (is.null(pdata)) {
    pdata <- sclass
    if (is.null(pdata))
      pdata <- fromPaths
  }else{
    if(class(pdata)=="AnnotatedDataFrame")
      pdata <- as(pdata, "data.frame")
    if(class(pdata)!="data.frame")
      stop("phenoData has to be a data.frame or AnnotatedDataFrame!")
  }
  phenoData(object) <- pdata
  if (is.null(phenoData))
    rownames(phenoData(object)) <- snames
  rtlist <- list(raw = vector("list", length(snames)),
                 corrected = vector("list", length(snames)))
  
  if ("step" %in% names(profparam)) {
    if ("step" %in% names(list(...)) && profparam$step != list(...)$step) {
      stop("different step values defined in profparam and step arguments")
    }
    profstep <- profparam$step
    profparam <- profparam[names(profparam) != "step"]
  } else if ("step" %in% names(list(...))) {
    profstep <- list(...)$step
  } else {
    profstep <- 0.1
  }
  
  if ("method" %in% names(profparam)) {
    if (profparam$method != profmethod) {
      stop("different method values defined in profparam and profmethod arguments")
    }
    profmethod <- profparam$method
    profparam <- profparam[names(profparam) != "method"]
  }
  
  profinfo(object) <- c(list(method = profmethod, step = profstep), profparam)
  # print(profinfo(object)) # params$method = 'centWave'
  object@polarity <- as.character(polarity)
  includeMSn=FALSE
  
  ## implicitely TRUE if selecting MSn
  includeMSn <- !is.null(mslevel) &&  mslevel>1
  
  ## implicitely TRUE if MS1 parent peak picking
  xcmsSetArgs <- as.list(match.call())
  if (!is.null(xcmsSetArgs$method)) {
    if (xcmsSetArgs$method=="MS1") {
      includeMSn=TRUE
    }
  }
  #print("xcmsSetArgs is:")
  #print(xcmsSetArgs) # params$method = "centWave"
  
  params <- list(...)
  params$profmethod <- profmethod
  params$profparam <- profparam
  params$includeMSn <- includeMSn
  params$scanrange <- scanrange
  
  params$mslevel <- mslevel ## Actually, this is
  params$lockMassFreq <- lockMassFreq
  
  #print("params is:")
  #print(params) # params$method = "centWave"
  ft <- cbind(file = files,id = 1:length(files))
  argList <- apply(ft ,1 ,function(x) list(file = x["file"],
                                           id = as.numeric(x["id"]),
                                           params = params))
  ## Use BiocParallel: bplapply along with bptry
  #print("argList is:")
  #print(argList)
  #print("before res")

  # MPR: changed findPeaksPar into findPeaksPar.modXCMS318
  res <- bptry(bplapply(argList, FUN=findPeaksPar.modXCMS318, BPPARAM = BPPARAM))
  #print("after res")

  ## Catch the error.
  if (stopOnError) {
    if (inherits(res, "bperror"))
      stop(res)
  }
  
  ## Processing the results
  ## Feature detection in <file>: xy peaks. -> info
  ## Error identifying features in <>: Error:... -> info + error
  isOK <- bpok(res)
  if (all(!isOK))
    stop("Chromatographic peak detection failed for all files!",
         " The first error was: ", res[[1]])
  if (any(!isOK)) {
    ## Use scantime from a working file one of the failing ones.
    scnt <- res[[which(isOK)[1]]]$scantime
  }
  nres <- length(res)
  peaklist <- vector("list", length = nres)
  proclist <- vector("list", length = nres)
  scntlist <- vector("list", length = nres)
  ## Loop trough the results and gather information.
  for (i in 1:nres) {
    if (isOK[i]) {
      scntlist[[i]] <- res[[i]]$scantime
      pks <- res[[i]]$peaks
      peaklist[[i]] <- pks
      if (is.null(pks))
        warning("No peaks found in sample ", snames[i], ".")
      else if (nrow(pks) == 0)
        warning("No peaks found in sample ", snames[i], ".")
      else if (nrow(pks) == 1)
        warning("Only 1 peak found in sample ", snames[i], ".")
      else if (nrow(pks) < 5)
        warning("Only ", nrow(pks), " found in sample ", snames[i], ".")
      proclist[[i]] <- ProcessHistory(info. = paste0("Peak detection in '",
                                                     basename(files[i]),
                                                     "': ", nrow(pks),
                                                     " peaks identified."),
                                      date. = res[[i]]$date,
                                      type. = .PROCSTEP.PEAK.DETECTION,
                                      fileIndex. = i)
    } else {
      scntlist[[i]] <- scnt
      peaklist[[i]] <- NULL
      proclist[[i]] <- ProcessHistory(info. = paste0("Error identifying",
                                                     " peaks in '",
                                                     basename(files[i]),
                                                     "': ", res[[i]]),
                                      error. = res[[i]],
                                      type. = .PROCSTEP.PEAK.DETECTION,
                                      fileIndex. = i)
      warning("Peak detection failed in '", files[i], "':", res[[i]])
    }
  }
  ## peaklist <- lapply(res, function(x) x$peaks)
  ## rtlist$raw <-  rtlist$corrected <- lapply(res, function(x) x$scantime)
  if(lockMassFreq){
    object@dataCorrection[1:length(files)] <- 1
  }
  
  rtlist$raw <- rtlist$corrected <- scntlist
  peaks(object) <- do.call(rbind, peaklist)
  object@rt <- rtlist
  object@.processHistory <- proclist
  
  mslevel(object) <- as.numeric(mslevel)
  scanrange(object) <- as.numeric(scanrange)
  OK <- .validProcessHistory(object)
  if (!is.logical(OK))
    stop(OK)
  object
}

# from methods-ProcessHistory.R
# MPR: this method looks different than in previous versions of XCMS:
# setMethod("msLevel", "OnDiskMSnExp", function(object) {
#   msl <- featureData(object)$msLevel
#   ## That should not happen!
#   if (is.null(msl))
#     stop("The 'OnDiskMSnExp' does not have msLevel information in the featureData!")
#   names(msl) <- featureNames(object)
#   return(msl)
# })
setMethod("msLevel", "XProcessHistory", function(object) {
  if (.hasSlot(object, "msLevel"))
    return(object@msLevel)
  NA_integer_
})

# from do_findChromPeaks-functions.R
do_findChromPeaks_centWave <- function(mz, int, scantime, valsPerSpect,
                                       ppm = 25,
                                       peakwidth = c(20, 50),
                                       snthresh = 10,
                                       prefilter = c(3, 100),
                                       mzCenterFun = "wMean",
                                       integrate = 1,
                                       mzdiff = -0.001,
                                       fitgauss = FALSE,
                                       noise = 0,
                                       verboseColumns = FALSE,
                                       roiList = list(),
                                       firstBaselineCheck = TRUE,
                                       roiScales = NULL,
                                       sleep = 0,
                                       extendLengthMSW = FALSE) {
  if (getOption("originalCentWave", default = TRUE)) {
    ## message("DEBUG: using original centWave.")
    .centWave_orig(mz = mz, int = int, scantime = scantime,
                   valsPerSpect = valsPerSpect, ppm = ppm, peakwidth = peakwidth,
                   snthresh = snthresh, prefilter = prefilter,
                   mzCenterFun = mzCenterFun, integrate = integrate,
                   mzdiff = mzdiff, fitgauss = fitgauss, noise = noise,
                   verboseColumns = verboseColumns, roiList = roiList,
                   firstBaselineCheck = firstBaselineCheck,
                   roiScales = roiScales, sleep = sleep,
                   extendLengthMSW = extendLengthMSW)
  } else {
    ## message("DEBUG: using modified centWave.")
    .centWave_new(mz = mz, int = int, scantime = scantime,
                  valsPerSpect = valsPerSpect, ppm = ppm, peakwidth = peakwidth,
                  snthresh = snthresh, prefilter = prefilter,
                  mzCenterFun = mzCenterFun, integrate = integrate,
                  mzdiff = mzdiff, fitgauss = fitgauss, noise = noise,
                  verboseColumns = verboseColumns, roiList = roiList,
                  firstBaselineCheck = firstBaselineCheck,
                  roiScales = roiScales, sleep = sleep)
  }
}

## ORIGINAL code from xcms_1.49.7
.centWave_orig <- function(mz, int, scantime, valsPerSpect,
                           ppm = 25, peakwidth = c(20,50), snthresh = 10,
                           prefilter = c(3,100), mzCenterFun = "wMean",
                           integrate = 1, mzdiff = -0.001, fitgauss = FALSE,
                           noise = 0, ## noise.local=TRUE,
                           sleep = 0, verboseColumns = FALSE, roiList = list(),
                           firstBaselineCheck = TRUE, roiScales = NULL,
                           extendLengthMSW = FALSE) {
  print("nu bij .centWave_orig uit modified_xcmsfunctions_318.R")
  ## Input argument checking.
  if (missing(mz) | missing(int) | missing(scantime) | missing(valsPerSpect))
    stop("Arguments 'mz', 'int', 'scantime' and 'valsPerSpect'",
         " are required!")
  if (length(mz) != length(int) | length(valsPerSpect) != length(scantime)
      | length(mz) != sum(valsPerSpect))
    stop("Lengths of 'mz', 'int' and of 'scantime','valsPerSpect'",
         " have to match. Also, 'length(mz)' should be equal to",
         " 'sum(valsPerSpect)'.")
  scanindex <- valueCount2ScanIndex(valsPerSpect) ## Get index vector for C calls
  if (!is.double(mz))
    mz <- as.double(mz)
  if (!is.double(int))
    int <- as.double(int)
  ## Fix the mzCenterFun
  mzCenterFun <- paste("mzCenter",
                       gsub(mzCenterFun, pattern = "mzCenter.",
                            replacement = "", fixed = TRUE), sep=".")
  if (!exists(mzCenterFun, mode="function"))
    stop("Function '", mzCenterFun, "' not defined !")
  
  if (!is.logical(firstBaselineCheck))
    stop("Parameter 'firstBaselineCheck' should be logical!")
  if (length(firstBaselineCheck) != 1)
    stop("Parameter 'firstBaselineCheck' should be a single logical !")
  if (length(roiScales) > 0)
    if (length(roiScales) != length(roiList) | !is.numeric(roiScales))
      stop("If provided, parameter 'roiScales' has to be a numeric with",
           " length equal to the length of 'roiList'!")
  ## if (!is.null(roiScales)) {
  ##     if (!is.numeric(roiScales) | length(roiScales) != length(roiList))
  ##         stop("Parameter 'roiScales' has to be a numeric of length equal to",
  ##              " parameter 'roiList'!")
  ##}
  
  basenames <- c("mz", "mzmin", "mzmax", "rt", "rtmin", "rtmax",
                 "into", "intb", "maxo", "sn")
  verbosenames <- c("egauss", "mu", "sigma", "h", "f", "dppm", "scale",
                    "scpos", "scmin", "scmax", "lmin", "lmax")
  
  ## Peak width: seconds to scales
  scalerange <- round((peakwidth / mean(diff(scantime))) / 2)
  
  if (length(z <- which(scalerange == 0)))
    scalerange <- scalerange[-z]
  if (length(scalerange) < 1) {
    warning("No scales? Please check peak width!")
    if (verboseColumns) {
      nopeaks <- matrix(nrow = 0, ncol = length(basenames) +
                          length(verbosenames))
      colnames(nopeaks) <- c(basenames, verbosenames)
    } else {
      nopeaks <- matrix(nrow = 0, ncol = length(basenames))
      colnames(nopeaks) <- c(basenames)
    }
    return(invisible(nopeaks))
  }
  
  if (length(scalerange) > 1)
    scales <- seq(from = scalerange[1], to = scalerange[2], by = 2)
  else
    scales <- scalerange
  
  minPeakWidth <-  scales[1]
  noiserange <- c(minPeakWidth * 3, max(scales) * 3)
  maxGaussOverlap <- 0.5
  minPtsAboveBaseLine <- max(4, minPeakWidth - 2)
  minCentroids <- minPtsAboveBaseLine
  scRangeTol <-  maxDescOutlier <- floor(minPeakWidth / 2)
  scanrange <- c(1, length(scantime))
  
  ## If no ROIs are supplied then search for them.
  if (length(roiList) == 0) {
    message("Detecting mass traces at ", ppm, " ppm ... ", appendLF = FALSE)
    ## flush.console();
    ## We're including the findmzROI code in this function to reduce
    ## the need to copy objects etc.
    ## We could also sort the data by m/z anyway; wouldn't need that
    ## much time. Once we're using classes from MSnbase we can be
    ## sure that values are correctly sorted.
    withRestarts(
      tryCatch({
        tmp <- capture.output(
          roiList <- .Call("findmzROI",
                           mz, int, scanindex,
                           as.double(c(0.0, 0.0)),
                           as.integer(scanrange),
                           as.integer(length(scantime)),
                           as.double(ppm * 1e-6),
                           as.integer(minCentroids),
                           as.integer(prefilter),
                           as.integer(noise),
                           PACKAGE ='xcms' )
        )
      },
      error = function(e){
        if (grepl("m/z sort assumption violated !", e$message)) {
          invokeRestart("fixSort")
        } else {
          simpleError(e)
        }
      }),
      fixSort = function() {
        ## Force ordering of values within spectrum by mz:
        ##  o split values into a list -> mz per spectrum, intensity per
        ##    spectrum.
        ##  o define the ordering.
        ##  o re-order the mz and intensity and unlist again.
        ## Note: the Rle split is faster than the "conventional" factor split.
        splitF <- Rle(1:length(valsPerSpect), valsPerSpect)
        mzl <- as.list(S4Vectors::split(mz, f = splitF))
        oidx <- lapply(mzl, order)
        mz <<- unlist(mapply(mzl, oidx, FUN = function(y, z) {
          return(y[z])
        }, SIMPLIFY = FALSE, USE.NAMES = FALSE), use.names = FALSE)
        int <<- unlist(mapply(as.list(split(int, f = splitF)), oidx,
                              FUN=function(y, z) {
                                return(y[z])
                              }, SIMPLIFY = FALSE, USE.NAMES = FALSE),
                       use.names = FALSE)
        rm(mzl)
        rm(splitF)
        tmp <- capture.output(
          roiList <<- .Call("findmzROI",
                            mz, int, scanindex,
                            as.double(c(0.0, 0.0)),
                            as.integer(scanrange),
                            as.integer(length(scantime)),
                            as.double(ppm * 1e-6),
                            as.integer(minCentroids),
                            as.integer(prefilter),
                            as.integer(noise),
                            PACKAGE ='xcms' )
        )
      }
    )
    message("OK")
    ## ROI.list <- findmzROI(object,scanrange=scanrange,dev=ppm * 1e-6,minCentroids=minCentroids, prefilter=prefilter, noise=noise)
    if (length(roiList) == 0) {
      warning("No ROIs found! \n")
      if (verboseColumns) {
        nopeaks <- matrix(nrow = 0, ncol = length(basenames) +
                            length(verbosenames))
        colnames(nopeaks) <- c(basenames, verbosenames)
      } else {
        nopeaks <- matrix(nrow = 0, ncol = length(basenames))
        colnames(nopeaks) <- c(basenames)
      }
      return(invisible(nopeaks))
    }
  }
  
  ## Second stage: process the ROIs
  peaklist <- list()
  Nscantime <- length(scantime)
  lf <- length(roiList)
  
  ## cat('\n Detecting chromatographic peaks ... \n % finished: ')
  ## lp <- -1
  message("Detecting chromatographic peaks in ", length(roiList),
          " regions of interest ...", appendLF = FALSE)
  
  for (f in  1:lf) {
    
    ## ## Show progress
    ## perc <- round((f/lf) * 100)
    ## if ((perc %% 10 == 0) && (perc != lp))
    ## {
    ##     cat(perc," ",sep="");
    ##     lp <- perc;
    ## }
    ## flush.console()
    
    feat <- roiList[[f]]
    N <- feat$scmax - feat$scmin + 1
    peaks <- peakinfo <- NULL
    mzrange <- c(feat$mzmin, feat$mzmax)
    sccenter <- feat$scmin[1] + floor(N/2) - 1
    scrange <- c(feat$scmin, feat$scmax)
    ## scrange + noiserange, used for baseline detection and wavelet analysis
    sr <- c(max(scanrange[1], scrange[1] - max(noiserange)),
            min(scanrange[2], scrange[2] + max(noiserange)))
    eic <- .Call("getEIC", mz, int, scanindex, as.double(mzrange),
                 as.integer(sr), as.integer(length(scanindex)),
                 PACKAGE = "xcms")
    ## eic <- rawEIC(object,mzrange=mzrange,scanrange=sr)
    d <- eic$intensity
    td <- sr[1]:sr[2]
    scan.range <- c(sr[1], sr[2])
    ## original mzROI range
    idxs <- which(eic$scan %in% seq(scrange[1], scrange[2]))
    mzROI.EIC <- list(scan=eic$scan[idxs], intensity=eic$intensity[idxs])
    ## mzROI.EIC <- rawEIC(object,mzrange=mzrange,scanrange=scrange)
    omz <- .Call("getWeightedMZ", mz, int, scanindex, as.double(mzrange),
                 as.integer(scrange), as.integer(length(scantime)),
                 PACKAGE = 'xcms')
    ## omz <- rawMZ(object,mzrange=mzrange,scanrange=scrange)
    if (all(omz == 0)) {
      warning("centWave: no peaks found in ROI.")
      next
    }
    od  <- mzROI.EIC$intensity
    otd <- mzROI.EIC$scan
    if (all(od == 0)) {
      warning("centWave: no peaks found in ROI.")
      next
    }
    
    ## scrange + scRangeTol, used for gauss fitting and continuous
    ## data above 1st baseline detection
    ftd <- max(td[1], scrange[1] - scRangeTol) : min(td[length(td)],
                                                     scrange[2] + scRangeTol)
    fd <- d[match(ftd, td)]
    
    ## 1st type of baseline: statistic approach
    if (N >= 10*minPeakWidth) {
      ## in case of very long mass trace use full scan range
      ## for baseline detection
      noised <- .Call("getEIC", mz, int, scanindex, as.double(mzrange),
                      as.integer(scanrange), as.integer(length(scanindex)),
                      PACKAGE="xcms")$intensity
      ## noised <- rawEIC(object,mzrange=mzrange,scanrange=scanrange)$intensity
    } else {
      noised <- d
    }
    ## 90% trimmed mean as first baseline guess
    
    ## MPR: function estimateChromNoise added here
    estimateChromNoise <- function(x, trim=0.05, minPts=20) {
      gz <- 1:length(x) # gz <- which(x > 0)
      if (length(gz) < minPts)
        return(mean(x))
      
      mean(x[gz], trim=trim)
    }
    
    noise <- estimateChromNoise(noised, trim = 0.05,
                                minPts = 3 * minPeakWidth)
    ## any continuous data above 1st baseline ?
    if (firstBaselineCheck &
        !continuousPtsAboveThreshold(fd, threshold = noise,
                                     num = minPtsAboveBaseLine))
      next
    ## 2nd baseline estimate using not-peak-range
    lnoise <- getLocalNoiseEstimate(d, td, ftd, noiserange, Nscantime,
                                    threshold = noise,
                                    num = minPtsAboveBaseLine)
    ## Final baseline & Noise estimate
    baseline <- max(1, min(lnoise[1], noise))
    sdnoise <- max(1, lnoise[2])
    sdthr <-  sdnoise * snthresh
    ## is there any data above S/N * threshold ?
    if (!(any(fd - baseline >= sdthr)))
      next
    wCoefs <- MSW.cwt(d, scales = scales, wavelet = 'mexh',
                      extendLengthMSW = extendLengthMSW)
    if (!(!is.null(dim(wCoefs)) && any(wCoefs- baseline >= sdthr)))
      next
    if (td[length(td)] == Nscantime) ## workaround, localMax fails otherwise
      wCoefs[nrow(wCoefs),] <- wCoefs[nrow(wCoefs) - 1, ] * 0.99
    localMax <- MSW.getLocalMaximumCWT(wCoefs)
    rL <- MSW.getRidge(localMax)
    wpeaks <- sapply(rL,
                     function(x) {
                       w <- min(1:length(x),ncol(wCoefs))
                       any(wCoefs[x,w]- baseline >= sdthr)
                     })
    if (any(wpeaks)) {
      wpeaksidx <- which(wpeaks)
      ## check each peak in ridgeList
      for (p in 1:length(wpeaksidx)) {
        opp <- rL[[wpeaksidx[p]]]
        pp <- unique(opp)
        if (length(pp) >= 1) {
          dv <- td[pp] %in% ftd
          if (any(dv)) { ## peaks in orig. data range
            ## Final S/N check
            if (any(d[pp[dv]]- baseline >= sdthr)) {
              ## if(!is.null(roiScales)) {
              ## allow roiScales to be a numeric of length 0
              if(length(roiScales) > 0) {
                ## use given scale
                best.scale.nr <- which(scales == roiScales[[f]])
                if(best.scale.nr > length(opp))
                  best.scale.nr <- length(opp)
              } else {
                ## try to decide which scale describes the peak best
                inti <- numeric(length(opp))
                irange <- rep(ceiling(scales[1]/2), length(opp))
                for (k in 1:length(opp)) {
                  kpos <- opp[k]
                  r1 <- ifelse(kpos - irange[k] > 1,
                               kpos-irange[k], 1)
                  r2 <- ifelse(kpos + irange[k] < length(d),
                               kpos + irange[k], length(d))
                  inti[k] <- sum(d[r1:r2])
                }
                maxpi <- which.max(inti)
                if (length(maxpi) > 1) {
                  m <- wCoefs[opp[maxpi], maxpi]
                  bestcol <- which(m == max(m),
                                   arr.ind = TRUE)[2]
                  best.scale.nr <- maxpi[bestcol]
                } else  best.scale.nr <- maxpi
              }
              
              best.scale <-  scales[best.scale.nr]
              best.scale.pos <- opp[best.scale.nr]
              
              pprange <- min(pp):max(pp)
              ## maxint <- max(d[pprange])
              lwpos <- max(1,best.scale.pos - best.scale)
              rwpos <- min(best.scale.pos + best.scale, length(td))
              p1 <- match(td[lwpos], otd)[1]
              p2 <- match(td[rwpos], otd)
              p2 <- p2[length(p2)]
              if (is.na(p1)) p1 <- 1
              if (is.na(p2)) p2 <- N
              mz.value <- omz[p1:p2]
              mz.int <- od[p1:p2]
              maxint <- max(mz.int)
              
              ## re-calculate m/z value for peak range
              mzrange <- range(mz.value)
              mzmean <- do.call(mzCenterFun,
                                list(mz = mz.value,
                                     intensity = mz.int))
              
              ## Compute dppm only if needed
              dppm <- NA
              if (verboseColumns) {
                if (length(mz.value) >= (minCentroids + 1)) {
                  dppm <- round(min(running(abs(diff(mz.value)) /
                                              (mzrange[2] *  1e-6),
                                            fun = max,
                                            width = minCentroids)))
                } else {
                  dppm <- round((mzrange[2] - mzrange[1]) /
                                  (mzrange[2] * 1e-6))
                }
              }
              peaks <- rbind(peaks,
                             c(mzmean,mzrange, ## mz
                               NA, NA, NA,     ## rt, rtmin, rtmax,
                               NA,             ## intensity (sum)
                               NA,             ## intensity (-bl)
                               maxint,         ## max intensity
                               round((maxint - baseline) / sdnoise),  ##  S/N Ratio
                               NA,             ## Gaussian RMSE
                               NA,NA,NA,       ## Gaussian Parameters
                               f,              ## ROI Position
                               dppm,           ## max. difference between the [minCentroids] peaks in ppm
                               best.scale,     ## Scale
                               td[best.scale.pos],
                               td[lwpos],
                               td[rwpos],  ## Peak positions guessed from the wavelet's (scan nr)
                               NA, NA))                    ## Peak limits (scan nr)
              peakinfo <- rbind(peakinfo,
                                c(best.scale, best.scale.nr,
                                  best.scale.pos, lwpos, rwpos))
              ## Peak positions guessed from the wavelet's
            }
          }
        }
      }  ##for
    } ## if
    
    ##  postprocessing
    if (!is.null(peaks)) {
      colnames(peaks) <- c(basenames, verbosenames)
      colnames(peakinfo) <- c("scale", "scaleNr", "scpos",
                              "scmin", "scmax")
      for (p in 1:dim(peaks)[1]) {
        ## find minima (peak boundaries), assign rt and intensity values
        if (integrate == 1) {
          lm <- descendMin(wCoefs[, peakinfo[p, "scaleNr"]],
                           istart = peakinfo[p, "scpos"])
          gap <- all(d[lm[1]:lm[2]] == 0) # looks like we got stuck in a gap right in the middle of the peak
          if ((lm[1] == lm[2]) || gap)   # fall-back
            lm <- descendMinTol(
              d, startpos = c(peakinfo[p, "scmin"],
                              peakinfo[p, "scmax"]),
              maxDescOutlier)
        } else {
          lm <- descendMinTol(d, startpos = c(peakinfo[p, "scmin"],
                                              peakinfo[p, "scmax"]),
                              maxDescOutlier)
        }
        ## Narrow peak rt boundaries by removing values below threshold
        ## MPR: this part looks different from before
        lm <- .narrow_rt_boundaries(lm, d)
        lm_seq <- lm[1]:lm[2]
        pd <- d[lm_seq]
        
        peakrange <- td[lm]
        peaks[p, "rtmin"] <- scantime[peakrange[1]]
        peaks[p, "rtmax"] <- scantime[peakrange[2]]
        peaks[p, "maxo"] <- max(pd)
        pwid <- (scantime[peakrange[2]] - scantime[peakrange[1]]) /
          (peakrange[2] - peakrange[1])
        if (is.na(pwid))
          pwid <- 1
        peaks[p, "into"] <- pwid * sum(pd)
        db <- pd - baseline
        peaks[p, "intb"] <- pwid * sum(db[db > 0])
        peaks[p, "lmin"] <- lm[1]
        peaks[p, "lmax"] <- lm[2]
        
        if (fitgauss) {
          ## perform gaussian fits, use wavelets for inital parameters
          # MPR: this part looks different from before
          td_lm <- td[lm_seq]
          md <- max(pd)
          d1 <- pd / md ## normalize data for gaussian error calc.
          pgauss <- fitGauss(td_lm, pd,
                             pgauss = list(mu = peaks[p, "scpos"],
                                           sigma = peaks[p, "scmax"] -
                                             peaks[p, "scmin"],
                                           h = peaks[p, "maxo"]))
          rtime <- peaks[p, "scpos"]
          if (!any(is.na(pgauss)) && all(pgauss > 0)) {
            gtime <- td[match(round(pgauss$mu), td)]
            if (!is.na(gtime)) {
              rtime <- gtime
              peaks[p, "mu"] <- pgauss$mu
              peaks[p, "sigma"] <- pgauss$sigma
              peaks[p, "h"] <- pgauss$h
              peaks[p,"egauss"] <- sqrt(
                (1 / length(td_lm)) *
                  sum(((d1 - gauss(td_lm, pgauss$h / md,
                                   pgauss$mu, pgauss$sigma))^2)))
            }
          }
          peaks[p, "rt"] <- scantime[rtime]
          ## avoid fitting side effects
          if (peaks[p, "rt"] < peaks[p, "rtmin"])
            peaks[p, "rt"] <- scantime[peaks[p, "scpos"]]
        } else
          peaks[p, "rt"] <- scantime[peaks[p, "scpos"]]
      }
      peaks <- joinOverlappingPeaks(td, d, otd, omz, od, scantime,
                                    scan.range, peaks, maxGaussOverlap,
                                    mzCenterFun = mzCenterFun)
    }
    
    ## BEGIN - plotting/sleep
    if ((sleep >0) && (!is.null(peaks))) {
      tdp <- scantime[td]; trange <- range(tdp)
      egauss <- paste(round(peaks[,"egauss"],3),collapse=", ")
      cdppm <- paste(peaks[,"dppm"],collapse=", ")
      csn <- paste(peaks[,"sn"],collapse=", ")
      par(bg = "white")
      l <- layout(matrix(c(1,2,3),nrow=3,ncol=1,byrow=T),heights=c(.5,.75,2));
      par(mar= c(2, 4, 4, 2) + 0.1)
      ## plotRaw(object,mzrange=mzrange,rtrange=trange,log=TRUE,title='')
      ## Do plotRaw manually.
      raw_mat <- .rawMat(mz = mz, int = int, scantime = scantime,
                         valsPerSpect = valsPerSpect, mzrange = mzrange,
                         rtrange = rtrange, log = TRUE)
      if (nrow(raw_mat) > 0) {
        y <- raw_mat[, "intensity"]
        ylim <- range(y)
        y <- y / ylim[2]
        colorlut <- terrain.colors(16)
        col <- colorlut[y * 15 + 1]
        plot(raw_mat[, "time"], raw_mat[, "mz"], pch = 20, cex = .5,
             main = "", xlab = "Seconds", ylab = "m/z", col = col,
             xlim = trange)
      } else {
        plot(c(NA, NA), main = "", xlab = "Seconds", ylab = "m/z",
             xlim = trange, ylim = mzrange)
      }
      ## done
      title(main=paste(f,': ', round(mzrange[1],4),' - ',round(mzrange[2],4),' m/z , dppm=',cdppm,', EGauss=',egauss ,',  S/N =',csn,sep=''))
      par(mar= c(1, 4, 1, 2) + 0.1)
      image(y=scales[1:(dim(wCoefs)[2])],z=wCoefs,col=terrain.colors(256),xaxt='n',ylab='CWT coeff.')
      par(mar= c(4, 4, 1, 2) + 0.1)
      plot(tdp,d,ylab='Intensity',xlab='Scan Time');lines(tdp,d,lty=2)
      lines(scantime[otd],od,lty=2,col='blue') ## original mzbox range
      abline(h=baseline,col='green')
      bwh <- length(sr[1]:sr[2]) - length(baseline)
      if (odd(bwh)) {bwh1 <-  floor(bwh/2); bwh2 <- bwh1+1} else {bwh1<-bwh2<-bwh/2}
      if  (any(!is.na(peaks[,"scpos"])))
      {   ## plot centers and width found through wavelet analysis
        abline(v=scantime[na.omit(peaks[(peaks[,"scpos"] >0),"scpos"])],col='red')
      }
      abline(v=na.omit(c(peaks[,"rtmin"],peaks[,"rtmax"])),col='green',lwd=1)
      if (fitgauss) {
        tdx <- seq(min(td),max(td),length.out=200)
        tdxp <- seq(trange[1],trange[2],length.out=200)
        fitted.peaks <- which(!is.na(peaks[,"mu"]))
        for (p in fitted.peaks)
        {   ## plot gaussian fits
          yg<-gauss(tdx,peaks[p,"h"],peaks[p,"mu"],peaks[p,"sigma"])
          lines(tdxp,yg,col='blue')
        }
      }
      Sys.sleep(sleep)
    }
    ## -- END plotting/sleep
    
    if (!is.null(peaks)) {
      peaklist[[length(peaklist) + 1]] <- peaks
    }
  } ## f
  
  if (length(peaklist) == 0) {
    warning("No peaks found!")
    
    if (verboseColumns) {
      nopeaks <- matrix(nrow = 0, ncol = length(basenames) +
                          length(verbosenames))
      colnames(nopeaks) <- c(basenames, verbosenames)
    } else {
      nopeaks <- matrix(nrow = 0, ncol = length(basenames))
      colnames(nopeaks) <- c(basenames)
    }
    message(" FAIL: none found!")
    return(nopeaks)
  }
  p <- do.call(rbind, peaklist)
  if (!verboseColumns)
    p <- p[, basenames, drop = FALSE]
  
  uorder <- order(p[, "into"], decreasing = TRUE)
  pm <- as.matrix(p[,c("mzmin", "mzmax", "rtmin", "rtmax"), drop = FALSE])
  uindex <- rectUnique(pm, uorder, mzdiff, ydiff = -0.00001) ## allow adjacent peaks
  pr <- p[uindex, , drop = FALSE]
  message(" OK: ", nrow(pr), " found.")
  
  return(pr)
}

# from functions-utils.R
valueCount2ScanIndex <- function(valCount){
  ## Convert into 0 based.
  valCount <- cumsum(valCount)
  return(as.integer(c(0, valCount[-length(valCount)])))
}

# Remove duplicate peaks in xset
deDuper <- function(object, mz.abs = 0.1, rt.abs = 2) # from http://www.metabolomics-forum.com/index.php?topic=452.0
{
  # require("xcms")
  
  mzdiff = 0
  
  peaks.mat <- object@peaks
  mz.min <- peaks.mat[, "mz"] - mz.abs
  mz.max <- peaks.mat[, "mz"] + mz.abs
  rt.min <- peaks.mat[, "rt"] - rt.abs
  rt.max <- peaks.mat[, "rt"] + rt.abs
  
  peaks.mat.out <- NULL
  
  samples <- unique(peaks.mat[,"sample"])
  
  cat("n", "Duplicate peak removal; % complete: ")
  percplus <- -1
  
  for(i in 1:length(samples))
  {
    perc <- round(i / length(samples) * 100)
    if(perc %% 10 == 0 && perc != percplus)
    {
      cat(perc, " ")
    }
    percplus <- perc
    
    peaks.mat.i <- peaks.mat[which(peaks.mat[, "sample"] == i), , drop = FALSE]
    mz.min.i <- mz.min[which(peaks.mat[, "sample"] == i)]
    mz.max.i <- mz.max[which(peaks.mat[, "sample"] == i)]
    rt.min.i <- rt.min[which(peaks.mat[, "sample"] == i)]
    rt.max.i <- rt.max[which(peaks.mat[, "sample"] == i)]
    
    uorder.i <- order(peaks.mat.i[, "into"], decreasing = TRUE)
    uindex.i <- xcms:::rectUnique(cbind(mzmin = mz.min.i, mzmax = mz.max.i, rtmin = rt.min.i, rtmax = rt.max.i), uorder.i, mzdiff)
    peaks.mat.i <- peaks.mat.i[uindex.i, , drop = FALSE]
    peaks.mat.out <- rbind(peaks.mat.out, peaks.mat.i)
  }
  
  cat("n")
  object@peaks <- peaks.mat.out
  return(object)
  
}

# From AllGenerics.R
# setGeneric("findPeaks.centWave", function(object, ...)
#   standardGeneric("findPeaks.centWave"))

# from methods-xcmsRaw.R
# setMethod("findPeaks.centWave", "xcmsRaw", function(object, ppm=25,
#                                                     peakwidth=c(20,50),
#                                                     snthresh=10,
#                                                     prefilter=c(3,100),
#                                                     mzCenterFun="wMean",
#                                                     integrate=1, mzdiff=-0.001,
#                                                     fitgauss=FALSE,
#                                                     scanrange = numeric(),
#                                                     noise=0, ## noise.local=TRUE,
#                                                     sleep=0,
#                                                     verbose.columns=FALSE,
#                                                     ROI.list=list(),
#                                                     firstBaselineCheck=TRUE,
#                                                     roiScales=NULL) {
#   if (!isCentroided(object))
#     warning("It looks like this file is in profile mode. centWave can",
#             " process only centroid mode data !\n")
#   print("nu in findPeaks.centWave in modified_xcmsfunctions_318.R")
#   ## Fix issue #64:
#   ## Sub-set the xcmsRaw based on scanrange
#   if (length(scanrange) < 2) {
#     scanrange <- c(1, length(object@scantime))
#   } else {
#     scanrange <- range(scanrange)
#   }
#   if (min(scanrange) < 1 | max(scanrange) > length(object@scantime)) {
#     scanrange[1] <- max(1, scanrange[1])
#     scanrange[2] <- min(length(object@scantime), scanrange[2])
#     message("Provided scanrange was adjusted to ", scanrange)
#   }
#   object <- object[scanrange[1]:scanrange[2]]
#   
#   vps <- diff(c(object@scanindex, length(object@env$mz)))
#   res <- do_findChromPeaks_centWave(mz = object@env$mz,
#                                     int = object@env$intensity,
#                                     scantime = object@scantime,
#                                     valsPerSpect = vps,
#                                     ppm = ppm, peakwidth = peakwidth,
#                                     snthresh = snthresh,
#                                     prefilter = prefilter,
#                                     mzCenterFun = mzCenterFun,
#                                     integrate = integrate,
#                                     mzdiff = mzdiff, fitgauss = fitgauss,
#                                     noise = noise,
#                                     verboseColumns = verbose.columns,
#                                     roiList = ROI.list,
#                                     firstBaselineCheck = firstBaselineCheck,
#                                     roiScales = roiScales,
#                                     sleep = sleep
#   )
#   invisible(new("xcmsPeaks", res))
# })

# MPR added
setGeneric("findPeaks.centWave.modXCMS318", function(object, ...)
  standardGeneric("findPeaks.centWave.modXCMS318"))

# MPR added
setMethod("findPeaks.centWave.modXCMS318", "xcmsRaw", function(object, ppm=25,
                                                    peakwidth=c(20,50),
                                                    snthresh=10,
                                                    prefilter=c(3,100),
                                                    mzCenterFun="wMean",
                                                    integrate=1, mzdiff=-0.001,
                                                    fitgauss=FALSE,
                                                    scanrange = numeric(),
                                                    noise=0, ## noise.local=TRUE,
                                                    sleep=0,
                                                    verbose.columns=FALSE,
                                                    ROI.list=list(),
                                                    firstBaselineCheck=TRUE,
                                                    roiScales=NULL) {
  if (!isCentroided(object))
    warning("It looks like this file is in profile mode. centWave can",
            " process only centroid mode data !\n")
  print("nu in findPeaks.centWave.modXCMS318 in modified_xcmsfunctions_318.R")
  ## Fix issue #64:
  ## Sub-set the xcmsRaw based on scanrange
  if (length(scanrange) < 2) {
    scanrange <- c(1, length(object@scantime))
  } else {
    scanrange <- range(scanrange)
  }
  if (min(scanrange) < 1 | max(scanrange) > length(object@scantime)) {
    scanrange[1] <- max(1, scanrange[1])
    scanrange[2] <- min(length(object@scantime), scanrange[2])
    message("Provided scanrange was adjusted to ", scanrange)
  }
  object <- object[scanrange[1]:scanrange[2]]

  vps <- diff(c(object@scanindex, length(object@env$mz)))
  res <- do_findChromPeaks_centWave(mz = object@env$mz,
                                    int = object@env$intensity,
                                    scantime = object@scantime,
                                    valsPerSpect = vps,
                                    ppm = ppm, peakwidth = peakwidth,
                                    snthresh = snthresh,
                                    prefilter = prefilter,
                                    mzCenterFun = mzCenterFun,
                                    integrate = integrate,
                                    mzdiff = mzdiff, fitgauss = fitgauss,
                                    noise = noise,
                                    verboseColumns = verbose.columns,
                                    roiList = ROI.list,
                                    firstBaselineCheck = firstBaselineCheck,
                                    roiScales = roiScales,
                                    sleep = sleep
  )
  invisible(new("xcmsPeaks", res))
})

## MPR modified group.density to bins in ppm, not absolute mass
setMethod("group.density", "xcmsSet", function(object, bw = 30, minfrac = 0.5,
                                               minsamp = 1, mzwid = 0.25,
                                               max = 50, sleep = 0) {
  print("nu in modified setMethod group.density")
  ## Using now the do_groupChromPeaks_density function:
  res <- do_groupChromPeaks_density.modXCMS318(peaks(object),
                                    sampleGroups = sampclass(object),
                                    bw = bw,
                                    minFraction = minfrac,
                                    minSamples = minsamp,
                                    binSize = mzwid,
                                    maxFeatures = max,
                                    sleep = sleep)
  groups(object) <- as.matrix(res[, -match("peakidx", colnames(res))])
  groupidx(object) <- res$peakidx
  object
})

# from do_groupChromPeaks-functions.R
do_groupChromPeaks_density.modXCMS318 <- function(peaks, sampleGroups,
                                       bw = 30, minFraction = 0.5, minSamples = 1,
                                       binSize = 0.25, maxFeatures = 50,
                                       sleep = 0) {
  print("nu in modified grouping function do_groupChromPeaks_density.modXCMS318")
  
  if (missing(sampleGroups))
    stop("Parameter 'sampleGroups' is missing! This should be a vector of ",
         "length equal to the number of samples specifying the group ",
         "assignment of the samples.")
  if (missing(peaks))
    stop("Parameter 'peaks' is missing!")
  if (!(is.matrix(peaks) | is.data.frame(peaks)))
    stop("'peaks' has to be a 'matrix' or a 'data.frame'!")
  ## Check that we've got all required columns
  .reqCols <- c("mz", "rt", "sample")
  if (sleep > 0)
    .reqCols <- c(.reqCols, "into")
  if (!all(.reqCols %in% colnames(peaks)))
    stop("Required columns ",
         paste0("'", .reqCols[!.reqCols %in% colnames(peaks)],"'",
                collapse = ", "), " not found in 'peaks' parameter")
  
  sampleGroups <- as.character(sampleGroups)
  sampleGroupNames <- unique(sampleGroups)
  sampleGroupTable <- table(sampleGroups)
  nSampleGroups <- length(sampleGroupTable)
  
  ## Check that sample groups matches with sample column.
  if (max(peaks[, "sample"]) > length(sampleGroups))
    stop("Sample indices in 'peaks' are larger than there are sample",
         " groups specified with 'sampleGroups'!")
  
  peaks <- cbind(peaks[, .reqCols, drop = FALSE],
                 index = seq_len(nrow(peaks)))
  
  ## Order peaks matrix by mz
  peaks <- peaks[order(peaks[, "mz"]), , drop = FALSE]
  rownames(peaks) <- NULL
  rtRange <- range(peaks[, "rt"])
  
  ## Define the mass slices and the index in the peaks matrix with an mz
  ## value >= mass[i].
  
  ## MPR modified mass from equal bin size to bin size as function of mass
  
  # mass <- seq(peaks[1, "mz"], peaks[nrow(peaks), "mz"] + binSize,
  #             by = binSize / 2)
  
  ## Bins of binSize ppm (3 or 4; other values give 3) in steps of half a bin,
  ## from m/z 150.01365097672362 to just above 2000. Gives exactly the values of
  ## the former files massbins_3ppm_halfbinSize.RData and
  ## massbins_4ppm_halfbinSize.RData (same start and the same order of operations).
  halfbin <- if (binSize == 4) 2 else 1.5
  massfrom <- 150.01365097672362
  massto <- 2000
  mass <- numeric(ceiling(log(massto / massfrom) / log1p(halfbin * 1e-6)) + 10)
  mass[1] <- massfrom
  k <- 1L
  while (mass[k] <= massto) {
    mass[k + 1L] <- mass[k] + mass[k] * halfbin / 1e6
    k <- k + 1L
  }
  mass <- mass[seq_len(k)]

  groupmat <- matrix(nrow = 512, ncol = 7 + nSampleGroups)
  groupindex <- vector("list", 512)
  
  # continue original function
  masspos <- findEqualGreaterM(peaks[, "mz"], mass)
  
  densFrom <- rtRange[1] - 3 * bw
  densTo <- rtRange[2] + 3 * bw
  ## Increase the number of sampling points for the density distribution.
  densN <- max(512, 2 * 2^(ceiling(log2(diff(rtRange) / (bw / 2)))))
  endIdx <- 0
  message("Processing ", length(mass) - 1, " mz slices ... ",
          appendLF = FALSE)
  resL <- vector("list", (length(mass) - 2))
  for (i in seq_len(length(mass)-2)) {
    ## That's identifying overlapping mz slices.
    startIdx <- masspos[i]
    endIdx <- masspos[i + 2] - 1
    if (endIdx - startIdx < 0)
      next
    # MPR: this looks different from before
    resL[[i]] <- .group_peaks_density(peaks[startIdx:endIdx, , drop = FALSE],
                                      bw = bw, densFrom = densFrom,
                                      densTo = densTo, densN = densN,
                                      sampleGroups = sampleGroups,
                                      sampleGroupTable = sampleGroupTable,
                                      minFraction = minFraction,
                                      minSamples = minSamples,
                                      maxFeatures = maxFeatures,
                                      sleep = sleep)
  }
  message("OK")
  res <- do.call(rbind, resL)
  
  if (nrow(res)) {
    ## Remove groups that overlap with more "well-behaved" groups
    numsamp <- rowSums(
      as.matrix(res[, (match("npeaks", colnames(res)) +1):(ncol(res) -1),
                    drop = FALSE]))
    uorder <- order(-numsamp, res[, "npeaks"])
    
    uindex <- rectUnique(
      as.matrix(res[, c("mzmin", "mzmax", "rtmin", "rtmax"),
                    drop = FALSE]), uorder)
    res <- res[uindex, , drop = FALSE]
    rownames(res) <- NULL
  }
  res
}

# from methods-xcmsRaw.R modified by MPR. Changed step from 0.1 to 0.01
setMethod("getPeaks", "xcmsRaw", function(object, peakrange, step = 0.01) {
  if (useOriginalCode())
    return(.getPeaks_orig(object, peakrange, step = step))
  else
    return(.getPeaks_new.modXCMS318(object, peakrange, step = step))
})

# from methods-xcmsSet.R
## fillPeaks.chrom
setMethod("fillPeaks.chrom", "xcmsSet", function(object, nSlaves = 0,
                                                 expand.mz = 1,expand.rt = 1,
                                                 BPPARAM = bpparam()) {
  ## development mockup:
  if (FALSE) {
    library(xcms)
    library(faahKO)
    object <- group(faahko)
    gf <- fillPeaks(object)
    pkgEnv = getNamespace("xcms")
    attach(pkgEnv)
  }

  if (!is.null(nSlaves)) {
    if (nSlaves > 0) {
      message("Use of argument 'nSlaves' is deprecated,",
              " please use 'BPPARAM' instead.")
      options(mc.cores = nSlaves)
    }
  }
  peakmat <- peaks(object)
  groupmat <- groups(object)
  if (length(groupmat) == 0)
    stop("No group information found")
  files <- filepaths(object)
  samp <- sampnames(object)
  classlabel <- as.vector(unclass(sampclass(object)))
  prof <- profinfo(object)
  rtcor <- object@rt$corrected

  ## Remove groups that overlap with more "well-behaved" groups
  sampclasscols <- seq(match("npeaks", colnames(groupmat))+1,
                       length.out=length(levels(sampclass(object))))
  numsamp <- rowSums(groupmat[ , sampclasscols, drop=FALSE])
  uorder <- order(-numsamp, groupmat[,"npeaks"])
  uindex <- rectUnique(groupmat[,c("mzmin","mzmax","rtmin","rtmax"),drop=FALSE],
                       uorder)
  groupmat <- groupmat[uindex,]
  groupindex <- groupidx(object)[uindex]
  gvals <- groupval(object)[uindex,]

  ## MPR: aanpassen van gvals in FillPeaks.chrom
  print("Nu start aanpassen van gvals in FillPeaks XCMS318 modifications")
  nr.stdev <- 2
  # First, get rid of double peaks
  for (g in 1:nrow(groupmat)) { # g <- 10998  97949   97607
    selp.s <- groupindex[g][[1]]
    # peakmat[selp.s, ]
    # which are double?
    db <- rle(peakmat[selp.s, "sample"])
    # cbind(db$lengths, db$values)
    samp.db <- db$value[db$lengths > 1]
    med.rtmin <- median(peakmat[selp.s, "rtmin"])
    sd.rtmin <- sd(peakmat[selp.s, "rtmin"])
    med.rtmax <- median(peakmat[selp.s, "rtmax"])
    sd.rtmax <- sd(peakmat[selp.s, "rtmax"])
    seldb.2rm <- c();
    #if (g == 10998) { print(g) ;print(samp.db);print(groupindex[g][[1]])}
    if (length(samp.db) > 0) {
      for (s in length(samp.db):1) {
        seldb <- selp.s[which(peakmat[selp.s, "sample"] == samp.db[s])]
        # peakmat[seldb, ]
        seldev <- which(peakmat[seldb, "rtmin"] < (med.rtmin - nr.stdev*sd.rtmin) |
                          peakmat[seldb, "rtmin"] > (med.rtmin + nr.stdev*sd.rtmin) |
                          peakmat[seldb, "rtmax"] > (med.rtmax + nr.stdev*sd.rtmax) |
                          peakmat[seldb, "rtmax"] < (med.rtmax - nr.stdev*sd.rtmax))
        if (length(seldev) > 0) {
          grpindx <- groupindex[g][[1]]
          remindx <- which(grpindx == seldb[seldev[1]])
          grpindx <- groupindex[g][[1]][-remindx]
          groupindex[g][[1]] <- grpindx
        }

      }

      seldb.2rm <- c(seldb.2rm, seldb[seldev] )
    }
  }

  # then check which peaks need to be filled
  pks.to.remove <- grps.to.modify <- c()
  gvals.save <- gvals
  for (g in 1:nrow(groupmat)) {  # g <-  10998
    selp.s <- groupindex[g][[1]]
    # peakmat[selp.s, ]
    med.rtmin <- median(peakmat[selp.s, "rtmin"])
    sd.rtmin <- max(sd(peakmat[selp.s, "rtmin"]), nr.stdev)
    med.rtmax <- median(peakmat[selp.s, "rtmax"])
    sd.rtmax <- max(sd(peakmat[selp.s, "rtmax"]), nr.stdev)
    seldev <- which(peakmat[selp.s, "rtmin"] < (med.rtmin - nr.stdev*sd.rtmin) |
                      peakmat[selp.s, "rtmin"] > (med.rtmin + nr.stdev*sd.rtmin) |
                      peakmat[selp.s, "rtmax"] > (med.rtmax + nr.stdev*sd.rtmax) |
                      peakmat[selp.s, "rtmax"] < (med.rtmax - nr.stdev*sd.rtmax))
    # peakmat[selp.s[seldev], ]

    if (length(seldev) > 0) {
      grps.to.modify <- c(grps.to.modify, g)
      # find out which samples
      seldev.samples <- peakmat[selp.s[seldev], "sample"]
      #print(g)
      gvals[g, seldev.samples] <- NA
      pks.to.remove <- c(pks.to.remove, selp.s[seldev])
    }
  }
  peakmat.mod <- peakmat[-pks.to.remove, ]
  print("Nu klaar aanpassen  gvals in FillPeaks XCMS318 modifications")

  ## continue original code

  peakrange <- matrix(nrow = nrow(gvals), ncol = 4)
  colnames(peakrange) <- c("mzmin","mzmax","rtmin","rtmax")

  mzmin <- peakmat[gvals,"mzmin"]
  dim(mzmin) <- c(nrow(gvals), ncol(gvals))
  peakrange[,"mzmin"] <- apply(mzmin, 1, median, na.rm = TRUE)
  mzmax <- peakmat[gvals,"mzmax"]
  dim(mzmax) <- c(nrow(gvals), ncol(gvals))
  peakrange[,"mzmax"] <- apply(mzmax, 1, median, na.rm = TRUE)
  retmin <- peakmat[gvals,"rtmin"]
  dim(retmin) <- c(nrow(gvals), ncol(gvals))
  peakrange[,"rtmin"] <- apply(retmin, 1, median, na.rm = TRUE)
  retmax <- peakmat[gvals,"rtmax"]
  dim(retmax) <- c(nrow(gvals), ncol(gvals))
  peakrange[,"rtmax"] <- apply(retmax, 1, median, na.rm = TRUE)

  lastpeak <- nrow(peakmat)
  lastpeakOrig <- lastpeak

  ##    peakmat <- rbind(peakmat, matrix(nrow = sum(is.na(gvals)), ncol = ncol(peakmat)))

  cnames <- colnames(object@peaks)

  ## Making gvals environment so that when it is repeated for each file it only uses the memory one time
  gvals_env <- new.env(parent=baseenv())
  assign("gvals", gvals, envir = gvals_env)

  ft <- cbind(file=files,id=1:length(files))
  argList <- apply(ft,1,function(x) {
    ## Add only those samples which actually have NA in them
    if (!any(is.na(gvals[,as.numeric(x["id"])]))) {
      ## nothing to do.
      list()
    } else {
      list(file=x["file"],id=as.numeric(x["id"]),
           params=list(method="chrom",
                       gvals=gvals_env,
                       prof=prof,
                       dataCorrection=object@dataCorrection,
                       polarity=object@polarity,
                       rtcor=object@rt$corrected[[as.numeric(x["id"])]],
                       peakrange=peakrange,
                       expand.mz=expand.mz,
                       expand.rt=expand.rt))
    }
  })

  nonemptyIdx <- (sapply(argList, length) > 0)

  if (!any(nonemptyIdx)) {
    ## Nothing to do
    return(invisible(object))
  }

  argList <- argList[nonemptyIdx]

  ## Use BiocParallel for parallel computing.
  ## MPR changed fillPeaksChromPar to fillPeaksChromPar.modXCMS318
  newpeakslist <- bplapply(argList, fillPeaksChromPar.modXCMS318, BPPARAM = BPPARAM)

  o <- order(sapply(newpeakslist, function(x) x$myID))
  newpeaks <- do.call(rbind, lapply(newpeakslist[o], function(x) x$newpeaks))

  ## Make sure colnames are compatible
  newpeaks <- newpeaks[, match(cnames, colnames(newpeaks)), drop = FALSE]
  colnames(newpeaks) <- cnames

  peakmat <- rbind(peakmat, newpeaks)

  for (i in seq(along = files)) {
    naidx <- which(is.na(gvals[,i]))

    for (j in seq(along = naidx))
      groupindex[[naidx[j]]] <- c(groupindex[[naidx[j]]], lastpeak+j)

    lastpeak <- lastpeak + length(naidx)
  }

  ## MPR: meer aanpassingen
  print("Nu tweede ronde aanpassen XCMS318 modifications")
  for (g in grps.to.modify) {
    selp.s <- groupindex[g][[1]]
    # peakmat[selp.s, ]
    isna <- which(is.na(peakmat[selp.s, "sn"]))
    med.rtmin <- median(peakmat[selp.s[-isna], "rtmin"])
    sd.rtmin <- max(sd(peakmat[selp.s[-isna], "rtmin"]), nr.stdev)
    med.rtmax <- median(peakmat[selp.s[-isna], "rtmax"])
    sd.rtmax <- max(sd(peakmat[selp.s[-isna], "rtmax"]), nr.stdev)
    seldev <- which(peakmat[selp.s, "rtmin"] < (med.rtmin - nr.stdev*sd.rtmin) | peakmat[selp.s, "rtmax"] > (med.rtmax + nr.stdev*sd.rtmax))
    # peakmat[selp.s[seldev], ]

    if (length(seldev) > 0) {
      grpindx <- groupindex[g][[1]]
      grpindx <- groupindex[g][[1]][-seldev]
      groupindex[g][[1]] <- grpindx
    }
  }
  print("Nu klaar met tweede ronde aanpassen XCMS318 modifications")

  # continue with original code

  peaks(object) <- peakmat
  object@filled <- seq((lastpeakOrig+1),nrow(peakmat))
  groups(object) <- groupmat
  groupidx(object) <- groupindex

  invisible(object)
})

## findPeaks slave function for parallel execution from MPI.R
## MPR: repeat from same function in beginning of file
# fillPeaksChromPar.modXCMS318 <- function(arg) {
#   
#   ## MPR changed
#   # require(xcms) # into
#   suppressPackageStartupMessages(require(xcms))
#   source(file=paste(configdir,"modified_xcmsfunctions_318.R", sep=""))
#   configfile <- source(file="D:/Metabolomics/Shiny/modifiedRcode_XCMS318/configDir.R")
#   configdir <- configfile$value[[1]]
#   
#   ## MPR added
#   source(file=paste(configdir,"modified_xcmsfunctions_318.R", sep=""))
#   
#   
#   params <- arg$params
#   myID <- arg$id
#   cat(arg$file, "\n")
#   
#   prof <- params$prof
#   rtcor <- params$rtcor
#   peakrange <- params$peakrange
#   expand.mz <- params$expand.mz
#   expand.rt <- params$expand.rt
#   gvals <- params$gvals$gvals
#   
#   lcraw <- xcms::xcmsRaw(arg$file, profmethod=params$prof$method, profstep = 0)
#   
#   if (length(params$dataCorrection) > 1) {
#     ## Note: dataCorrection (as set in the xcmsSet function) is either
#     ## 1 for all or for none.
#     if (any(params$dataCorrection == 1))
#       lcraw <- stitch(lcraw, AutoLockMass(lcraw))
#   }
#   
#   if (exists("params$polarity") && length(params$polarity) >0) {
#     if (length(params$polarity) > 0) {
#       ## Retain wanted polarity only
#       lcraws <- split(lcraw, lcraw@polarity, DROP=TRUE)
#       lcraw <- lcraws[[params$polarity]]
#     }
#   }
#   
#   if (length(prof) > 2)
#     lcraw@profparam <- prof[seq(3, length(prof))]
#   if (length(rtcor) == length(lcraw@scantime) ) {
#     lcraw@scantime <- rtcor
#   } else {
#     warning("(corrected) retention time vector length mismatch for ", basename(arg$file))
#   }
#   
#   
#   ## Expanding the peakrange
#   incrMz <- (peakrange[, "mzmax"] - peakrange[, "mzmin"]) / 2 * (expand.mz - 1)
#   peakrange[, "mzmax"] <- peakrange[, "mzmax"] + incrMz
#   peakrange[, "mzmin"] <- peakrange[, "mzmin"] - incrMz
#   incrRt <- (peakrange[, "rtmax"] - peakrange[, "rtmin"]) / 2 * (expand.rt - 1)
#   peakrange[, "rtmax"] <- peakrange[, "rtmax"] + incrRt
#   peakrange[, "rtmin"] <- peakrange[, "rtmin"] - incrRt
#   
#   naidx <- which(is.na(gvals[,myID]))
#   
#   # MPR added:
#   library(xcms)
#   source(file=paste(configdir,"modified_xcmsfunctions_318.R", sep=""))
#   
#   newpeaks <- getPeaks(lcraw, peakrange[naidx,,drop=FALSE], step = prof$step)
#   
#   list(myID=myID, newpeaks=cbind(newpeaks, sample=myID))
# }

## repeat of function at beginning.
.getPeaks_new.modXCMS318 <- function(object, peakrange, step = 0.01) {
  print("nu in .getPeaks_new.modXCMS318")
  ## Here we're avoiding the profFun call.
  if (all(c("mzmin","mzmax","rtmin","rtmax") %in% colnames(peakrange)))
    peakrange <- peakrange[,c("mzmin","mzmax","rtmin","rtmax"),drop=FALSE]
  stime <- object@scantime

  pi <- profinfo(object)
  method <- pi$method
  if (missing(step))
    step <- pi$step
  ## MPR modified default step=0.1 to step=0.01
  if (step == 0)
    step <- 0.01
  step <- 0.01
  cat("Modified step: ", step, "\n")
  baselevel <- pi$baselevel
  basespace <- pi$basespace
  vps <- diff(c(object@scanindex, length(object@env$mz)))

  cat("method: ", method, "\n")
  cat("step: ", step, "\n")
  ## Create the profile matrix:
  ## MPR added:
  source(file=paste(configdir,"/functions-utils.R", sep="")) # unmodified

  pMat <- .createProfileMatrix(mz = object@env$mz, int = object@env$intensity,
                               valsPerSpect = vps,
                               method = method,
                               step = step,
                               baselevel = baselevel,
                               basespace = basespace,
                               returnBreaks = TRUE,
                               baseValue = 0,
                               mzrange. = NULL)
  brks <- pMat$breaks
  pMat <- pMat$profMat  ## rows are masses, cols are retention times/scans.
  bin_size <- diff(brks[1:2])
  bin_half <- bin_size / 2
  ## Calculate the mean mass per bin using the breaks used for the binning.
  ## Note: these define the real mass breaks as they have been used for the
  ## binning. Simply using seq(floor...) as in the original code is wrong
  ## because the mass bins are calculated wrongly. The bin size is != step,
  ## bin size is marginally smaller and, for larger mz the correct mass
  ## bin will be wrongly identified.
  mass <- brks[-length(brks)] + bin_half ## midpoint for the breaks
  mass_range <- range(mass)

  ## Prepare the result matrix.
  cnames <- c("mz", "mzmin", "mzmax", "rt", "rtmin", "rtmax", "into", "maxo")
  rmat <- matrix(nrow = nrow(peakrange), ncol = length(cnames))
  colnames(rmat) <- cnames

  for (i in order(peakrange[, 1])) {
    imz <- findRange(mass, c(peakrange[i, 1] - bin_half,
                             peakrange[i, 2] + bin_half), TRUE)
    iret <- findRange(stime, peakrange[i, 3:4], TRUE)
    idx_imz <- imz[1]:imz[2]
    idx_iret <- iret[1]:iret[2]
    ## Extract the intensity matrix for the mz-rt range: rows are mz, cols
    ## rt values.
    ymat <- pMat[idx_imz, idx_iret, drop = FALSE]
    ## Define the maximum intensity, is one value per mz.
    ymax <- colMax(ymat)
    iymax <- which.max(ymax)

    ## The width in rt.
    pwid <- diff(stime[iret])/diff(iret)

    ## Calculate sum across rt. For each mz we get one value.
    rosm <- rowSums(ymat)
    limz <- length(idx_imz)
    if (length(rosm) != limz) { ## that happens for some reason
      warning("weighted.mean  : x and w must have the same length \n")
      rosm <- rep(1, limz)  ## fallback to mean
    }
    ## mean mz:
    rmat[i, 1] <- weighted.mean(mass[idx_imz], rosm) ## mz; its not the
    ## position of the largest intensity!
    if (is.nan(rmat[i,1]) || is.na(rmat[i,1])) ##  R2.11 :  weighted.mean()
      ## results in NA (not NaN) for zero weights
      rmat[i, 1] <- mean(peakrange[i, 1:2])

    rmat[i, 2:3] <- peakrange[i, 1:2]            ## mzmin, mzmax
    rmat[i, 4] <- stime[idx_iret][iymax] ## rt
    rmat[i, 5:6] <- peakrange[i, 3:4]            ## rtmin, rtmax

    if (peakrange[i, 3] <  stime[1] ||
        peakrange[i, 4] > stime[length(stime)] ||
        is.nan(pwid)) {
      warning("getPeaks: Peak  m/z:", peakrange[i, 1], "-",
              peakrange[i, 2], ",  RT:", peakrange[i, 3], "-",
              peakrange[i, 4], "is out of retention time range for ",
              "this sample (", object@filepath,
              "), using zero intensity value.\n")
      rmat[i, 7:8] <- 0
    } else {
      rmat[i, 7] <- pwid * sum(ymax)  ## into
      rmat[i, 8] <- ymax[iymax]       ## maxo
    }
  }
  invisible(rmat)
}
