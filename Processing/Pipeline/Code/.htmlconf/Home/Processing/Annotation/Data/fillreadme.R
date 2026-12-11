#' writedatahtml - Create Home/Data/0_README.html inside the ENCORE sFSS
#'
#' @param pth
#'
fillreadme <- function(htmlfile,pth) {
  load(pth$logging)
  # before annotation there are no sample lists yet; handled below
  samplelist <- suppressWarnings(readsamplelists(pth, annotation = TRUE))
  if(is.null(samplelist)) {
    replacetag(htmlfile,"DATASET",sprintf("No samplelists found in %s",pth$Annotation))
  } else {
    replacetag(htmlfile,"DATASET",
               mealist.html(samplelist,
                            startline = "Each peakgroup (or feature) consists of an m/z retention time pair with corresponding intensities for the following ",
                            caption = paste("Table 1: Annotation Samples ",logging$project$title,
                                            " LC-MS lipidomics dataset",sep=""),
                            modeinfo = FALSE),
               rmtags=TRUE)
  }
  
  peaklists <- list.files(pth$Annotation,pattern="(NP|RP).*\\.txt",recursive=FALSE)
  
  modes <- intersect(c("NP_Neg", "NP_Pos", "RP_Neg", "RP_Pos"),
                     list.dirs(pth$preprocessing$results,recursive = FALSE, full.names = FALSE))
  
  if(length(peaklists)>0) {
    npeaks <- NULL
    for(mode in modes) {
      npeaks <- c(npeaks,sprintf("%d peak groups", logging$xcms[[mode]]$npeaks))
    }
    str <- sprintf("\n<br>In total %d peakgroups were identified.<br>\n",
                   logging$xcms$npeaks)
    replacetag(htmlfile,"PEAKLIST",paste(str, liformat(peaklists,paste("..",peaklists,sep="/"),listtype="UL",
                                                       description=npeaks),sep=""),
               TRUE)  
  }
  print("*")
  print(head(peaklists))
  
}
