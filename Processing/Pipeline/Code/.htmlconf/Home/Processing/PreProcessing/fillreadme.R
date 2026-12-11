fillreadme <- function(htmlfile,pth) {
  load(pth$logging)
    modes <- unique(logging$data$samplelist$Mode)
    nmodes <- length(modes)
    counts <- c("one", "two", "three", "four", "five", "six")
    modecount <- counts[nmodes]
  replacetag(htmlfile,"PROJECTTITLE",logging$project$title,TRUE)
  replacetag(htmlfile,"MODECOUNT",modecount,rmtags=TRUE)
  replacetag(htmlfile,"MODES",liformat(modeformat(modes,code = TRUE,
                                                  pst = c("peakgrouplist_",".txt")),
                                       listtype = "and"),rmtags=TRUE)

}
