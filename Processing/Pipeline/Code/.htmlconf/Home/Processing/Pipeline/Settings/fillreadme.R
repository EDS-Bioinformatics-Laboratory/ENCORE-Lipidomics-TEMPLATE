fillreadme <- function(datafile, pth) {
  load(pth$logging)

  settings <- c("proteowizard", "outputformatting",
                "lipidspipeline","eics_annotation",
                "eics_preprocessing","eics_statistics",
                "eics_exportedpeaks","tics","statistics")
  for(setting in settings) {
      pp <- lipidomics_settings(paste(setting,"tsv",sep="."),
                                filepath = pth$pipeline$settings)
    if(is.null(pp)) {
      next
    }
    
    if(setting=="ignore") {
      pp$description[is.na(pp$description)]<-"sample(s) ignored"
    }
    replacetag(datafile,toupper(setting), settings.html(pp), TRUE)
  }
}
