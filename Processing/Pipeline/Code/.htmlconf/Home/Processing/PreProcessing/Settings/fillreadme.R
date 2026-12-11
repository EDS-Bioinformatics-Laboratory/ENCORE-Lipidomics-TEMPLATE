fillreadme <- function(datafile, pth) {
  load(pth$logging)

  settings <- "xcms"
  for(setting in settings) {
    pp <- lipidomics_settings(paste(setting,"tsv",sep="."),
                                filepath = pth$preprocessing$settings)
    if(is.null(pp)) {
      next
    }
    
    if(setting=="ignore") {
      pp$description[is.na(pp$description)]<-"sample(s) ignored"
    }
    replacetag(datafile,toupper(setting),
               settings.html(pp),TRUE)
  }
}
