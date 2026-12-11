fillreadme <- function(datafile, pth) {
  load(pth$logging)
  replacetag(datafile,"ANNOTATIONDIR",pth2html(pth,"Processing/Annotation",
                                               prefix = "../../.."),rmtags = TRUE)
  replacetag(datafile,"LIPIDSPIPELINE",pth2html(pth,"Processing/Pipeline/Code",
                                               prefix = "../../..",aslink=TRUE),rmtags = TRUE)
  settings <- c("eics")
  for(setting in settings) {
      pp <- lipidomics_settings(paste(setting,"tsv",sep="."),
                                filepath = pth$annotation$settings)
    if(is.null(pp)) {
      next
    }

    replacetag(datafile,toupper(setting),
               liformat(paste(pp$variable,' [<code>',pp$value,'</code>]', sep=""),
                        description = pp$description,
                        listtype="ul",dash="&mdash;"),TRUE)
  }
}
