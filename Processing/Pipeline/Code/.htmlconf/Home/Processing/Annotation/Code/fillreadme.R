fillreadme <- function(htmlfile, pth) {

    annotationpath <- file.path(pth$projectname, substring(pth$Annotation, nchar(pth$root) + 2))
  
    replacetag(htmlfile,"ANNOTATIONPATH",annotationpath,TRUE)
}
