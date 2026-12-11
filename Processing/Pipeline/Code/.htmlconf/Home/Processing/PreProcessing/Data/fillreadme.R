#' Title
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access
#'
#' @return nothing
fillreadme <- function(htmlfile,pth) {
    load(pth$logging)
    
  # PART 1 RESEARCH PROJECT summary
  replacetag(htmlfile,"PROJECTTITLE",logging$project$title,rmtags=TRUE)
  replacetag(htmlfile,"FILTERBLOCK",fillfilterblock(pth, filterpath = pth$data$meta, htmlfile),
             rmtags=TRUE)
  return(pth)
}
