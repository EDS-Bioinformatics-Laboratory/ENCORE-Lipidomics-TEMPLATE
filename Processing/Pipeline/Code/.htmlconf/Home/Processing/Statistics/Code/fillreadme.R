fillreadme <- function(htmlfile, pth) {
  load(pth$logging)
  
  stats_script <- list.files(paste(pth$statistics$code,sep="/"),pattern="Current.*\\.R")

  script_descriptions <- "automatically generate statistics and graphs."
  
  replacetag(htmlfile,"STATSSCRIPT",
             liformat(stats_script, link=stats_script,
                      description = script_descriptions,
                      listtype="ul",dash="&mdash;"),TRUE)
  
  replacetag(htmlfile,"PROJECTDATE",logging$project$date,TRUE)
 # replacetag(htmlfile,"CRUMBS",breadcrumbs(pth,getwd()),TRUE)
}

