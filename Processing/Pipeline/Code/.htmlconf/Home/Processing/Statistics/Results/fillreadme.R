fillreadme <- function(htmlfile, pth) {
  load(pth$logging)
  
  # START Primary List
  # 24P1000_Project\Processing\Statistics\Results
  
  resultsdir <- pth$statistics$results
  # the statistics output is in Sharing/Statistics, these pages in
  # Processing/Statistics/Results: link from each page to its own output directory
  outlink <- function(sub = NULL) {
    page <- paste(c(pth$statistics$pages, sub), collapse = "/")
    out <- paste(c(resultsdir, sub), collapse = "/")
    URLencode(getrelpath(page, out))
  }

                      
  cumtime = 0
  if("statistics" %in% names(logging)) {
    replacetag(htmlfile,"STATISTICS",logprocess(logging$statistics,pth,
                                               "Statistics Pipeline"))
    if("duration" %in% names(logging$statistics)) {
      cumtime = cumtime+as.numeric(logging$statistics$duration,units="mins")
    }
  }
  # in minutes: a statistics run takes minutes, not hours
  replacetag(htmlfile,"RUNTIME",format(round(cumtime, 1), nsmall = 1),
             replaceempty=FALSE)
      
  dirs <- list.dirs(resultsdir,recursive = FALSE, full.names = FALSE)
  # pat <- "(\\d+\\s+Group\\_\\d+\\_)([a-zA-Z_]+\\s+)(vs)(\\s+)(Group\\_\\d+\\_)([a-zA-Z_]+)(\\.*)"
  pat <- "(\\d+\\s+Group\\_\\d+\\_)([a-zA-Z0-9_]+\\s+)(vs)(\\s+)(Group\\_\\d+\\_)([a-zA-Z0-9_]+)(\\.*)"
  matches <- str_detect(dirs,pat)

  dirs <- dirs[matches]
  heads <- str_replace_all(dirs,pat,"\\2&mdash; \\6")
  heads <- str_replace_all(heads,"\\_"," ")
  headers <- c("All Groups",heads,"Equivalents List &#9655;")
  listtype <- "ul"
  listattr <- "class='nav nav-underline'"
  
  tabsstr <- liformat(headers,
                      link = c('',paste(URLencode(c(dirs,"Equivalents"),reserved=TRUE),
                                        "0_README.html",sep='/')),
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'")
  replacetag(htmlfile,"LIST","Primary List",replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"TABS",tabsstr,replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"ALLGROUPS",paste0(outlink(),"/Statistics_allgroups/_Data"),replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"PDFLINK",paste0(outlink(),"/Statistics_allgroups/MainReport.pdf"),replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"PDFREPORT","MainReport.pdf",replaceempty=FALSE,rmtags = TRUE)
  # END Primary List

  # START Primary Comparisons
  
  links <- c('../0_README.html',paste("..",URLencode(c(dirs,"Equivalents"),reserved=TRUE),
                                      "0_README.html",sep='/'))
  pdfreport <- "Lipidomics_analysis_group_comparison.pdf"
  idx <- 1
  for (dr in dirs) {
    # 24P1000_Project\Processing\Statistics\Results\01 Group_01_Control vs Group_02_Patient
    # etc. (no separate fillreadme?)
    htmlfile <- startreadme(paste("Processing/Statistics/Results",dr,sep = "/"),
                            pth,verbose = TRUE, subs = dirs)
    dirstr <- liformat(headers,
                       link = links,
                       listtype = listtype,
                       listattr = listattr,
                       li = "li class='nav-item'",
                       dash = "&mdash;",
                       a="a class='nav-link'",
                       active = heads[idx])
    replacetag(htmlfile,"TABS",dirstr,replaceempty=FALSE)
    replacetag(htmlfile,"LIST","Primary List",replaceempty=FALSE,rmtags = TRUE)
    replacetag(htmlfile,"OUTDIR",outlink(dr),replaceempty=FALSE,rmtags = TRUE)
    idx <- idx + 1
  }

  # END Primary Comparisons
  
  # START Equivalents List
  # 24P1000_Project\Processing\Statistics\Results\Equivalents
  htmlfile <- startreadme("Processing/Statistics/Results/Equivalents",
                pth,verbose = TRUE)
  headers <- c("All Groups",heads,"Primary List &#9655;")
  
  tabsstr <- liformat(headers,
                      link = c('',paste(URLencode(c(dirs,".."),reserved=TRUE),"0_README.html",sep='/')),
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'")
  replacetag(htmlfile,"LIST","Equivalents List",replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"TABS",tabsstr,replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"ALLGROUPS",paste0(outlink("Equivalents"),"/_All statistical plots and data"),replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"PDFLINK",paste0(outlink("Equivalents"),"/EquivalentsReport.pdf"),replaceempty=FALSE,rmtags = TRUE)
  replacetag(htmlfile,"PDFREPORT","EquivalentsReport.pdf",replaceempty=FALSE,rmtags = TRUE)
  # END Equivalents List

  # START Equivalents Comparisons
  links <- c('../0_README.html',paste("..",URLencode(dirs,reserved=TRUE),
                                      "0_README.html",sep='/'),'../../0_README.html')
  
  idx <- 1
  for (dr in dirs) {
    htmlfile <- startreadme(paste("Processing/Statistics/Results/Equivalents",dr,sep = "/"),
                pth,verbose = TRUE, subs = dirs)
    # 24P1000_Project\Processing\Statistics\Results\Equivalents\01 Group_01_Control vs Group_02_Patient
    # etc. (no separate fillreadme?)
    dirstr <- liformat(headers,
                       link = links,
                       listtype = listtype,
                       listattr = listattr,
                       li = "li class='nav-item'",
                       dash = "&mdash;",
                       a="a class='nav-link'",
                       active = heads[idx])
    replacetag(htmlfile,"TABS",dirstr,replaceempty=FALSE)
    replacetag(htmlfile,"LIST","Equivalents List",replaceempty=FALSE,rmtags = TRUE)
    replacetag(htmlfile,"OUTDIR",outlink(c("Equivalents",dr)),replaceempty=FALSE,rmtags = TRUE)
    idx <- idx + 1
  }
  # END Equivalents Comparisons
}
