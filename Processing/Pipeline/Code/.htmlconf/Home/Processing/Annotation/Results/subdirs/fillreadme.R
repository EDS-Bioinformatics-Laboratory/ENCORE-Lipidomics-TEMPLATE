fillreadme <- function(htmlfile, pth, mode, modes) {
  
  load(pth$logging)
  modedir <- setdir(paste(pth$Annotation,"Results",sep="/"),mode)
  
  columnopts <- lipidomics_settings0("outputformatting.tsv",
                                    filepath = pth$pipeline$settings,
                                    as.list = TRUE)
  # columnopts <- lipidomics_settings("outputformatting.tsv")
    
  ncolumns <- columnopts$figcolumns
  width <- as.character(100/ncolumns)
  links <- c('../0_README.html',paste("..",c("Clusters",modes),"0_README.html",sep='/'))
  headers <- c("Results Index","Clusters",modeformat(modes,2))
            
  listtype <- "ul"
  listattr <- "class='nav nav-underline'"
  
  modestr <- liformat(headers,
                      link = links,
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'",active = modeformat(mode,2))
  
  replacetag(htmlfile,"MODES",modestr,replaceempty=FALSE)
  
  replacetag(htmlfile,"ISPLOTS",writeISplots(modedir,ncolumns,
                                             paste(modedir,"ISs",sep='/')))
  if(dir.exists(paste(modedir,"EICs",sep='/'))) {
    replacetag(htmlfile,"EICPLOTS",writeISplots(modedir,ncolumns,
                                                paste(modedir,"EICs",sep='/'),other=TRUE))
  }
  # List all directories in modedir
  all_dirs <- list.dirs(modedir, full.names = TRUE, recursive = FALSE)
  
  # Filter out directories named "ISs" or "EICs"
  other_dirs <- all_dirs[!basename(all_dirs) %in% c("ISs", "EICs")]
  print("*other_dirs")
  print(other_dirs)
  str <- ""
  for(other_dir in other_dirs) {
    print("*other_dir")
    print(other_dir)
    ttl <- paste(basename(other_dir),"Extracted Ion Chromatograms")
    print(ttl)
    #writeISplots(modedir, ncolumns = ncolumns,
    #             datadir = other_dir, ttl = ttl)
    str <- paste(str,writeISplots(modedir, ncolumns = ncolumns,
                                  datadir = other_dir, ttl = ttl), sep="\n")
  }
  if(str != "") {
    replacetag(htmlfile,"OTHEREICS",str)
  }
    print("*other_dirs")
      
        if(dir.exists(file.path(pth$Annotation,"annotated_peakdiagrams"))) {

            replacetag(htmlfile,"ANNOTATIONPLOTS",writeannotationplots(pth,ncolumns,mode),rmtags = TRUE)
        }
  # Files card only when the mode directory holds files besides this page
  # (the plot directories have their own cards)
  filestr <- filelist2html(modedir, "annotationmode", "mode", mode, "0_README.html", pth = pth)
  if (nzchar(trimws(filestr))) {
    replacetag(htmlfile, "FILESCARD", fillsummarycard(pth, "Files", filestr))
  }
  #exit
}
