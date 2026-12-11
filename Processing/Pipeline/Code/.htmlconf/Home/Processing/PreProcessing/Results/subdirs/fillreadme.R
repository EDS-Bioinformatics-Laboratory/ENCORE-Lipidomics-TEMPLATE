fillreadme <- function(htmlfile,pth,mode,modes) {
  
  load(pth$logging)
  #  modedir <- setdir(paste(pth$preprocessing,"Results",sep="/"),mode)
 # modes <- intersect(c("NP_Neg", "NP_Pos", "RP_Neg", "RP_Pos"),
 #                    list.dirs(pth$preprocessing$results,recursive = FALSE, full.names = FALSE))
  samplelist <- logging$data$samplelist
  df <- samplelist[samplelist$Mode==mode,]
  
  # determine measurement modes
  #  modes <- unique(samplelist$Mode)
  headers <- c("Results Index",modeformat(modes,2))
  listtype <- "ul"
  listattr <- "class='nav nav-underline'"
  
  ## Groups
  tbl<-data.frame(table(gsub("_"," ", df$Comment)))
  imgstr <- '<a href="%s"><img src="%s" width=100%%></a>'
  subimgstr <- '<a href="TICs/%s.png"><img src="TICs/%s.png" width=100%%></a>'

  columnopts <- lipidomics_settings0("outputformatting.tsv",
                                    filepath = pth$pipeline$settings,
                                    as.list = TRUE)
    #columnopts <- lipidomics_settings("outputformatting.tsv")
  
  ncolumns <- columnopts$figcolumns
  width <- as.character(100/ncolumns)
  links <- c('../0_README.html',paste("..",modes,"0_README.html",sep='/'))
  
  modestr <- liformat(headers,
                      link = links,
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'",active = modeformat(mode,2))
  replacetag(htmlfile,"MODES",modestr,replaceempty=FALSE)
  
  
  replacetag(htmlfile,"MODE",modeformat(mode,2),TRUE)
  ticfile <- paste(pth$preprocessing$mode,"/TICsplot",mode,".png",sep = "")
  if (file.exists(ticfile)) {
    str <- sprintf(imgstr,basename(ticfile),basename(ticfile))
    replacetag(htmlfile,"TIC",str)
    replacetag(htmlfile,"TICFILE",basename(ticfile),TRUE)
  }
  
  
  rtcfile <- paste(pth$preprocessing$mode,"/RTplot",mode,".png",sep = "")
  # the card only when the plot exists (not made when rtcorr is off)
  if (file.exists(rtcfile)) {
    str <- sprintf(imgstr,basename(rtcfile),basename(rtcfile))
    replacetag(htmlfile,"RTCORR",
               fillsummarycard(pth,
                               paste0("Retention Time Correction\n\t\t\t(File: ",
                                      basename(rtcfile), ")"),
                               str))
  }
  
    grps <- as.vector(unique(df$Comment))
    print("grpsQQQ")
    print(grps)
  str <- ''
  for(grp in grps) {
    dfg <- df[df$Comment==grp,]
    
    str <- paste(str,"<details>",sep="\n")
    str <- paste(str,"\n<summary>",gsub("_"," ", grp),"</summary>",sep="")
    for(i in 1:nrow(dfg)) {       # for-loop over rows
      if((i-1)%%ncolumns == 0) {
        str <- paste(str,"<div class='row'>",sep="\n")
      }
      str <- paste(str,"<div class='column'>",sprintf(subimgstr,dfg[i,"File.Name"],
                                                      dfg[i,"File.Name"]),
                   "</div>",sep="\n")
      if((i-1)%%ncolumns == ncolumns-1 || i==nrow(dfg)) {
        str <- paste(str,"</div>",sep="\n")
      }
    }
    str <- paste(str,"</details>",sep="\n")
    
  }
  replacetag(htmlfile,"GROUPTIC",str)  
  
  isplots <- writeISplots(paste(pth$preprocessing$results,mode,sep='/'),
                          ncolumns,
                          paste(pth$preprocessing$results,mode,"ISs",sep='/'))
  # the preprocessing IS plots are centred on the highest point at the
  # expected m/z, not on an identified peak: say so above the plots
  if (nchar(isplots) > 0) {
    isplots <- paste(
      "<div class='alert alert-warning alert-dismissible fade show' role='alert'>",
      "    <strong>Warning</strong> &mdash; ",
      "The internal standard plots below are not based on peak identification.",
      "Each plot is centred on the highest intensity at the expected m/z of the",
      "internal standard, over the whole run and in any sample. This need not be",
      "the peak of the internal standard: another compound with a similar m/z or",
      "a noise spike can be higher. The grey line RT(db) is the retention time",
      "from the database. The internal standard plots after annotation",
      "(Annotation Results) are centred on the annotated feature.",
      "  <button type='button' class='btn-close' data-bs-dismiss='alert' ",
      "          aria-label='Close'></button>",
      "</div>",
      isplots,
      sep="\n")
  }
  replacetag(htmlfile,"ISPLOTS",isplots)
  
  str<-filelist2html(pth$preprocessing$mode,"moderesults","mode",mode,"0_README.html")
  
  replacetag(htmlfile,"FILELIST",str,TRUE)  
  
  #  print(mode)
  
}

