fillreadme <- function(projectfile, pth) {
  load(pth$logging)
  
  templatename <- "pipeline"
#  projectfile <- starthtmlfile("Processing/Pipeline/0_README.html", templatename, pth,
#                               activate=c("Pipeline", "Introduction"))
  
  files <- read.csv(file.path(pth$htmlconf,"files.tsv"),sep = "\t")
  files <- files %>% filter(group==templatename) %>%  arrange(order)
  

  
  if("instrument" %in% names(logging)) {
    replacetag(projectfile,"INSTRUMENT",logging$instrument$model,TRUE)  
    replacetag(projectfile,"MANUFACTURER",logging$instrument$manufacturer,TRUE)  
  }
  modestr = paste("Each",
                  "dataset normally consists of four subsets (NP_Neg,",
                  "NP_Pos, RP_Neg and RP_Pos). The result of",
                  "preprocessing is a peak list for each of the four",
                  "modes.")
  if("data" %in% names(logging)) {
    print("######################")
    
    replacetag(projectfile,"PHASES",
               paste(modeformat(unique(logging$data$samplelist$Phase),3),
                     collapse = " and "))
    
    replacetag(projectfile,"SCANMODES",
               paste(unique(logging$data$samplelist$Scanmode),collapse = " and "))
    
    
    modes <- unique(logging$data$samplelist$Mode)
    nmodes <- length(modes)
    fmtmodes <- modeformat(modes,9)
    if(nmodes > 1)
      str2 <- paste(fmtmodes[1:nmodes],collapse = "\n")
    else
      str2 <- fmtmodes
    
    #    if(nmodes == 1)
    #      str2 <- paste(str2, fmtmodes[nmodes], sep = " and ")
    
    counts <- c("one", "two", "three", "four", "five", "six")
    modecount <- counts[nmodes]
    
    modestr <- paste("This dataset consist of ",modecount,
                     " subsets <br>\n<ul>\n",str2,
                     "\n</ul>. The result of preprocessing is a peak list for each of the ",
                     modecount," modes.",sep="")
    print("*")
    print(modecount)
    print("##")
    print(modestr)
    print(modecount)
    
  }
  if("git" %in% names(logging)) {
    replacetag(projectfile, "GITCOMMIT",
               paste(gsub("commit ","",logging$git$log[1])," (",
                     gsub("Date:   ","",logging$git$log[3]),
                     ")",sep=""), rmtags=TRUE)
  }
  #  replacetag(projectfile,"MODES",liformat(modeformat(modes,code = TRUE),listtype = "and"),rmtags=TRUE)
  replacetag(projectfile,"MODES2",liformat(modeformat(modes,code = TRUE, pst = c("peakgrouplist_",".txt")),
                                           listtype = "and"),rmtags=TRUE)
  replacetag(projectfile,"MODECOUNT",modecount,rmtags=TRUE)
  
  str<-filelist2html(pth$root,"home","project",logging$project$title)
  replacetag(projectfile,"FILELIST",str,TRUE)  
  replacetag(projectfile,"PROJECTDATE",logging$project$date,TRUE)
  replacetag(projectfile,"PROJECTTITLE",logging$project$title,TRUE)
  
  replacetag(projectfile,"PROJECTGOAL",logging$project$goal,TRUE)
  replacetag(projectfile,"PROJECTDESIGN", logging$project$design,TRUE)
  
  #  str <- paste('[',logging$project$researcher,'](mailto:',logging$project$researcher,')',sep='')
  str <- paste("<a href=\"",logging$project$researcher,"\">",logging$project$researcher,"</a>",sep='')
  replacetag(projectfile,"RESEARCHER",str,TRUE)
  
  #  str <- paste('[',logging$project$responsible,'](mailto:',logging$project$responsible,')',sep='')
  str <- paste("<a href=\"",logging$project$responsible,"\">",logging$project$responsible,"</a>",sep='')
  replacetag(projectfile,"RESPONSIBLERESEARCHER",str,TRUE)
}
