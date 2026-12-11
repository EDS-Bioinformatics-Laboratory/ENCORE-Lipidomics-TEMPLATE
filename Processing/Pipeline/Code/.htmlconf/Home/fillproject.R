fillreadme <- function(htmlfile,pth) {
  load(pth$logging)
  
  templatename <- "home"
  #    htmlfile <- starthtmlfile("0_PROJECT.html", templatename, pth,"Home")
  
  files <- read.csv(file.path(pth$htmlconf,"files.tsv"),sep = "\t")
  files <- files %>% filter(group==templatename) %>%  arrange(order)
  
  
  
  if("instrument" %in% names(logging)) {
    replacetag(htmlfile,"INSTRUMENT",logging$instrument$model,TRUE)  
    replacetag(htmlfile,"MANUFACTURER",logging$instrument$manufacturer,TRUE)  
  }
  modestr = paste("Each",
                  "dataset normally consists of four subsets (NP_Neg,",
                  "NP_Pos, RP_Neg and RP_Pos). The result of",
                  "preprocessing is a peak list for each of the four",
                  "modes.")
  if("data" %in% names(logging)) {
    
    replacetag(htmlfile,"PHASES",
               paste(modeformat(unique(logging$data$samplelist$Phase),3),
                     collapse = " and "))
    
    replacetag(htmlfile,"SCANMODES",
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
    
  }
  replacetag(htmlfile,"MODES",modestr,TRUE)
  
  str<-filelist2html(pth$root,"home","project",logging$project$title)
  replacetag(htmlfile,"FILELIST",str,TRUE)  
  replacetag(htmlfile,"PROJECTDATE",logging$project$date,TRUE)
  replacetag(htmlfile,"PROJECTTITLE",logging$project$title,TRUE)
  
  replacetag(htmlfile,"PROJECTGOAL",logging$project$goal,TRUE)
  replacetag(htmlfile,"PROJECTDESIGN", logging$project$design,TRUE)
  
  #  str <- paste('[',logging$project$researcher,'](mailto:',logging$project$researcher,')',sep='')
  noresearcher <- is.null(logging$project$researcher) || is.na(logging$project$researcher)
  noresponsible <- is.null(logging$project$responsible) || is.na(logging$project$responsible)
  if (noresearcher && noresponsible) {
    replacetag(htmlfile,"RESEARCHER",
               "<li>Researcher and PI &mdash; nothing entered in the project template (<code>Data/Meta/Template</code>)</li>",
               TRUE)
  }
  if(!noresearcher) {
    str <- paste("<a href=\"mailto:",logging$project$researcher,"\">",logging$project$researcher,"</a>",sep='')
    replacetag(htmlfile,"RESEARCHER",
               paste("<li>",str, " &mdash; Researcher</li>",sep=""),
               TRUE)
  }
  #  str <- paste('[',logging$project$responsible,'](mailto:',logging$project$responsible,')',sep='')
  if(!noresponsible) {
    str <- paste("<a href=\"mailto:",logging$project$responsible,"\">",logging$project$responsible,"</a>",sep='')
    replacetag(htmlfile,"RESPONSIBLERESEARCHER",
               paste("<li>",str, " &mdash; Responsible researcher (PI)</li>",sep=""),
               TRUE)
  }
  # Bioinformatician
  user <- Sys.info()[["user"]]
  users <- read.csv(paste(pth$htmlconf,"users.tsv",sep = "/"),sep = "\t")
  users <- users %>% filter(User == user)
  if(nrow(users) == 1) {
    str <- paste("<a href=\"mailto:",users[1,"Email"],
                 "&subject=",logging$project$title,"\">",
                 users[1,"Name"]," &lt;",users[1,"Email"],"&gt;</a>",sep='')
  } else {
    str <- user
  }
  replacetag(htmlfile,"BIOINFORMATICIAN",
             paste("<li>",str, " &mdash; Bioinformatician</li>",sep=""),
             TRUE)
}
