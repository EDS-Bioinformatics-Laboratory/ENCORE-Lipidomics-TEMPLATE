fillreadme <- function(htmlfile,pth) {
  load(pth$logging)
  
  templatename <- "home"
  #  htmlfile <- starthtmlfile("0_PROJECT.html", templatename, pth,"Home")
  
  files <- read.csv(file.path(pth$htmlconf,"files.tsv"),sep = "\t")
  files <- files %>% filter(group==templatename) %>%  arrange(order)

  user <- Sys.info()[["user"]]
  
  users <- read.csv(paste(pth$htmlconf,"users.tsv",sep = "/"),sep = "\t")
  users <- users %>% filter(User == user)

  if(nrow(users) == 1) {
    str <- paste("<a href=\"mailto:",users[1,"Email"],
                 "&subject=",logging$project$title,"\">",
                 users[1,"Name"]," &lt;",users[1,"Email"],"&gt;</a>",sep='')
    replacetag(htmlfile,"BIOINFORMATICIAN",str,TRUE)
  } else {
    replacetag(htmlfile,"BIOINFORMATICIAN",user,TRUE)
  }
  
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
  if("git" %in% names(logging)) {
    replacetag(htmlfile, "GITCOMMIT",
               paste(gsub("commit ","",logging$git$log[1])," (",
                     gsub("Date:   ","",logging$git$log[3]),
                     ")",sep=""), rmtags=TRUE)
  }
  #  replacetag(htmlfile,"MODES",liformat(modeformat(modes,code = TRUE),listtype = "and"),rmtags=TRUE)
  replacetag(htmlfile,"MODES2",liformat(modeformat(modes,code = TRUE, pst = c("peakgrouplist_",".txt")),
                                           listtype = "and"),rmtags=TRUE)
  replacetag(htmlfile,"MODECOUNT",modecount,rmtags=TRUE)
  
  str<-filelist2html(pth$root,"home",from = "project",
                     to = logging$project$title, pth = pth)
 
  replacetag(htmlfile,"FILELIST",str,TRUE)  
  replacetag(htmlfile,"PROJECTDATE",logging$project$date,TRUE)
  replacetag(htmlfile,"PROJECTTITLE",logging$project$title,TRUE)
  
  replacetag(htmlfile,"PROJECTGOAL",logging$project$goal,TRUE)
  replacetag(htmlfile,"PROJECTDESIGN", logging$project$design,TRUE)
  
  #  str <- paste('[',logging$project$researcher,'](mailto:',logging$project$researcher,')',sep='')
  str <- paste("<a href=\"",logging$project$researcher,"\">",logging$project$researcher,"</a>",sep='')
  replacetag(htmlfile,"RESEARCHER",str,TRUE)
  
  #  str <- paste('[',logging$project$responsible,'](mailto:',logging$project$responsible,')',sep='')
  str <- paste("<a href=\"",logging$project$responsible,"\">",logging$project$responsible,"</a>",sep='')
  replacetag(htmlfile,"RESPONSIBLERESEARCHER",str,TRUE)
}

fillprocessingnav_old <- function(processing,pth,activate=NULL,rootpath=NULL) {
  if(is_null(activate) || activate[1] != processing) {
    hdr <- paste("<a href='#' role='button' data-bs-toggle='dropdown' ",
                 "aria-expanded='false' class='nav-link dropdown-toggle'>",processing,"</a>",sep="")
  } else {
    hdr <- paste("<a href='#' role='button' data-bs-toggle='dropdown' ",
                 "aria-expanded='false' class='nav-link dropdown-toggle active'>",processing,"</a>",sep="")
  }
  defaultdirs <- c("Results","Settings","Code","Data")
  subdirs <- intersect(defaultdirs,list.dirs(paste(pth$Processing,processing,sep="/"),recursive=F,full.names = F))
  if(length(subdirs)==0) {
    return("")
  }
  links <- paste(rootpath,"/Processing/",processing,"/",subdirs,"/0_README.html",
                 sep="")
  
  attributes = rep(" class='dropdown-item'",length(links))
  if(!is_null(activate) && length(activate)>1 && activate[1] == processing) {
    attributes[subdirs==activate[length(activate)]] <- " class='dropdown-item active'"
  }
  
  menu <- liformat(subdirs,link = links, attr = attributes,hdr = hdr,boldhdr = FALSE,
                   listtype = "ul",listattr = "class='dropdown-menu'")
  
  return(paste("\n<li class='nav-item dropdown'>",menu,"</li>\n",sep="\n"))
}
