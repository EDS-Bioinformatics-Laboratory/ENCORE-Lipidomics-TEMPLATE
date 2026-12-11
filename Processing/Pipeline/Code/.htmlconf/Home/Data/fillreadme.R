#' writedatahtml - Create Home/Data/0_README.html inside the ENCORE sFSS
#'
#' @param pth
#'
fillreadme <- function(htmlfile,pth) {
  load(pth$logging)
  templatename <- "data"
#  fname <- "Data/0_README.html"
#  htmlfile <- starthtmlfile("Data/0_README.html", templatename, pth, "Data")

  # PART 1 RESEARCH PROJECT summary
  replacetag(htmlfile,"PROJECTTITLE",logging$project$title,
             rmtags=TRUE)

  replacetag(htmlfile,"PROJECTGOAL",logging$project$goal,TRUE)
  replacetag(htmlfile,"PROJECTDESIGN", logging$project$design,TRUE)

  str <- paste("<a href=\"mailto:",logging$project$researcher,"\">",
               logging$project$researcher,"</a>",sep='')
  replacetag(htmlfile,"RESEARCHER",str,TRUE)

  str <- paste("<a href=\"mailto:",logging$project$responsible,"\">",
               logging$project$responsible,"</a>",sep='')
  replacetag(htmlfile,"RESPONSIBLERESEARCHER",str,TRUE)

  # PART 2 TECHNICAL PART
  if("instrument" %in% names(logging)) {
    replacetag(htmlfile,"INSTRUMENT",logging$instrument$model,TRUE)
    replacetag(htmlfile,"MANUFACTURER",logging$instrument$manufacturer,TRUE)
  }

  # PART 3 DATASET / NO FILTER STATS PART

  samplelist <- readsamplelists(pth)
  replacetag(htmlfile,"SCANMODES",
             paste(unique(samplelist$Scanmode),collapse = " and "),
             rmtags = TRUE, fromfile = FALSE)
  replacetag(htmlfile,"PHASES",
             paste(modeformat(unique(samplelist$Phase),3),
                   collapse = " and "),
             rmtags = TRUE, fromfile = FALSE)

  replacetag(htmlfile,"DATASET",
             mealist.html(samplelist,
                          startline = "The complete dataset consists of ",
                          caption = paste("Table 1: ",logging$project$title,
                                          " LC-MS lipidomics dataset without filters",sep="")),
             rmtags=TRUE)


  # the sample lists as just read (readsamplelists() does not save
  # logging$data$samplelists, so that was never present)
  samplelists <- unique(samplelist$csv)
  if(length(samplelists) > 0) {
    samplst <- paste("Meta",samplelists,sep="/")

    descr <- NULL
    for(lst in samplelists) {
      formatmodes <- samplelist %>%
        dplyr::filter(csv==lst) %>%
        dplyr::distinct(Mode)

      descr <- c(descr, paste("Sample List:",  paste(modeformat(formatmodes$Mode,0),collapse = ", ")))
    }
    lst <- liformat(samplelists,
                    link=samplst,
                    description = descr)
    #print(lst)
    filt <- "samplefilters.tsv"
    if(file.exists(paste(pth$data$meta,filt,sep='/'))) {
      lst <- c(lst,
               liformat(filt,
                        link = paste("Meta",filt,sep='/'),
                        description = "Filters to remove samples from Samplelists before preprocessing"))
    }
    isfile <- "internal_standards.tsv"
    if(file.exists(paste(pth$data$meta,isfile,sep='/'))) {
      lst <- c(lst,
               liformat(isfile,
                        link = paste("Meta",isfile,sep='/'),
                        description = "Internal standards added to the samples (amounts in nM); selects the internal standards shown in the IS plots"))
    }
    #print(lst)

    if("template" %in% names(logging$data)) {
      template <- paste("Meta/Template",logging$data$template,sep="/")
      template <- liformat(paste("Template",logging$data$template,sep="/"),link=template,
                           description = "Project Template containing project information. Information is also used to fill this page. ")
      lst <- c(lst,template)
    }
    #print(lst)
    lst <- liformat(lst,li= NULL,listtype="ul")
    #print("META")
    #print(lst)
    replacetag(htmlfile,"METADATA",
               lst,TRUE)

  }

  # raw data
  rawfiles <- list.files(path = pth$data$raw, pattern = "\\.raw$", ignore.case = TRUE)

  if(length(rawfiles) > 0) {
    # RAW files in Data/Raw (links relative to Data/0_README.html)
    str <- paste("<details>\n<summary>Files</summary>\n",
                 liformat(rawfiles, link = paste("Raw/", rawfiles, sep = ""), listtype = "ul"),
                 "</details><br>")
  } else {
    # normally the RAW files stay where msconvert found them
    str <- "<br>Directory is empty<br>\n<div class='container'>\n"
    datapresent <- character(0)
    if("rawdir" %in% names(logging$msconvert)) {
      datapresent <- paste(logging$msconvert$rawdir,"\\",samplelist$File.Name,
                           ".RAW",sep="")
    }
    if(length(datapresent) > 0 && all(file.exists(datapresent))) {
      # shown as a Windows path; the file:// links need forward slashes
      datapresent <- gsub("\\\\","/",datapresent)
      str <- paste(str,"Data is stored in: <b>",
                   gsub("/","\\\\",logging$msconvert$rawdir),"\\</b>",
                   "<details>\n<summary>Files</summary>\n",
                   linknote("raw"),
                   liformat(paste(samplelist$File.Name, ".RAW", sep=""),
                            link=paste("file://",datapresent,sep=""),
                            listtype = "ul"),
                   "</details>\n", sep="")
    } else {
      str <- paste(str,"Raw Data not found in original paths")
    }
    str <- paste(str, "</div><br>")
  }
  replacetag(htmlfile,"RAWDATA",str)


  # Processed
  processed <- list.files(path = pth$data$processed,
                          pattern = "\\.(mzML|mzXML)$", recursive = TRUE, ignore.case = TRUE)
  if(length(processed)==0) {
    str <- "<br>Directory is empty<br>\n"
  } else {
    # links relative to Data/0_README.html
    str <-  paste("<details>\n<summary>Files</summary>\n",
                  linknote("data"),
                  liformat(processed,link = paste("Processed/",processed,sep=""),listtype="ul"),
                  "</details><br>")
  }
  replacetag(htmlfile,"PROCESSEDDATA",str)

}
