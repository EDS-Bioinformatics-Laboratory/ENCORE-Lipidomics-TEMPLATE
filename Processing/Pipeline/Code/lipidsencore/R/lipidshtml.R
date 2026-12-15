#' Format List to HTML <li> Items
#'
#' This function formats a list of items into HTML <li> elements. If `listtype` is provided, 
#' it collapses the list into a single string with the specified list type. The function supports 
#' adding links, attributes, descriptions, and headers to the list items.
#'
#' @param lst List of items to format.
#' @param link Optional vector of URLs for the items.
#' @param attr Optional string of attributes to add to the <a> tag.
#' @param description Optional vector of descriptions to add to the items.
#' @param listtype Optional string, if provided, collapses the list into a single string with the specified list type.
#' @param listattr Optional string of attributes to add to the list tag.
#' @param hdr Optional string, header to add before the list.
#' @param boldhdr Logical, if TRUE (default), the header will be bold.
#' @param li Optional string, the HTML tag to use for list items, default is "li".
#' @param a Optional string, the HTML tag to use for links, default is "a".
#' @param dash Optional string, the dash character to use in descriptions, default is "-".
#' @param active Optional string, the item to mark as active.
#'
#' @return String, the formatted HTML list.
#' @export
#'
#' @examples
#' items <- c("Item 1", "Item 2", "Item 3")
#' links <- c("http://example.com/1", "http://example.com/2", "http://example.com/3")
#' liformat(items, link = links, listtype = "ul")
liformat <- function(lst, link = NULL, attr = NULL, description = NULL, listtype = NULL, listattr = NULL, hdr = NULL, boldhdr = TRUE, li = "li", a = "a", dash = "-", active = NULL) {
  if (!is.null(listtype)) {
    if (listtype == "and") {
      n <- length(lst)
      if (n == 1) {
        return(lst)
      } else {
        return(paste(paste(lst[1:(n-1)], collapse = ", "), lst[n], sep = " and "))
      }
    } else if (nchar(listtype) == 1) {
      return(paste(lst, collapse = listtype))
    }
  }
  
  str <- if (!is.null(li)) paste0("<", li, "> ") else ""
  
  if (is.null(link)) {
    str <- paste0(str, lst)
  } else {
    if (is.null(attr)) {
      str <- paste0(str, "<", a, " href='", link, "'>", lst, "</", a, ">")
    } else {
      str <- paste0(str, "<", a, " href='", link, "' ", attr, ">", lst, "</", a, ">")
    }
    
    if (!is.null(active)) {
      active <- which(lst == active)
    } else if (length(which(link == "")) == 1) {
      active <- which(link == "")
    }
  }
  
  if (!is.null(description)) {
    str <- paste0(str, " ", dash, " ", description)
  }
  
  if (!is.null(li)) {
    str <- paste0(str, "</", li, ">")
  }
  
  if (!is.null(active)) {
    str[active] <- gsub("class='nav-link", "aria-current='page' class='active nav-link", str[active])
  }
  
  if (!is.null(listtype)) {
    str <- paste(str, collapse = "\n")
    if (is.null(listattr)) {
      str <- paste0("\n\n<", listtype, ">\n", str, "\n</", listtype, ">")
    } else {
      str <- paste0("<", listtype, " ", listattr, ">\n", str, "\n</", listtype, ">")
    }
    if (!is.null(hdr)) {
      if (boldhdr) {
        str <- paste0("\n<b>", hdr, "</b>\n", str)
      } else {
        str <- paste0(hdr, "\n", str)
      }
    }
  }
  
  return(str)
}
#' Format Mode String
#'
#' Formats a mode string based on the specified format (`fmt`) argument.
#'
#' @param mode A string representing the mode, e.g., "NP_Neg".
#' @param fmt An integer indicating the desired format (default is -1):
#' if Original mode is "NP_Neg"
#'   - -1: Original mode
#'   -  0: NP-
#'   -  1: Normal Phase (NP) negative
#'   -  2: Normal Phase negative
#'   -  3: Normal Phase (NP)
#'   -  4: negative
#'   -  5: Normal Phase
#'   -  6: NP
#'   -  7: - NP
#'   -  8: -
#'   -  9: <li>Normal Phase negative</li>
#'   - 10: Normal Phase negative (NP-)
#' @param code Logical, if TRUE, wraps the return value in HTML <code> tags (default is FALSE).
#' @param pst Optional string or vector of strings to prepend and/or append to the mode.
#'
#' @return A formatted string based on the specified format.
#' @export
#'
#' @examples
#' modeformat("NP_Neg", fmt = 1)
#' modeformat("RP_Pos", fmt = 2, code = TRUE)
modeformat <- function(mode, fmt = -1, code = FALSE, pst = NULL) {
  if (!is.null(pst)) {
    if (length(pst) == 1) {
      mode <- paste(pst, mode, sep = "")
    } else {
      mode <- paste(pst[1], mode, pst[2], sep = "")
    }
  }
  if (code) {
    mode <- paste("<code>", mode, "</code>", sep = "")
  }
  
  formatted_mode <- switch(fmt + 2,  # fmt + 2 to make indexing 1-based
                           mode,  # fmt = -1
                           gsub('_Neg', '-', gsub("_Pos", "+", mode)),  # fmt = 0
                           gsub('NP', 'Normal Phase (NP)', gsub("RP", "Reversed Phase (RP)", gsub("_Neg", " negative", gsub("_Pos", " positive", mode)))),  # fmt = 1
                           gsub('NP', 'Normal Phase', gsub("RP", "Reversed Phase", gsub("_Neg", " negative", gsub("_Pos", " positive", mode)))),  # fmt = 2
                           gsub('NP', 'Normal Phase (NP)', gsub("RP", "Reversed Phase (RP)", gsub("_Neg", "", gsub("_Pos", "", mode)))),  # fmt = 3
                           gsub('NP', '', gsub("RP", "", gsub("_Neg", "negative", gsub("_Pos", "positive", mode)))),  # fmt = 4
                           gsub('NP', 'Normal Phase', gsub("RP", "Reversed Phase", gsub("_Neg", "", gsub("_Pos", "", mode)))),  # fmt = 5
                           gsub('_Neg', '', gsub("_Pos", "", mode)),  # fmt = 6
                           gsub('NP_Neg', '- NP', gsub("RP_Neg", "- RP", gsub("NP_Pos", '+ NP', gsub("RP_Pos", "+ RP", mode)))),  # fmt = 7
                           gsub('_Neg', '-', gsub("_Pos", "+", gsub('NP', '', gsub("RP", "", mode)))),  # fmt = 8
                           gsub('NP', '<li>Normal Phase', gsub("RP", "<li>Reversed Phase", gsub("_Neg", " negative</li>\n", gsub("_Pos", " positive</li>\n", mode)))),  # fmt = 9
                           gsub('NP_Neg', 'Normal Phase negative (NP-)', gsub("RP_Neg", "Reversed Phase negative (RP-)", gsub("NP_Pos", 'Normal Phase positive (NP+)', gsub("RP_Pos", "Reversed Phase positive (RP+)", mode))))  # fmt = 10
  )
  
  return(formatted_mode)
}

#' Replace Tag in HTML Template
#'
#' This function replaces a specified tag in an HTML template with a given string.
#' The HTML template can be provided as a file or as a string.
#'
#' @param file HTML template containing tags, can be a file (if fromfile==TRUE) or a string (if fromfile==FALSE).
#' @param tag The tag to replace, e.g., "TAG" in <!-- TAG -->default text<!-- TAG -->.
#' @param str The replacement string.
#' @param rmtags If TRUE, removes the tags after replacement.
#' @param fromfile If TRUE, replaces in file; if FALSE, returns a string containing the replacement.
#' @param replaceempty If FALSE, does not replace the tag when str is an empty string.
#'
#' @return Nothing if fromfile is TRUE, otherwise returns the modified string.
#' @export
#'
#' @examples
#' replacetag(file, tag = "TAG", str = "replacement")
replacetag <- function(file, tag, str, rmtags = FALSE, fromfile = TRUE, replaceempty = TRUE) {
  # nothing to replace: NULL, a zero-length value (e.g. format() of a time that
  # was never logged because the step was interrupted) or only NA
  noval <- is.null(str) || length(str) == 0 || all(is.na(str))
  if (fromfile) {
    if (noval) {
      return()
    }
    if (is.numeric(str)) {
      str <- as.character(str)
    }
    if (length(str) == 1 && nchar(str) == 0 && !replaceempty) {
      return()
    }
    tx <- readr::read_file(file)
  } else {
    tx <- file
    if (noval) {
      return(tx)
    }
    if (is.numeric(str)) {
      str <- as.character(str)
    }
    if (nchar(str) == 0 && !replaceempty) {
      return(tx)
    }
  }
  
  if (length(str) > 1) {
    str <- toString(str)
  }

  # a backslash in the replacement is an escape for stringr: keep it literal
  # (Windows paths in logged commands lost theirs)
  str <- gsub("\\", "\\\\", str, fixed = TRUE)

  pat <- paste0('(<!--\\s*', tag, '\\s*-->).*?(<!--\\s*', tag, '\\s*-->)')
  if (!rmtags) {
    tx2 <- stringr::str_replace_all(tx, pat, paste0("\\1", str, "\\2"))
  } else {
    tx2 <- stringr::str_replace_all(tx, pat, str)
  }
  
  if (fromfile) {
    readr::write_file(tx2, file = file)
  } else {
    return(tx2)
  }
}

#' writedatahtml - Create Home/Data/0_README.html inside the ENCORE sFSS
#' OBSELETE ??
#' @param pth A list of paths inside the ENCORE sFSS.
#'
writedatahtml <- function(pth) {
  load(pth$logging)
  templatename <- "data"
  fname <- "Data/0_README.html"
  datafile <- starthtmlfile("Data/0_README.html", templatename, pth, "Data")
  
  # PART 1 RESEARCH PROJECT summary
  replacetag(datafile,"PROJECTTITLE",logging$project$title,
             rmtags=TRUE)
  
  replacetag(datafile,"PROJECTGOAL",logging$project$goal,TRUE)
  replacetag(datafile,"PROJECTDESIGN", logging$project$design,TRUE)
  
  str <- paste("<a href=\"mailto:",logging$project$researcher,"\">",
               logging$project$researcher,"</a>",sep='')
  replacetag(datafile,"RESEARCHER",str,TRUE)
  
  str <- paste("<a href=\"mailto:",logging$project$responsible,"\">",
               logging$project$responsible,"</a>",sep='')
  replacetag(datafile,"RESPONSIBLERESEARCHER",str,TRUE)
  
  # PART 2 TECHNICAL PART
  if("instrument" %in% names(logging)) {
    replacetag(datafile,"INSTRUMENT",logging$instrument$model,TRUE)
    replacetag(datafile,"MANUFACTURER",logging$instrument$manufacturer,TRUE)
  }
  
  # PART 3 DATASET / NO FILTER STATS PART
  
  samplelist <- readsamplelists(pth)
  replacetag(datafile,"SCANMODES",
             paste(unique(samplelist$Scanmode),collapse = " and "),
             rmtags = TRUE, fromfile = FALSE)
  replacetag(datafile,"PHASES",
             paste(modeformat(unique(samplelist$Phase),3),
                   collapse = " and "),
             rmtags = TRUE, fromfile = FALSE)
  
  replacetag(datafile,"DATASET",
             mealist.html(samplelist,
                          startline = "The complete dataset consists of ",
                          caption = paste("Table 1: ",logging$project$title,
                                          " LC-MS lipidomics dataset without filters",sep="")),
             rmtags=TRUE)
  
  
  if("samplelists" %in% names(logging$data)) {
    samplst <- paste("Meta",logging$data$samplelists,sep="/")
    
    descr <- NULL
    for(lst in logging$data$samplelists) {
      formatmodes <-logging$data$samplelist %>%
        dplyr::filter(csv==lst) %>%
        dplyr::distinct(Mode)
      
      descr <- c(descr, paste("Sample List:",  paste(modeformat(formatmodes$Mode,0),collapse = ", ")))
    }
    lst <- liformat(logging$data$samplelists,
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
    replacetag(datafile,"METADATA",
               lst,TRUE)
    
  }
  
  # raw data
  datapresent <- list.files(path = paste(pth$data,"/Raw/",sep=""),pattern = "*.RAW|raw")
  
  if(length(datapresent)==0) {
    str <- "<br>Directory is empty<br>\n<div class='container'>\n"
    if("msconvert" %in% names(logging)) {
      if("rawdir" %in% names(logging$msconvert)) {
        datapresent <- paste(logging$msconvert$rawdir,"\\",samplelist$File.Name,
                             ".RAW",sep="")
        
      }
    }
    if(all(file.exists(datapresent))) {
      str <- paste(str,"Data is stored in: <b>",
                   gsub("\\\\","/",logging$msconvert$rawdir),"/</b>",sep="")
    } else {
      str <- paste(str,"Raw Data not found in original paths")
    }
  }
  
  # RAW
  if(all(file.exists(datapresent))) {
    datapresent <- gsub("\\\\","/",datapresent)
    str <- paste(str, "<details>\n<summary>Files</summary>\n",
                 liformat( paste(samplelist$File.Name,
                                 ".RAW",sep=""),
                           link=paste("file://",datapresent,sep=""),
                           listtype = "ul"),
                 #                 gsub(",","\n",
                 #                 toString(paste(samplelist$File.Name,
                 #                         ".RAW",sep=""))),
                 "</details>\n</div><br>")
  }
  replacetag(datafile,"RAWDATA",str)
  
  
  # Processed
  processed <- list.files(path = paste(pth$data,"/processed/",sep=""),
                          pattern = "*.mzxml|mzXML",recursive = TRUE)
  if(length(processed)==0) {
    str <- "<br>Directory is empty<br>\n"
  } else {
    str <-  paste("<details>\n<summary>Files</summary>\n",
                  liformat(processed,link = paste("file://",processed,sep=""),listtype="ul"),
                  "</details><br>")
  }
  replacetag(datafile,"PROCESSEDDATA",str)
  
}


#' Generate HTML Table for Sample List
#'
#' This function creates a compact HTML table from a given sample list.
#'
#' @param samplelist Data frame containing the sample list.
#' @param startline String to replace the default "The dataset consists of ".
#' @param caption String for the table caption.
#' @param oncard Logical or string. If FALSE, HTML will not be on a Bootstrap card. If a string, it will be the card title.
#' @param showtable Logical. If TRUE, shows the mode table.
#' @param badge String. Includes a badge for active filters.
#' @param modeinfo Logical. If TRUE, includes number of measurements, number of modes, and modes from startline.
#'
#' @return String containing the filled-in "dataset.html" or "dataset_oncard.html" template.
#' @export
#'
#' @examples
#' mealist.html(samplelist)
mealist.html <- function(samplelist,
                         startline = "The dataset consists of ",
                         caption = NULL, oncard = FALSE,
                         showtable = TRUE, badge = NULL,
                         modeinfo = TRUE) {
  # Load the appropriate HTML template
  if (oncard == FALSE) {
    if (modeinfo == TRUE) {
      datablock <- readr::read_file(paste0(pth$htmlconf, "/dataset.html"))
    } else {
      datablock <- readr::read_file(paste0(pth$htmlconf, "/dataset_nomode.html"))
    }
  } else {
    datablock <- readr::read_file(paste0(pth$htmlconf, "/dataset_oncard.html"))
    datablock <- replacetag(datablock, "CARDHEADER", oncard, rmtags = TRUE, fromfile = FALSE)
  }
  
  # Replace placeholders in the template
  samplecount <- as.character(length(unique(samplelist$Sample.Name)))
  if (!is.null(startline)) {
    datablock <- replacetag(datablock, "STARTLINE", startline, rmtags = TRUE, fromfile = FALSE)
  }
  datablock <- replacetag(datablock, "SAMPLECOUNT", samplecount, rmtags = TRUE, fromfile = FALSE)
  datablock <- replacetag(datablock, "MEASUREMENTCOUNT", as.character(nrow(samplelist)), rmtags = TRUE, fromfile = FALSE)
  
  scanmodes <- paste(unique(samplelist$Scanmode), collapse = " and ")
  datablock <- replacetag(datablock, "SCANMODES", scanmodes, rmtags = TRUE, fromfile = FALSE)
  
  phases <- paste(modeformat(unique(samplelist$Phase), 3), collapse = " and ")
  datablock <- replacetag(datablock, "PHASES", phases, rmtags = TRUE, fromfile = FALSE)
  
  modes <- unique(samplelist$Mode)
  nmodes <- length(modes)
  datablock <- replacetag(datablock, "MODES", paste(modeformat(modes, 0), collapse = ", "), rmtags = TRUE, fromfile = FALSE)
  datablock <- replacetag(datablock, "MODECOUNT", as.character(nmodes), rmtags = TRUE, fromfile = FALSE)
  
  df <- unique(samplelist[, c("Sample.Name", "Comment")])
  tbl <- data.frame(table(df$Comment))
  datablock <- replacetag(datablock, "GROUPCOUNT", as.character(nrow(tbl)), rmtags = TRUE, fromfile = FALSE)
  
  if (!is.null(badge)) {
    datablock <- replacetag(datablock, "ACTIVEFILTERS", badge, rmtags = TRUE, fromfile = FALSE)
  }
  
  if (showtable == TRUE) {
    row.names(tbl) <- tbl$Var1
    for (mode in modes) {
      df_mode <- samplelist[samplelist$Mode == mode, ]
      tbl2 <- data.frame(table(df_mode$Comment))
      tbl[as.character(tbl2$Var1), mode] <- tbl2$Freq
    }
    names(tbl) <- c("Group", "Samples", modeformat(modes, 0))
    datablock <- replacetag(datablock, "SAMPLEGROUPS", as.htmltable(tbl, caption = caption), rmtags = TRUE, fromfile = FALSE)
  } else {
    datablock <- replacetag(datablock, "SAMPLEGROUPS", "", rmtags = TRUE, fromfile = FALSE, replaceempty = TRUE)
  }
  
  return(datablock)
}
#' Generate Filter Block HTML
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param filterpath Full path to "samplefilters.html". Default is `NULL`.
#' @param readmepath Path to "samplefilters.html" from Home. Default is `NULL`.
#'
#' @return Filled-in filter block as a string.
fillfilterblock <- function(pth,
                            filterpath = NULL,
                            readmepath = NULL) {
  print("*fillfilterblock*")
  print(readmepath)
  print(filterpath)
  load(pth$logging)
  
  # Set default paths if not provided
  if (is.null(filterpath)) {
    filterpath <- pth$data$meta
  }
  if (is.null(readmepath)) {
    readmepath <- pth$data
  }
  
  # Read the HTML template for the filter block
  filterblock <- read_file(file.path(pth$htmlconf, "samplefilters.html"))
  rel <- relativepaths(pth, readmepath)
  
  # Replace the IMGREMOVE tag with an image link
  filterblock <- replacetag(filterblock, "IMGREMOVE",
                            imglink("ignore.png", rel$img, caption = "Example 'samplefilters.tsv'"),
                            TRUE, fromfile = FALSE)
  
  # Get dataset without filters applied
  samplelist <- readsamplelists(pth)
  filterblock <- replacetag(filterblock, "DATASET",
                            mealist.html(samplelist,
                                         startline = paste("The", logging$project$title,
                                                           "(see <code>Home/Data/0_README.html</code>)",
                                                           "dataset consists of"),
                                         showtable = FALSE,
                                         badge = NULL),
                            rmtags = TRUE, fromfile = FALSE)
  
  # Replace the FILTERFILE tag with the relative path to the filter file
  filterblock <- replacetag(filterblock, "FILTERFILE",
                            getrelpath(readmepath, file.path(filterpath, 'samplefilters.tsv')),
                            rmtags = TRUE, fromfile = FALSE)
  
  # Read sample filters and apply them
  samplefilters <- readsamplefilters(filepath = filterpath)
  samplelist <- readsamplelists(pth, samplefilters)
  badge <- ""
  
  if (!is.null(samplefilters)) {
    load(pth$logging)
    if ("data" %in% names(logging) && "removed" %in% names(logging$data)) {
      if (nrow(logging$data$removed) > 0) {
        badge <- sprintf("<span class='badge rounded-pill text-bg-dark'>%d measurements removed</span>",
                         nrow(logging$data$removed))
        print(badge)
      }
    }
    
    # Replace missing or empty descriptions with "sample(s) ignored"
    samplefilters$description[is.na(samplefilters$description) | samplefilters$description == ''] <- "sample(s) ignored"
    filterblock <- replacetag(filterblock, 'SAMPLEFILTERS',
                              liformat(paste(samplefilters$variable,
                                             ' [<code>', samplefilters$value, '</code>]', sep = ""),
                                       description = samplefilters$description,
                                       listtype = "ul", dash = "&mdash;"),
                              TRUE, fromfile = FALSE)
  }
  
  if (!is.null(samplelist)) {
    filterblock <- replacetag(filterblock, 'FILTEREDSET',
                              mealist.html(samplelist,
                                           startline = "The dataset that enters preprocessing consists of",
                                           caption = paste("Table 1: ", logging$project$title,
                                                           " LC-MS lipidomics dataset after applying filters",
                                                           " &mdash; ", badge, sep = "")),
                              rmtags = TRUE, fromfile = FALSE)
  }
  
  return(filterblock)
}


#' Generate HTML Summary for XCMS Data
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#'
#' @return Updated path list.
writexcmsdatahtml <- function(pth) {
  load(pth$logging)
  templatename <- "data"
  fname <- "Data/0_README.html"
  readmepath <- "Processing/PreProcessing/Data/0_README.html"
  
  datafile <- starthtmlfile(readmepath, templatename, pth,
                            activate = c("PreProcessing", "Data"), processing = "Pipeline")
  
  # Replace PROJECTTITLE and FILTERBLOCK tags in the HTML template
  datafile <- replacetag(datafile, "PROJECTTITLE", logging$project$title, rmtags = TRUE)
  datafile <- replacetag(datafile, "FILTERBLOCK", fillfilterblock(pth, filterpath = pth$data$meta, readmepath), rmtags = TRUE)
  
  return(pth)
}
#' Create and fill in "README" from a template
#'
#' @param directory Directory where the README file will be created.
#' @param pth List with directory paths inside ENCORE sFSS.
#' @param verbose If TRUE, prints extra information (default is FALSE).
#' @param filename Name of the README file (default is "0_README.html").
#' @param rfilename Script for filling in the README file (default is "fillreadme.R").
#' @param subs Options for when the template is used for multiple files (e.g., c("NP_Pos", "NP_Neg", "RP_Pos", "NP_Neg")).
#'             basename(directory) should be an element of subs.
#' @param colwidth Graphics output column width as a percentage (e.g 50 => 2 columns)
#'                 default is NULL (read configuration file).
#' @param nav Navigation menu template (default is "navdefault.html").
#' @param makedir If TRUE, creates the directory if it does not exist (default is TRUE).
#'
#' @return Filename including the full path.
startreadme <- function(directory, pth, verbose = FALSE,
                        filename = "0_README.html",
                        rfilename = "fillreadme.R",
                        subs = NULL,
                        colwidth = NULL, nav = "navdefault", makedir = TRUE) {
  # Determine paths for the output file and the template
  htmlfile <- if (directory == "Home") {
    file.path(pth$root, filename)
  } else {
    if (makedir) {
      folder <- file.path(pth$root, directory)
      if (!dir.exists(folder)) {
        dir.create(folder, recursive = TRUE)
      }
    }
    file.path(pth$root, directory, filename)
  }
  
  from <- if (is.null(subs) && directory != "Home") {
    file.path(pth$htmlconf, "Home", directory, filename)
  } else if(directory == "Home") {
    paste(pth$htmlconf,directory,filename,sep='/')
  } else {
    dirparts <- strsplit(directory, "/")[[1]]
    sub <- tail(dirparts, 1)
    file.path(pth$htmlconf, "Home", paste(c(head(dirparts, -1), "subdirs", filename), collapse = "/"))
  }
  
  #  from <- if (is.null(subs)) {
  #    file.path(pth$htmlconf, "Home", directory, filename)
  #  } else {
  #    dirparts <- strsplit(directory, "/")[[1]]
  #    sub <- tail(dirparts, 1)
  #    file.path(pth$htmlconf, "Home", paste(c(head(dirparts, -1), "subdirs", filename), collapse = "/"))
  #  }
  
  if (verbose) {
    message("Init HTML: ", htmlfile)
    message("From Template: ", from)
  }
  
  rfile <- file.path(dirname(from), rfilename)
  
  # Read the body from the template
  body <- read_file(from)
  
  # Prepare the header
  activate <- strsplit(directory, '/')[[1]]
  if (activate[1] == "Processing") {
    activate <- activate[-1]
    if (length(activate) == 1) {
      activate <- c(activate, "Introduction")
    }
    activate <- activate[1:2]
  }
  if (activate[length(activate)] == "0_SoftwareEnvironment") {
    activate[length(activate)] <- "Software Environment"
  }
  header <- fillheaderblock(htmlfile, pth = pth, activate = activate, nav = nav,
                            colwidth = colwidth, verbose = verbose)
  
  # Prepare the footer
  footer <- read_file(file.path(pth$htmlconf, "footer.html"))
  curyear <- format(Sys.Date(), "%Y")
  if (curyear != "2024") {
    curyear <- paste0("-", curyear)
  } else {
    curyear <- ""
  }
  footer <- replacetag(footer, "YEAR", curyear, rmtags = TRUE, fromfile = FALSE)
  footer <- replacetag(footer, "THISFILE",
                       file.path(pth$projectname, directory, filename),
                       rmtags = TRUE, fromfile = FALSE)
  
  # Write the combined content to the output file
  write_file(paste(header, body, footer, sep = "\n"), file = htmlfile)
  
  if (verbose) {
    message("Checking R file: ", rfile)
    message("Exists: ", file.exists(rfile))
  }
  
  # Source the R script to fill in the README, if it exists
  # an error in one page is reported and does not stop the pages after it
  if (file.exists(rfile)) {
    source(rfile)
    tryCatch({
      if (is.null(subs)) {
        fillreadme(htmlfile, pth)
      } else {
        fillreadme(htmlfile, pth, sub, subs)
      }
    }, error = function(e) {
      warning("startreadme: filling ", file.path(directory, filename),
              " stopped: ", conditionMessage(e), call. = FALSE, immediate. = TRUE)
    })
  }

  # converted data format (mzML or mzXML), also in text that fillreadme added
  replacetag(htmlfile, "MSFORMAT", msformat(pth), rmtags = TRUE)

  return(htmlfile)
}

#' Log Modes to HTML
#'
#' This function generates an HTML block summarizing the log modes for a given process.
#'
#' @param logging A list containing logging information for different processes.
#' @param process The name of the process to summarize.
#' @param softwarefile The path to the software file (unused in this function).
#' @param pth A list of paths inside ENCORE sFSS.
#' @param ttl The title to display in the HTML block.
#'
#' @return A string containing the HTML block summarizing the log modes.
#' @export
#'
#' @examples
#' logging <- list(
#'   "ExampleProcess" = list(
#'     "mode_1" = list(os = "Windows", duration = 120, tstart = Sys.time(), tend = Sys.time() + 120),
#'     "mode_2" = list(os = "Windows", duration = 150, tstart = Sys.time() + 121, tend = Sys.time() + 271)
#'   )
#' )
#' pth <- list(htmlconf = "path/to/htmlconf")
#' logmodes(logging, "ExampleProcess", "path/to/softwarefile", pth, "Example Title")
logmodes <- function(logging, process, softwarefile, pth, ttl) {
  if (!process %in% names(logging)) {
    return("")
  }
  
  modes <- names(logging[[process]])[grep("_", names(logging[[process]]))]
  modesblock <- read_file(paste(pth$htmlconf, "/logmodes.html", sep = ""))
  
  if (logging[[process]][[modes[1]]]$os == "Windows") {
    modesblock <- replacetag(modesblock, "OSCOLOR", "primary", rmtags = TRUE, fromfile = FALSE)
  } else {
    modesblock <- replacetag(modesblock, "OSCOLOR", "success", rmtags = TRUE, fromfile = FALSE)
  }
  
  str <- ""

  # a mode whose run was interrupted has a tstart but no tend/duration
  for (mode in modes) {
    duration <- logging[[process]][[mode]]$duration
    str <- paste(str, mode, "-",
                 fmtduration(duration), "\n")
  }

  modesblock <- replacetag(modesblock, "STEPS", str, rmtags = TRUE, fromfile = FALSE)
  modesstart <- logging[[process]][[modes[1]]]$tstart
  modesblock <- replacetag(modesblock, "MODESTITLE", ttl, rmtags = TRUE, fromfile = FALSE)
  modesblock <- replacetag(modesblock, "MODESSTART", format(modesstart), rmtags = TRUE, fromfile = FALSE)

  modesend <- logging[[process]][[tail(modes, n = 1)]]$tend
  if (is.null(modesend)) {
    modesblock <- replacetag(modesblock, "MODESEND", "not finished", rmtags = TRUE, fromfile = FALSE)
    modesblock <- replacetag(modesblock, "MODESDURATION", "not finished", rmtags = TRUE, fromfile = FALSE)
  } else {
    modesblock <- replacetag(modesblock, "MODESEND", format(modesend), rmtags = TRUE, fromfile = FALSE)
    modesblock <- replacetag(modesblock, "MODESDURATION", fmtduration(difftime(modesend, modesstart)), rmtags = TRUE, fromfile = FALSE)
  }
  
  return(modesblock)
}
#' Generate HTML for a Logged Process
#'
#' This function generates an HTML block summarizing the details of a logged process.
#'
#' @param process A list containing logging information for a specific process.
#' @param pth A list of paths inside ENCORE sFSS.
#' @param ttl The title to display in the HTML block.
#'
#' @return A string containing the HTML block summarizing the logged process.
#' @export
#'
#' @examples
#' process <- list(
#'   os = "Windows",
#'   tstart = Sys.time(),
#'   tend = Sys.time() + 3600,
#'   duration = 3600,
#'   cmd = c("command1", "command2")
#' )
#' pth <- list(htmlconf = "path/to/htmlconf")
#' logprocess(process, pth, "Example Process")
logprocess <- function(process, pth, ttl) {
  modes <- names(process)[grep("_", names(process))]
  processblock <- if("cmd" %in% names(process))
    read_file(paste(pth$htmlconf, "/logprocesscmd.html", sep = ""))
  else
    read_file(paste(pth$htmlconf, "/logprocess.html", sep = ""))
  
  if (process$os == "Windows") {
    processblock <- replacetag(processblock, "OSCOLOR", "primary", rmtags = TRUE, fromfile = FALSE)
  } else {
    processblock <- replacetag(processblock, "OSCOLOR", "success", rmtags = TRUE, fromfile = FALSE)
  }
  
  processblock <- replacetag(processblock, "PROCESSNAME", ttl, rmtags = TRUE, fromfile = FALSE)
  processblock <- replacetag(processblock, "PROCESSSTART", format(process$tstart), rmtags = TRUE, fromfile = FALSE)
  processblock <- replacetag(processblock, "PROCESSEND", format(process$tend), rmtags = TRUE, fromfile = FALSE)
  processblock <- replacetag(processblock, "PROCESSDURATION", fmtduration(process$duration), rmtags = TRUE, fromfile = FALSE)
  if("cmd" %in% names(process)) {
    processcmd <- str_replace_all(toString(process$cmd), ",", "\n")
    processblock <- replacetag(processblock, "PROCESSCMD", processcmd, rmtags = TRUE, fromfile = FALSE)
  }
  
  return(processblock)
}


#' Format of the Converted Data
#'
#' "mzML" or "mzXML": taken from the files in Data/Processed, or, before any
#' conversion, from the msconvert flags in proteowizard.tsv (msconvert writes
#' mzML unless the flags contain --mzXML).
#'
#' @param pth A list of paths inside ENCORE sFSS.
#'
#' @return "mzML", "mzXML", or "mzML/mzXML" when both are present.
#' @noRd
msformat <- function(pth) {
  files <- list.files(pth$data$processed, pattern = "\\.(mzML|mzXML)$",
                      recursive = TRUE, ignore.case = TRUE)
  ext <- unique(tolower(tools::file_ext(files)))
  if (length(ext) == 0) {
    pw <- tryCatch(lipidomics_settings("proteowizard.tsv", filepath = pth$pipeline$settings,
                                       as.list = TRUE),
                   error = function(e) NULL)
    ext <- if (!is.null(pw$flags) && grepl("--mzXML", pw$flags, fixed = TRUE)) "mzxml" else "mzml"
  }
  paste(c(mzml = "mzML", mzxml = "mzXML")[sort(ext)], collapse = "/")
}

#' Generate HTML for XCMS Process Logging
#'
#' This function generates an HTML block summarizing the details of the XCMS process logging.
#'
#' @param xcms A list containing logging information for the XCMS process.
#' @param softwarefile The software file associated with the process (currently unused).
#' @param pth A list of paths inside ENCORE sFSS.
#'
#' @return A string containing the HTML block summarizing the XCMS process logging.
#' @export
#'
#' @examples
#' xcms <- list(
#'   os = "Windows",
#'   mode1 = list(
#'     s1_step1 = list(duration = 120, tstart = Sys.time(), tend = Sys.time() + 120),
#'     s2_step2 = list(duration = 150, tstart = Sys.time(), tend = Sys.time() + 150)
#'   ),
#'   mode2 = list(
#'     s1_step1 = list(duration = 200, tstart = Sys.time(), tend = Sys.time() + 200),
#'     s2_step2 = list(duration = 180, tstart = Sys.time(), tend = Sys.time() + 180)
#'   )
#' )
#' pth <- list(htmlconf = "path/to/htmlconf")
#' logxcms(xcms, "softwarefile", pth)
logxcms <- function(xcms, softwarefile, pth) {
  xcmsblock <- read_file(paste(pth$htmlconf, "/xcms.html", sep = ""))
  
  # Set the OS color
  os_color <- if (xcms$os == "Windows") "primary" else "success"
  xcmsblock <- replacetag(xcmsblock, "OSCOLOR", os_color, rmtags = TRUE, fromfile = FALSE)
  
  modes <- names(xcms)[grep("_", names(xcms))]
  # label by step name, so a step that did not run (e.g. no retention time
  # correction) does not shift the labels of the steps after it
  labs <- c(s1_findpeaks = "1. Find Peaks",
            s2_retcor = "2. Retention Time Correction",
            s3_grouppeaks = "3. Peak Grouping",
            s4_fillpeaks = "4. Peak Filling",
            s5_reporttab = "5. Create List")

  str <- ""

  for (mode in modes) {
    str <- paste(str, mode, "\n", sep = "")
    steps <- names(xcms[[mode]])[grep("s\\d_", names(xcms[[mode]]))]
    shown <- steps
    # a retention time correction that was switched off is shown as such
    if (isFALSE(xcms[[mode]]$rtcorr) && !"s2_retcor" %in% steps) {
      shown <- sort(c(steps, "s2_retcor"))
    }
    for (step in shown) {
      lab <- if (step %in% names(labs)) labs[[step]] else step
      dur <- if (step %in% steps) fmtduration(xcms[[mode]][[step]]$duration) else "not run (rtcorr is FALSE)"
      str <- paste(str, lab, "-", dur, "\n")
    }
  }
  
  xcmsblock <- replacetag(xcmsblock, "STEPS", str, rmtags = TRUE, fromfile = FALSE)
  
  xcmsstart <- xcms[[modes[1]]][[steps[1]]]$tstart
  xcmsblock <- replacetag(xcmsblock, "XCMSSTART", format(xcmsstart), rmtags = TRUE, fromfile = FALSE)
  
  xcmsend <- xcms[[tail(modes, n = 1)]][[tail(steps, n = 1)]]$tend
  xcmsblock <- replacetag(xcmsblock, "XCMSEND", format(xcmsend), rmtags = TRUE, fromfile = FALSE)
  
  xcmsblock <- replacetag(xcmsblock, "XCMSDURATION", fmtduration(difftime(xcmsend, xcmsstart)), rmtags = TRUE, fromfile = FALSE)
  
  return(xcmsblock)
}
#' Generate HTML Link to an Image
#'
#' This function creates an HTML string for a clickable image link with optional caption and CSS class.
#'
#' @param img The image filename.
#' @param imgpath Optional. The path to the image directory. Default is NULL.
#' @param width Optional. The width of the image as a percentage. Default is NULL.
#' @param caption Optional. The caption for the image. Default is NULL.
#' @param cls Optional. The CSS class for the image. Default is 'figure-img img-fluid rounded'.
#'
#' @return A string containing the HTML link to the image.
#' @export
#'
#' @examples
#' imglink("example.jpg")
#' imglink("example.jpg", imgpath = "images", width = 50, caption = "Example Image")
imglink <- function(img, imgpath = NULL, width = NULL, caption = NULL, cls = 'figure-img img-fluid rounded') {
  # Construct the full image path if imgpath is provided
  if (!is.null(imgpath)) {
    img <- paste(imgpath, img, sep = '/')
  }
  
  # Create the image HTML string with optional width
  if (is.null(width)) {
    str <- sprintf("\n<br>\n<a href='%s'><img class='%s' src='%s'></a>", img, cls, img)
  } else {
    str <- sprintf("\n<br>\n<a href='%s'><img class='%s' src='%s' width='%d%%'></a>", img, cls, img, width)
  }
  
  # Wrap the image in a figure with optional caption
  if (!is.null(caption)) {
    str <- sprintf("<div class='text-center'>\n<figure class='figure'>\n%s\n<figcaption class='figure-caption'>%s</figcaption>\n</figure>\n</div>\n", str, caption)
  } else {
    str <- sprintf("<figure class='figure'>\n%s\n</figure>\n<br>\n", str)
  }
  
  return(str)
}

#' Fill a Summary Card with Content
#'
#' This function reads a summary card HTML template, replaces placeholders with the provided title, body, and classes, and returns the formatted HTML string.
#'
#' @param pth A list containing paths used in the ENCORE sFSS environment.
#' @param ttl The title for the summary card.
#' @param body The body content for the summary card.
#' @param ttlclass Optional. The CSS class for the title. Default is an empty string.
#' @param bodyclass Optional. The CSS class for the body. Default is an empty string.
#' @param cardclass Optional. The CSS class for the card. Default is an empty string.
#'
#' @return A string containing the HTML for the summary card with the provided content and classes.
#' @export
#'
#' @examples
#' fillsummarycard(pth, "Card Title", "This is the body of the card.", "title-class", "body-class", "card-class")
fillsummarycard <- function(pth, ttl, body, ttlclass = "", bodyclass = "", cardclass = "") {
  # Read the HTML template for the summary card
  card <- read_file(paste(pth$htmlconf, "/summarycard.html", sep = ""))
  
  # Replace the TITLE placeholder in the template
  card <- replacetag(card, "TITLE", ttl, rmtags = TRUE, fromfile = FALSE)
  
  # Replace the BODY placeholder in the template
  card <- replacetag(card, "BODY", body, rmtags = TRUE, fromfile = FALSE)
  
  # Replace the CARDCLASS placeholder in the template, ensuring a default class of "card" if none is provided
  card <- replacetag(card, "CARDCLASS",
                     if (str_length(cardclass) == 0) "card" else paste("card", cardclass, sep = " "),
                     rmtags = TRUE, fromfile = FALSE)
  
  return(card)
}
#' Write Software Environment Information to HTML
#'
#' This function generates an HTML file summarizing the software environment used in the ENCORE sFSS pipeline, including details about the operating system, software versions, and specific processing steps.
#'
#' @param pth A list containing paths used in the ENCORE sFSS environment.
#' @return None. This function writes an HTML file to the specified path.
#' @export
#'
#' @examples
#' writesoftware(pth)
writesoftware <- function(pth) {
  # Load logging data
  load(pth$logging)
  
  # Define template name and start HTML file
  templatename <- "software"
  softwarefile <- starthtmlfile("Processing/0_SoftwareEnvironment/0_README.html",
                                templatename, pth, "Software Environment")
  
  # Define operating systems to check
  oss <- c("Windows", "Linux")
  
  # Loop through each operating system
  for (os in oss) {
    if (os %in% names(logging)) {
      osblock <- read_file(paste(pth$htmlconf, "/os.html", sep = ""))
      
      # Set color based on operating system
      osblock <- replacetag(osblock, "OSCOLOR", ifelse(os == "Windows", "primary", "success"), rmtags = TRUE, fromfile = FALSE)
      
      # Replace placeholders with actual data
      osblock <- replacetag(osblock, "OS", os, rmtags = TRUE, fromfile = FALSE)
      
      if (logging[[os]]$session$platform$ui == "RStudio") {
        osblock <- replacetag(osblock, "RSTUDIO", rmtags = TRUE, "/RStudio", fromfile = FALSE)
      }
      
      osblock <- replacetag(osblock, "RELEASE", logging[[os]]$version, rmtags = TRUE, fromfile = FALSE)
      osblock <- replacetag(osblock, "COMPUTER", logging[[os]]$nodename, rmtags = TRUE, fromfile = FALSE)
      osblock <- replacetag(osblock, "RELEASE", logging[[os]]$machine, rmtags = TRUE, fromfile = FALSE)
      osblock <- replacetag(osblock, "ARCHITECTURE", logging[[os]]$release, rmtags = TRUE, fromfile = FALSE)
      
      session_info <- str_replace_all(toString(capture.output(print(logging[[os]]$session))), ",", ",\n")
      osblock <- replacetag(osblock, "SESSION", rmtags = TRUE, session_info, fromfile = FALSE)
      
      # Add ProteoWizard information if applicable
      if ("msconvert" %in% names(logging) && "proteowizard" %in% names(logging) && logging$msconvert$os == os) {
        pwblock <- read_file(paste(pth$htmlconf, "/proteowizard.html", sep = ""))
        pwblock <- replacetag(pwblock, "PWRELEASE", logging$proteowizard$release, fromfile = FALSE)
        pwblock <- replacetag(pwblock, "PWBUILD", logging$proteowizard$build, fromfile = FALSE)
        pwblock <- replacetag(pwblock, "PWRUN", paste(logging$msconvert$command, collapse = "\n"), fromfile = FALSE)
        
        osblock <- replacetag(osblock, "PROTEOWIZARD", pwblock, rmtags = FALSE, fromfile = FALSE)
      }
      
      replacetag(softwarefile, toupper(os), osblock, rmtags = FALSE, fromfile = TRUE)
    }
  }
  
  # Add Git information
  replacetag(softwarefile, "GITREMOTE", logging$git$remote, rmtags = TRUE, fromfile = TRUE)
  git_log_formatted <- str_replace_all(toString(logging$git$log), ",", "\n")
  replacetag(softwarefile, "GITLOG", git_log_formatted, rmtags = FALSE, fromfile = TRUE)
  
  git_commit_info <- paste(gsub("commit ", "", logging$git$log[1]), " (", gsub("Date:   ", "", logging$git$log[3]), ")", sep = "")
  replacetag(softwarefile, "GITCOMMIT", git_commit_info, rmtags = FALSE, fromfile = TRUE)
  
  # ProteoWizard information
  replacetag(softwarefile, "PWRELEASE", logging$proteowizard$release)
  replacetag(softwarefile, "PWBUILD", logging$proteowizard$build)
  replacetag(softwarefile, "PWRUN", paste(logging$msconvert$command))
  
  # Log processing steps
  replacetag(softwarefile, "TICS", logmodes(logging, "tics", softwarefile, pth, "Create TIC Plots"), replaceempty = FALSE)
  replacetag(softwarefile, "ISS", logmodes(logging, "iss", softwarefile, pth, "Create IS Plots"), replaceempty = FALSE)
  
  if ("xcms" %in% names(logging)) {
    replacetag(softwarefile, "XCMS", logxcms(logging$xcms, softwarefile, pth))
  }
  
  # Set root path for relative links
  replacetag(softwarefile, "ROOTPATH", "../../", rmtags = TRUE)
}
#' Convert Data Frame to HTML Table
#'
#' This function converts a data frame to an HTML table. It includes options for adding headers, CSS classes, captions, and handling rowspan.
#'
#' @param df A data frame to be converted to an HTML table.
#' @param header A logical value or character vector indicating the table headers. If TRUE, uses the names of the data frame columns. If a character vector, uses the specified headers.
#' @param tblclass A character string specifying the CSS class for the table. Default is 'table table-sm'.
#' @param caption A character string specifying the caption for the table. Default is NULL.
#' @param rowspan A character string specifying the column for which rowspan should be applied. Default is NULL.
#' @return A character string containing the HTML representation of the table.
#' @export
#'
#' @examples
#' df <- data.frame(Name = c("John", "Jane", "Doe"), Age = c(23, 25, 28))
#' cat(as.htmltable(df))
as.htmltable <- function(df, header = TRUE, tblclass = 'table table-sm',
                         caption = NULL, rowspan = NULL) {
  # Initialize the table with the specified CSS class
  str <- paste('<table class="', tblclass, '">\n', sep = '')
  
  # Add caption if provided
  if (!is.null(caption)) {
    str <- paste(str, '<caption>', caption, '</caption>\n', sep = '')
  }
  
  # Add table headers
  if (is.character(header)) {
    str <- paste(str, '<thead>\n<tr>\n<th scope="col">',
                 paste(header, collapse = '</th>\n<th scope="col">'),
                 '</th>\n</tr>\n</thead>\n', sep = '')
  } else if (header == TRUE) {
    str <- paste(str, '<thead>\n<tr>\n<th scope="col">',
                 paste(names(df), collapse = '</th>\n<th scope="col">'),
                 '</th>\n</tr>\n</thead>\n', sep = '')
  }
  
  # Add table body
  if (is.null(rowspan)) {
    str <- paste(str, '<tbody>\n',
                 paste(apply(df, 1, function(row) paste('<tr>\n<td>', paste(row, collapse = '</td>\n<td>'), '</td>\n</tr>\n', sep = '')), collapse = ''),
                 '</tbody>\n</table>\n', sep = '')
  } else {
    tbl <- table(df[[rowspan]])
    idx <- 1
    idxcols <- names(df) != rowspan
    rowstr <- ""
    
    for (name in names(tbl)) {
      rowstr <- paste(rowstr,
                      sprintf('<tr>\n<td rowspan="%d">%s</td>\n</tr>\n', tbl[[name]], paste(df[idx, ], collapse = '</td>\n<td>')),
                      sep = '')
      idx <- idx + 1
      
      for (jdx in 2:tbl[[name]]) {
        rowstr <- paste(rowstr,
                        paste('<tr>\n<td>', paste(df[idx, idxcols], collapse = '</td>\n<td>'), '</td>\n</tr>\n', sep = ''),
                        sep = '')
        idx <- idx + 1
      }
    }
    
    str <- paste(str, '<tbody>\n', rowstr, '</tbody>\n</table>\n', sep = '')
  }
  
  # Remove NA values from the table
  str <- gsub("<td>NA<", "<td><", str)
  
  return(str)
}
#' Set Title Block for HTML File
#'
#' This function generates and returns a title block string for an HTML file.
#' It includes the title and favicon based on the provided file path, project name, and optional subject.
#'
#' @param file A string representing the file name for which the title block is being set.
#' @param pth A list containing paths and other configuration details, including `projectname`, `htmlconf`, and `img`.
#' @param subject An optional string representing the subject to be appended to the project name in the title.
#'                Defaults to `NULL`, which means only the project name will be used.
#' @param favicon An optional string representing the favicon file name. Defaults to "biolab.png".
#' @param verbose A boolean indicating whether to print verbose output for debugging purposes. Defaults to `FALSE`.
#'
#' @return A string representing the filled-in title block.
#'
#' @examples
#' pth <- list(projectname = "My_Project", htmlconf = "path/to/html/config", img = "path/to/images")
#' titleblock <- settitle("index.html", pth, subject = "Overview", favicon = "custom_icon.png", verbose = TRUE)
#' cat(titleblock)
#'
#' @export
settitle <- function(file, pth, subject = NULL, favicon = NULL, verbose = FALSE) {
  
  # Verbose output
  if (verbose) {
    message("settitle start")
    message("File: ", file)
  }
  
  # Determine relative paths
  relpth <- relativepaths(pth, file)
  
  # Set default favicon if not provided
  if (is.null(favicon)) {
    favicon <- "biolab.png"
  }
  
  # Generate the title
  if (is.null(subject)) {
    title <- gsub("_", " ", pth$projectname)
  } else {
    title <- paste(gsub("_", " ", pth$projectname), subject, sep = " &mdash; ")
  }
  
  # Construct favicon path
  favicon <- file.path(relpth$img, favicon)
  
  # Read the title block template
  titleblock <- read_file(file.path(pth$htmlconf, "title.html"))
  
  # Replace TITLE and FAVICON placeholders in the title block
  titleblock <- replacetag(titleblock, "TITLE", title, rmtags = TRUE, fromfile = FALSE)
  titleblock <- replacetag(titleblock, "FAVICON", favicon, rmtags = TRUE, fromfile = FALSE)
  
  return(titleblock)
}

#' Returns filled in Header as a HTML String
#'
#' @param file README file with path.
#' @param pth List of paths inside ENCORE sFSS.
#' @param activate Which menu items to activate.
#' @param nav Navigation file (default is "navdefault").
#' @param subject Subject within the processing directory (e.g., "Introduction", "Data", "Results", etc.).
#' @param favicon Icon to use in the browser tab.
#' @param colwidth Graphics output column width (e.g 50 => 2 columns) default is NULL (read configuration file).
#' @param verbose A boolean indicating whether to print verbose output for debugging purposes. Defaults to `FALSE`.
#'
#' @return Filled header block as a HTML string.
#' @export
fillheaderblock <- function(file, pth, activate, nav = "navdefault",
                            subject = NULL, favicon = NULL,
                            colwidth = NULL, verbose = FALSE) {
  
  if(is.null(colwidth)) {
    columnopts <- lipidomics_settings0("outputformatting.tsv",
                                       filepath = pth$pipeline$settings, as.list = TRUE)
    colwidth <- 100/columnopts$figcolumns
  }
  
  # Calculate relative paths based on the provided file and path list
  relpth <- relativepaths(pth, file)
  
  # Read the header template file
  header_template_path <- file.path(pth$htmlconf, "header.html")
  if (!file.exists(header_template_path)) {
    stop("Header template file not found: ", header_template_path)
  }
  headerblock <- read_file(header_template_path)
  
  # Replace NAVBAR placeholder with the filled navigation block
  navbar_content <- fillnavblock(pth, activate, nav = nav, rootpath = relpth$root)
  headerblock <- replacetag(headerblock, "NAVBAR", navbar_content, rmtags = TRUE, fromfile = FALSE)
  
  # Replace PROJECT placeholder with the project name, spaces instead of underscores
  project_name <- gsub("_", " ", pth$projectname)
  headerblock <- replacetag(headerblock, "PROJECT", project_name, rmtags = TRUE, fromfile = FALSE)
  
  # If subject is NULL, use the last item in activate
  if (is.null(subject) && !is.null(activate)) {
    subject <- activate[length(activate)]
  }
  
  # Replace TITLEBLOCK placeholder with the title block
  titleblock_content <- settitle(file, pth, subject = subject, favicon = favicon, verbose = verbose)
  headerblock <- replacetag(headerblock, "TITLEBLOCK", titleblock_content, rmtags = TRUE, fromfile = FALSE)
  
  # Convert colwidth to character and replace WIDTH placeholder
  colwidth_str <- as.character(colwidth)
  headerblock <- replacetag(headerblock, "WIDTH", colwidth_str, rmtags = TRUE, fromfile = FALSE)
  
  return(headerblock)
}
#' Fill Navigation Block with HTML Content
#'
#' @param pth List of paths inside ENCORE sFSS.
#' @param activate Which menu items to activate.
#' @param nav Navigation file (default is "navdefault").
#' @param rootpath Relative path from current HTML "file" to root.
#'
#' @return Filled navigation block as a HTML string.
#' @export
fillnavblock <- function(pth, activate, nav = "navdefault", rootpath = NULL) {
  # Read the navigation template file
  nav_template_path <- file.path(pth$htmlconf, paste0(nav, ".html"))
  if (!file.exists(nav_template_path)) {
    stop("Navigation template file not found: ", nav_template_path)
  }
  navblock <- read_file(nav_template_path)
  
  # Define initial directories for processing
  startdirs <- c("Pipeline", "PreProcessing", "Annotation")
  
  # Get list of processing directories excluding some specific ones
  processingdirs <- setdiff(
    list.dirs(pth$Processing, recursive = FALSE, full.names = FALSE),
    c("0_SoftwareEnvironment", "Dashboard", startdirs)
  )

  # Ensure that start directories are included if they exist
  idx <- dir.exists(file.path(pth$Processing, startdirs))
  processingdirs <- c(startdirs[idx], processingdirs)

  # Fill processing navigation content; the Dashboard menu comes after the Lipids Pipeline
  processing_nav_content <- ""
  for (processing in processingdirs) {
    processing_nav_content <- paste(
      processing_nav_content,
      fillprocessingnav(processing, pth, activate = activate, rootpath = rootpath)
    )
    if (processing == "Pipeline") {
      processing_nav_content <- paste(
        processing_nav_content,
        filldashboardnav(pth, activate = activate, rootpath = rootpath)
      )
    }
  }
  navblock <- replacetag(navblock, "PROCESSINGNAVS", processing_nav_content, rmtags = TRUE, fromfile = FALSE)
  
  # Activate specified menu items
  if (!is.null(activate) && length(activate) == 1) {
    for (link in activate) {
      navblock <- activatelink(navblock, link)
    }
  }
  
  # Replace ROOTPATH and PROJECT placeholders if rootpath is provided
  if (!is.null(rootpath)) {
    navblock <- replacetag(navblock, "ROOTPATH", rootpath, rmtags = TRUE, fromfile = FALSE)
    navblock <- replacetag(navblock, "PROJECT", gsub("_", " ", pth$projectname), rmtags = TRUE, fromfile = FALSE)
    
    # Potentially add breadcrumbs functionality here in the future
    #      crumbs <-'<li class="breadcrumb-item">Home</li><li class="breadcrumb-item">Home</li>'
    #  parts <- str_split_1(file,'/')
    #  liformat(parts[1:(length(parts)-2)])
    #  lst <- c("Home",parts[1:(length(parts)-1)])
    #  links <- c(rootpath)
    #  navblock <- replacetag(navblock,"BREADCRUMBS",crumbs, rmtags=TRUE,
    #                           fromfile=FALSE)
    
  }
  
  return(navblock)
}

#' Activate a Link in HTML Navigation
#'
#' This function activates a link in the HTML navigation by adding the `active` class to the specified link. 
#' If a link is already activated, it will be deactivated first.
#'
#' @param tx HTML text content where the link needs to be activated.
#' @param tag The tag or text inside the link to be activated.
#'
#' @return Modified HTML text content with the specified link activated.
#'
#' @examples
#' html_content <- '<nav><a href="home.html">Home</a> <a href="about.html" class="menu-item">About</a> <a href="contact.html">Contact</a></nav>'
#' tag_to_activate <- "About"
#' modified_html_content <- activatelink(html_content, tag_to_activate)
#' print(modified_html_content)
#' tag_to_activate <- "Home"
#' modified_html_content2 <- activatelink(modified_html_content, tag_to_activate)
#' print(modified_html_content2)
#'
#' # Output:
#' # <nav><a href="home.html">Home</a> <a href="about.html" class="menu-item active">About</a> <a href="contact.html">Contact</a></nav>
#' # <nav><a href="home.html" class="active">Home</a> <a href="about.html" class="menu-item">About</a> <a href="contact.html">Contact</a></nav>
activatelink <- function(tx, tag) {
  # Deactivate any previously activated link
  tx <- str_replace_all(tx, "(<a[^>]*class=\"[^\"]*)\\s*active([^\"]*\")", "\\1\\2")
  
  # Construct the regex pattern to match the link with the specified tag
  pat <- paste0("(<a[^>]*)(>", tag, "</a>)")
  
  # Check if the anchor tag already has a class attribute
  if (grepl(paste0("<a[^>]*class=[\"'][^\"']*[\"'][^>]*>", tag, "</a>"), tx)) {
    # If class attribute exists, append 'active' to the existing class attribute
    tx2 <- str_replace(tx, paste0("(<a[^>]*class=[\"'])([^\"']*)([\"'][^>]*>", tag, "</a>)"), "\\1\\2 active\\3")
  } else {
    # If no class attribute, add class='active'
    tx2 <- str_replace(tx, pat, "\\1 class=\"active\"\\2")
  }
  
  return(tx2)
}


#' Convert File List to HTML
#'
#' This function converts a list of files in a specified directory into an HTML string. 
#' It allows filtering of files and directories and includes descriptions if available.
#'
#' @param filepath Path to the directory containing the files.
#' @param templatename Name of the template group used for filtering file descriptions.
#' @param from (Optional) A string pattern to replace in the file names.
#' @param to (Optional) A string pattern to replace `from` with in the file names.
#' @param ignore A string pattern of file names to ignore (default is "index.html").
#' @param dirfilter An integer to filter the list: 0 shows both files and directories, 1 shows files only, 2 shows directories only.
#' @param pth A list of paths inside the ENCORE sFSS.
#'
#' @return A string containing the HTML representation of the file list.
#'
#' @examples
#' # Assuming the directory "example_dir" contains some files and directories
#' html_output <- filelist2html("example_dir", "example_template")
#' cat(html_output)
#' 
#' # With replacement patterns
#' html_output <- filelist2html("example_dir", "example_template", from = "old", to = "new")
#' cat(html_output)
#'
#' # Ignoring certain files and showing directories only
#' html_output <- filelist2html("example_dir", "example_template", ignore = "index.html", dirfilter = 2)
#' cat(html_output)
filelist2html <- function(filepath, templatename,
                          from = NULL, to = NULL,
                          ignore = "index.html", dirfilter = 1, pth = NULL) {
  #  print(pth)
  fullfiles <- list.files(filepath, pattern = "*.*", full.names = TRUE)
  info <- file.info(fullfiles) %>% arrange(isdir) # directories at the end
  files <- basename(fullfiles)
  row.names(info) <- files
  if(is.null(pth)) {
    pth <- setpaths()
  }
  opts <- read.csv(file.path(pth$htmlconf,"files.tsv"),sep = "\t")
  opts <- opts %>% filter(group == templatename)
  
  if (nrow(opts) > 0) {
    row.names(opts) <- opts$name
    opts$file <- ""
    idx <- max(opts$order)
  } else {
    idx <- 0
  }
  datastr <- "    <li> <a href='%s' %s>%s</a> - %s</li>"
  notfound <- "    <li> <a href='%s'>%s</a> - %s</li>"
  str2init <- "\n      <h2>No description</h2>\n<ul>"
  str2 <- str2init
  str <- "\n"
  
  for (file in files) {
    if (!is.null(from) & !is.null(to)) {
      var <- gsub(to, from, file)
    } else {
      var <- file
    }
    if (var %in% ignore) {
      next
    }
    if (nrow(opts) > 0 && var %in% rownames(opts) && !is.na(opts[var, 'description'])) {
      opts[var, "file"] <- file
      if (opts[var, "link"] == '') {
        opts[var, "link"] = opts[var, "file"]
      }
    } else {
      idx <- idx + 1
      if (info[file, "isdir"] == TRUE) {
        hdr <- "Directories"
      } else {
        hdr <- "Unlisted"
      }
      if (nrow(opts) > 0) {
        opts <- opts %>% add_row(name = file, file = file, description = "",
                                 header = hdr,
                                 attributes = "", order = idx, link = file)
      } else {
        opts <- data.frame(list("name" = file, "file" = file, "description" = "",
                                "header" = hdr,
                                "attributes" = "", "order" = idx, "link" = file, "group" = "group"))
      }
    }
  }
  
  if (dirfilter == 1)
    opts <- opts %>% filter(header != "Directories")
  
  if (dirfilter == 2)
    opts <- opts %>% filter(header == "Directories")
  
  opts <- opts %>% filter(file != "") %>% arrange(order) %>% arrange(group)
  str <- "\n"
  if (nrow(opts) > 0) {
    for (row in 1:nrow(opts)) {
      if (row == 1 || opts[row, 'header'] != opts[row - 1, 'header']) {
        if (row > 1) 
          str <- paste(str, "\n</ul>", sep = "")
        
        str <- paste(str,
                     "\n      <b>", opts[row, 'header'], "</b>\n<ul>", sep = "")
      }
      str <- paste(str,
                   sprintf(datastr, opts[row, 'link'],
                           opts[row, 'attributes'],
                           opts[row, 'file'],
                           opts[row, 'description']),
                   sep = "\n")
    }
    str <- paste(str, "\n</ul>", sep = "")
  }
  if (str2 != str2init) {
    str <- paste(str, str2, "\n</ul>", sep = "\n")
  }
  if (nrow(opts) > 0 && any(isdatafile(opts$file))) {
    str <- paste0(linknote("data"), str)
  }
  return(str)
}

#' Generate Breadcrumb Navigation HTML
#'
#' This function generates HTML for breadcrumb navigation based on the provided path and file.
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @param thisfile The current file path.
#' @param file (Optional) A specific file path to generate breadcrumbs for. If NULL, `thisfile` is used.
#'
#' @return A string containing the HTML representation of the breadcrumb navigation.
#'
#' @examples
#' # Assuming the pth list and thisfile are defined as follows:
#' pth <- list(root = "/project/root", htmlconf = "/project/htmlconf")
#' thisfile <- "/project/root/section/subsection/page.html"
#' 
#' # Generate breadcrumbs for the current file
#' breadcrumbs_html <- breadcrumbs(pth, thisfile)
#' cat(breadcrumbs_html)
#' 
#' # Generate breadcrumbs for a specific file
#' specific_file <- "section/subsection/another_page.html"
#' breadcrumbs_html <- breadcrumbs(pth, thisfile, specific_file)
#' cat(breadcrumbs_html)
breadcrumbs <- function(pth, thisfile, file = NULL) {
  if (is.null(file)) {
    file <- gsub(paste(pth$root, "/", sep = ""), "", thisfile)
    parts <- str_split_1(file, '/')
    ni <- length(parts) - 1
  } else {
    parts <- str_split_1(file, '/')
    ni <- length(parts)
  }
  relpth <- relativepaths(pth, thisfile)
  print(parts)
  
  str <- ""
  for (i in 1:ni) {
    str <- paste(str, "      <li class='breadcrumb-item'>\n",
                 "        <a class='link-body-emphasis fw-semibold text-decoration-none' ",
                 "href='", paste(relpth$root, paste(parts[1:i], collapse = "/"), "0_README.html", sep = "/"), "'>",
                 parts[i], "</a>\n",
                 "      </li>\n", sep = "")
  }
  if (ni != length(parts)) {
    str <- paste(str, "      <li class='breadcrumb-item active' aria-current='page'>\n",
                 "        <a class='link-body-emphasis fw-semibold text-decoration-none' ",
                 "href=''>",
                 parts[length(parts)], "</a>\n",
                 "      </li>\n", sep = "")
  }
  crumbsblock <- read_file(paste(pth$htmlconf, "/breadcrumbs.html", sep = ""))
  crumbsblock <- replacetag(crumbsblock, "ROOTPATH", relpth$root, rmtags = TRUE, fromfile = FALSE)
  crumbsblock <- replacetag(crumbsblock, "ITEMS", str, rmtags = TRUE, fromfile = FALSE)
  return(crumbsblock)
}
#' Convert Settings Dataframe to HTML
#'
#' This function converts a settings dataframe into a formatted HTML string.
#'
#' @param settings A dataframe with at least three columns: "variable", "value", and "description".
#'
#' @return A string containing the HTML representation of the settings.
#' @export
#'
#' @examples
#' # Create a sample settings dataframe
#' settings <- data.frame(
#'   variable = c("Variable1", "Variable2", "Variable3"),
#'   value = c("Value1", "Value2", "Value3"),
#'   description = c("Description of Variable1", "Description of Variable2", "Description of Variable3")
#' )
#' 
#' # Convert the settings dataframe to HTML
#' settings_html <- settings.html(settings)
#' cat(settings_html)
settings.html <- function(settings) {
  # values and descriptions are plain text: a "<" in them would start a tag
  return(liformat(
    paste(settings$variable, ' [<code>', escapehtml(settings$value), '</code>]', sep = ""),
    description = escapehtml(settings$description),
    listtype = "ul",
    dash = "&mdash;"
  ))
}

#' Escape Plain Text for HTML
#'
#' Replaces &, < and > so text from settings files, logs and session info is
#' shown as written instead of being read as HTML.
#'
#' @param x A character vector.
#'
#' @return The escaped character vector (NA stays NA).
#' @export
escapehtml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

#' Format a Logged Duration
#'
#' @param x A difftime (or NULL when the step was interrupted).
#'
#' @return E.g. "3.2 mins", "2.6 hours"; "not finished" for NULL.
#' @export
fmtduration <- function(x) {
  if (is.null(x) || length(x) == 0) return("not finished")
  if (!inherits(x, "difftime")) x <- as.difftime(as.numeric(x), units = "secs")
  # units as difftime would choose them for the value in seconds
  secs <- as.numeric(x, units = "secs")
  units(x) <- if (secs < 60) "secs" else if (secs < 3600) "mins" else if (secs < 86400) "hours" else "days"
  format(round(x, 1))
}

#' Session Info as Text for the Software Environment Page
#'
#' Prints a logged sessioninfo::session_info() and tidies it for the page:
#' drops a quarto line that only holds an error message (RStudio passes its
#' own arguments to quarto), shows the pipeline's own package, which is loaded
#' from source and therefore marked "removed from disk", as loaded from
#' source, and escapes the text for HTML.
#'
#' @param session A logged session_info() object.
#'
#' @return One string.
#' @export
sessiontext <- function(session) {
  s <- capture.output(print(session))
  s <- s[!grepl("^\\s*quarto\\s+ERROR", s)]
  own <- grepl("^\\s*(R\\s+)?(lipidsencore|lipidslib)\\s", s)
  s[own] <- sub("\\s*\\[\\?\\].*$", "  (Processing/Pipeline/Code/lipidsencore, loaded from source)",
                sub("^(\\s*)R(\\s)", "\\1 \\2", s[own]))
  if (!any(grepl("^\\s*R\\s+\\S+\\s", s[!grepl("removed from disk", s)]))) {
    s <- s[!grepl("Package was removed from disk", s)]
  }
  escapehtml(paste(s, collapse = "\n"))
}

#' Warning for Links that Only Work in the Complete Project
#'
#' @param what "raw": links to RAW files on the network location where the
#'   measurements are archived; "data": links to data files (mzML/mzXML,
#'   .Rdata, peak group lists) that a copy of the pages may leave out.
#'
#' @return An HTML string with a Bootstrap warning.
#' @export
linknote <- function(what = c("data", "raw")) {
  what <- match.arg(what)
  txt <- switch(what,
    raw = paste("The links to the RAW files point to the network location where the",
                "measurements are archived. They only work on a computer with access to",
                "that location."),
    data = paste("Data files (mzML/mzXML, .Rdata and peak group lists) are only present in",
                 "the complete project directory. In a copy of these pages without the",
                 "data files their links do not work."))
  paste0("<div class='alert alert-warning py-1 px-2 small' role='note'>", txt, "</div>\n")
}

#' Data Files Left Out of a Copy of the Pages
#'
#' @param files File names or paths.
#'
#' @return TRUE for the files whose links need linknote("data").
#' @noRd
isdatafile <- function(files) {
  grepl("\\.(mzML|mzXML|Rdata|rds|mat)$|(^|/)peakgrouplist_.*\\.txt$",
        files, ignore.case = TRUE)
}



#' Generate HTML Navigation Menu for Processing Directories
#'
#' This function generates an HTML navigation menu for processing directories.
#'
#' @param processing The processing directory name.
#' @param pth A list of paths inside ENCORE sFSS.
#' @param activate A character vector specifying which menu items to activate (default is NULL).
#' @param rootpath The relative path from the current HTML file to the root (default is NULL).
#'
#' @return A string containing the HTML representation of the navigation menu.
#' @export
#'
#' @examples
#' # Example usage
#' pth <- list(
#'   htmlconf = "path/to/html/config",
#'   Processing = "path/to/processing",
#'   logging = "path/to/logging.RData"
#' )
#' processing <- "Pipeline"
#' activate <- c("Pipeline", "Data")
#' rootpath <- "../../.."
#' html_nav <- fillprocessingnav(processing, pth, activate, rootpath)
#' cat(html_nav)
fillprocessingnav <- function(processing, pth, activate = NULL, rootpath = NULL) {
  
  head <- processing
  if (processing == "Pipeline") {
    head <- "Lipids Pipeline"
  } else if (processing == "PreProcessing") {
    head <- "Preprocessing"
  }
  
  # Create menu header
  if (is.null(activate) || activate[1] != processing) {
    hdr <- paste("<a href='#' role='button' data-bs-toggle='dropdown' ",
                 "aria-expanded='false' class='nav-link dropdown-toggle'>", head, "</a>", sep = "")
  } else {
    hdr <- paste("<a href='#' role='button' data-bs-toggle='dropdown' ",
                 "aria-expanded='false' class='nav-link dropdown-toggle active'>", head, "</a>", sep = "")
  }
  
  subdirs <- c("Data", "Results", "Settings", "Code")
  subdirs <- subdirs[file.exists(paste(pth$htmlconf, "Home/Processing",
                                       processing, subdirs, "0_README.html", sep = "/"))]
  
  # make no Settings menu item if Settings directory is empty only .htmlconf
  if ("Settings" %in% subdirs) {
    if (length(list.files(paste(pth$Processing, processing, "Settings", sep = "/"), pattern = ".+\\..+")) == 0) {
      subdirs <- subdirs[subdirs != "Settings"]
    }
  }
  
  # make no Results menu item if Results are not yet created
  load(pth$logging)
  if ("Results" %in% subdirs) {
    removeresults <- FALSE
    if (processing == "PreProcessing") {
      if (!("tics" %in% names(logging) | "xcms" %in% names(logging))) {
        removeresults <- TRUE
      }
    } else if (processing == "Annotation") {
      if (!file.exists(paste(pth$Processing, "annotation/MS_data.xlsx", sep = "/"))) {
        removeresults <- TRUE
      }
    } else if (processing == "Statistics") {
      if (!dir.exists(file.path(pth$statistics$results, "Statistics_allgroups"))) {
        removeresults <- TRUE
      }
    }
    if (removeresults == TRUE) {
      subdirs <- subdirs[subdirs != "Results"]
    }
  }
  
  # Check for 0_README.html in pth$Processing/processing parent dir
  intropresent <- file.exists(paste(pth$htmlconf, "Home/Processing", processing, "0_README.html", sep = "/"))
  
  # if none of the subdirs are present: do not create the menu
  if (length(subdirs) == 0 && intropresent == FALSE) {
    return("")
  }
  
  links <- paste(rootpath, "/Processing/", processing, "/", subdirs, "/0_README.html", sep = "")
  
  if (intropresent == TRUE) {
    links <- c(paste(rootpath, "/Processing/", processing, "/0_README.html", sep = ""), links)
    subdirs <- c("Introduction", subdirs)
  }
  
  attributes <- rep(" class='dropdown-item'", length(links))
  if (!is.null(activate) && length(activate) > 1 && activate[1] == processing) {
    attributes[subdirs == activate[length(activate)]] <- " class='dropdown-item active'"
  }
  
  menu <- liformat(subdirs, link = links, attr = attributes, hdr = hdr, boldhdr = FALSE,
                   listtype = "ul", listattr = "class='dropdown-menu'")
  
  return(paste("\n<li class='nav-item dropdown'>", menu, "</li>\n", sep = "\n"))
}
#' Generate HTML Representation of MS_data.xlsx
#'
#' This function generates an HTML string representing the content of an MS_data.xlsx file, including summary tables and annotated lipid counts.
#'
#' @param pth A list of paths inside ENCORE sFSS.
#' @param file The filename including path from the home directory. Default is "Processing/Annotation/MS_data.xlsx".
#' @param link The text to display in the HTML `<a>` tag. Default is "MS_data.xlsx".
#'
#' @return A string containing the HTML representation of the MS_data.xlsx file.
#' @export
#'
#' @examples
#' # Example usage
#' html_string <- msdata.html(pth)
#' cat(html_string)
msdata.html <- function(pth, file = "Processing/Annotation/MS_data.xlsx",
                        link = "MS_data.xlsx") {
  xlfile <- paste(pth$root, file, sep = "/")
  if (!file.exists(xlfile)) {
    return("")
  }
  
  pptopts <- lipidomics_settings("outputformatting.tsv", filepath = pth$pipeline$settings, as.list = TRUE)
  pptopts$clusterrows <- as.numeric(pptopts$clusterrows)
  
  sheets <- c("Primary list (normalized)",
              "Equivalents (normalized)")
  grouptabletag <- c("GROUPTABLE",
                     "GROUPEQUIVALENTS")
  nlipidstag <- c("NLIPIDS",
                  "NEQUIV")
  sumtabletag <- c("SUMTABLE",
                   "SUMEQUIVALENTS")
  
  html <- read_file(paste(pth$htmlconf, "msdata.html", sep = "/"))
  
  html <- replacetag(html, "FILE", file, rmtags = TRUE, fromfile = FALSE)
  html <- replacetag(html, "FILELINK", link, rmtags = TRUE, fromfile = FALSE)
  idx <- 1
  for (sheet in sheets) {
    msdata <- read_msdataxlsx(pth, file, sheet)
    
    # Create lipid summary table
    sumtable0 <- as.data.frame(table(msdata$class))
    names(sumtable0) <- c("Class", "Size")
    sumtable0$Class <- as.character(sumtable0$Class)
    nlipids <- sum(sumtable0$Size)
    totsize <- paste("<b>", as.character(nlipids), "</b>", sep = "")
    sumtable0$Size <- as.character(sumtable0$Size)
    sumtable0 <- rbind(sumtable0, list("Class" = "<b>Total</b>", "Size" = totsize))
    
    if ("clusterrows" %in% names(pptopts) && !is.na(pptopts$clusterrows)) {
      pptopts$clusterrows <- as.numeric(pptopts$clusterrows)
      sumtable <- split_df(sumtable0, pptopts$clusterrows)
      totalrow <- nrow(sumtable0) %% pptopts$clusterrows
      if (totalrow == 0) {
        totalrow = pptopts$clusterrows
      }
    } else {
      sumtable <- sumtable0
      totalrow <- nrow(sumtable0)
    }
    
    html <- replacetag(html, sumtabletag[idx],
                       as.htmltable(sumtable, header = rep(c("Class", "Size"), ncol(sumtable) / 2)),
                       rmtags = TRUE, fromfile = FALSE)
    idxcol <- !is.na(msdata[1, ])
    idxrow <- !is.na(msdata[, 1])
    Samples <- gsub("\\.", " ", as.character(colnames(msdata)[idxcol]))
    Group <- as.character(msdata[!idxrow, idxcol])
    Missings <- as.vector(colSums(is.na(msdata[idxrow, idxcol])))
    Missing_percentage <- as.vector(100 * (Missings / nlipids))
    
    Lipids <- sprintf("%d (%.0f%%)", nlipids - Missings, 100 - Missing_percentage)
    df <- data.frame(Group, Samples, Lipids)
    
    html <- replacetag(html, grouptabletag[idx],
                       as.htmltable(df, header = c("Group", "Sample", "Annotated Lipids"), rowspan = "Group"),
                       rmtags = TRUE, fromfile = FALSE)
    html <- replacetag(html, nlipidstag[idx],
                       as.character(nlipids),
                       rmtags = TRUE, fromfile = FALSE)
    idx <- idx + 1
  }
  
  return(html)
}

#' Write Internal Standards Plots
#'
#' This function generates HTML code for displaying internal standards (IS) plots from a specified directory. The plots are arranged in a grid layout.
#'
#' @param modedir Character string specifying the directory where the mode is located.
#' @param ncolumns Integer specifying the number of columns for the grid layout (default: 2).
#' @param datadir Character string specifying the directory containing the IS plots (default: NULL). If NULL, defaults to a subdirectory named "ISs" within `modedir`.
#' @param other Logical value indicating if the plots are other extracted ion chromatograms (default: FALSE).
#' @param ttl Character string specifying the title for the summary card (default: NULL). If NULL, the title is determined based on the value of `other`.
#' @return A string containing the HTML code for the summary card with the plots.
#' @export
#'
#' @examples
#' # Generate HTML for IS plots in the default "ISs" subdirectory
#' html_code <- writeISplots(modedir = "path/to/mode")
#'
#' # Generate HTML for IS plots with a custom data directory
#' html_code <- writeISplots(modedir = "path/to/mode", datadir = "path/to/data")
#'
#' # Generate HTML for other extracted ion chromatograms
#' html_code <- writeISplots(modedir = "path/to/mode", other = TRUE)
#'
#' # Generate HTML with a custom title
#' html_code <- writeISplots(modedir = "path/to/mode", ttl = "Custom Title for IS Plots")
writeISplots <- function(modedir, ncolumns = 2, datadir = NULL, other = FALSE, ttl = NULL) {
  # Set default datadir if not provided
  if (is.null(datadir)) {
    datadir <- file.path(modedir, "ISs")
  }
  # Initialize the HTML string
  str <- ""
  subimgstr <- '<a href="%s/%s"><img src="%s/%s" width="100%%"></a>'
  nslides <- 0
  if(dir.exists(file.path(datadir,"slides"))) {
    slidesdir <- file.path(datadir,"slides")
    slides <- list.files(slidesdir, pattern = "\\.png$")
    slidesdir <- getrelpath(modedir, slidesdir)
    nslides <- length(slides)
    if (nslides > 0) {
      str <- "<h4>Overview</h4>"
      for (i in seq_len(nslides)) {
        if ((i - 1) %% ncolumns == 0) {
          str <- paste(str, "<div class='row'>", sep = "\n")
        }
        str <- paste(str, "<div class='column'>",
                     sprintf(subimgstr, slidesdir, slides[i], slidesdir, slides[i]),
                     "</div>", sep = "\n")
        if ((i - 1) %% ncolumns == ncolumns - 1 || i == nslides) {
          str <- paste(str, "</div>", sep = "\n")
        }
      }
      
    }
    
    
  }
  # List all PNG files in the data directory
  files <- list.files(datadir, pattern = "\\.png$")
  datadir <- getrelpath(modedir, datadir)
  nfiles <- length(files)
  #   datadir <- rep(datadir,nfiles)
  
  
  print(ttl)
  # If there are files to process, generate the HTML
  if (nfiles > 0) {
    str <- paste(str, "<h4>Extracted Ion Chromatograms</h4>", sep = "\n")
    for (i in seq_len(nfiles)) {
      if ((i - 1) %% ncolumns == 0) {
        str <- paste(str, "<div class='row'>", sep = "\n")
      }
      str <- paste(str, "<div class='column'>",
                   sprintf(subimgstr, datadir, files[i], datadir, files[i]),
                   "</div>", sep = "\n")
      if ((i - 1) %% ncolumns == ncolumns - 1 || i == nfiles) {
        str <- paste(str, "</div>", sep = "\n")
      }
    }
    if (is.null(ttl)) {
      ttl <- if (other) "Other Extracted Ion Chromatograms" else "Internal Standards Extracted Ion Chromatograms"
    }
    return(fillsummarycard(pth, ttl, str))
  } else {
    return("")
  }
}

#' Generate HTML or Code Snippet from Path
#'
#' This function generates an HTML anchor (`<a>`) tag linking to a specified directory or file path, or a code snippet (`<code>`) showing the path. It allows for optional prefixing of the link, custom link text, and inclusion of a specific filename.
#'
#' @param pth A list of paths inside ENCORE sFSS, including the project name.
#' @param dirin A character string specifying the directory or file path to be linked.
#' @param prefix A character string to be prefixed to the link. Default is an empty string.
#' @param filename A character string specifying the file name to be appended to the link. Default is "0_README.html".
#' @param text A character string for the link text. If empty, the directory path will be used. Default is an empty string.
#' @param aslink A logical indicating whether to generate an HTML link (`TRUE`) or a code snippet (`FALSE`). Default is `TRUE`.
#' @param showfile A logical indicating whether to show the filename in the link text. Default is `FALSE`.
#' @return A character string containing the HTML anchor tag or code snippet.
#' @export
#'
#' @examples
#' pth <- list(projectname = "MyProject")
#' dirin <- "documents/report"
#' cat(pth2html(pth, dirin, prefix = "file://", text = "Report"))
pth2html <- function(pth, dirin, prefix = "", filename = "0_README.html",
                     text = "", aslink = TRUE, showfile = FALSE) {
  # Generate the default link text if not provided
  if (text == "") {
    text <- paste(pth$projectname, dirin, sep = "/")
    if (showfile) {
      text <- paste(text, filename, sep = "/")
    }
  }
  
  if (aslink) {
    # Construct the link with optional prefix and filename
    link <- if (prefix == "") {
      paste(dirin, sep = "/")
    } else {
      paste(prefix, dirin, sep = "/")
    }
    
    if (filename != "") {
      link <- paste(link, filename, sep = "/")
    }
    
    # Return the HTML anchor tag
    return(sprintf("<a href='%s'>%s</a>", link, text))
  } else {
    # Return the code snippet
    return(sprintf("<code>%s</code>", text))
  }
}

#' Initialize an HTML File from a Template
#'
#' This function creates a new HTML file from a specified template, fills in the header and footer blocks,
#' and updates the file with relevant project information such as the year, project name, and subject.
#'
#' @param file A string representing the name of the HTML file to be created.
#' @param templatename A string representing the name of the template file (without the ".html" extension).
#' @param pth A list containing paths and other configuration details, including `root`, `htmlconf`, and `projectname`.
#' @param activate An optional string indicating which menu item should be activated in the navigation bar. Defaults to `NULL`.
#' @param nav A string representing the navigation bar style or configuration. Defaults to "navdefault".
#' @param subject An optional string representing the subject to be appended to the project name in the title. Defaults to `NULL`.
#' @param favicon An optional string representing the favicon file name. Defaults to `NULL`.
#' @param processing An optional string indicating the processing stage, used to locate the template in a specific processing directory. Defaults to `NULL`.
#' @param verbose A boolean indicating whether to print verbose output for debugging purposes. Defaults to `FALSE`.
#' @param colwidth An integer representing the column width as a percentage of the total container width. Defaults to NULL.
#'
#' @return A string representing the path to the newly created HTML file.
#'
#' @examples
#' pth <- list(root = "/path/to/root", htmlconf = "/path/to/html/config", projectname = "My_Project")
#' htmlfile <- starthtmlfile("index.html", "template_name", pth, activate = "home", verbose = TRUE, colwidth = 60)
#' cat(htmlfile)
#'
#' @export
starthtmlfile <- function(file, templatename, pth, activate = NULL, nav = "navdefault",
                          subject = NULL, favicon = NULL, processing = NULL,
                          verbose = FALSE, colwidth = NULL) {
  
  # Determine the template path based on the processing stage
  if (is.null(processing)) {
    htmltemplate <- file.path(pth$htmlconf, paste0(templatename, ".html"))
  } else {
    if (verbose) {
      message("* Processing: ", processing)
    }
    htmltemplate <- file.path(pth$root, "Processing", processing, "Settings/.htmlconf", paste0(templatename, ".html"))
  }
  
  if (verbose) {
    message("Template path: ", htmltemplate)
  }
  
  # Determine the output HTML file path
  htmlfile <- file.path(pth$root, file)
  
  # Copy the template file to the target location
  retval <- file.copy(from = htmltemplate, to = htmlfile, overwrite = TRUE)
  
  if (verbose) {
    message(sprintf("\nInit HTML: %s\nFrom Template: %s\n", htmlfile, htmltemplate))
    message("File copy result: ", retval)
  }
  
  if (verbose) {
    message("#starthtmlfile: ", htmlfile)
  }
  
  # Fill the header block
  headerblock <- fillheaderblock(htmlfile, pth, activate, nav, colwidth = colwidth, verbose = verbose)
  replacetag(htmlfile, "HEADERBLOCK", headerblock, rmtags = TRUE)
  
  # Fill the footer block with the current year
  footer <- read_file(file.path(pth$htmlconf, "footer.html"))
  curyear <- format(Sys.Date(), "%Y")
  
  if (curyear != "2024") {
    curyear <- paste0("-", curyear)
  } else {
    curyear <- ""
  }
  
  footer <- replacetag(footer, "YEAR", curyear, rmtags = TRUE, fromfile = FALSE)
  replacetag(htmlfile, "FOOTERBLOCK", footer, rmtags = TRUE)
  
  # Replace the THISFILE tag with the project name and file path
  replacetag(htmlfile, "THISFILE", file.path(pth$projectname, file), rmtags = TRUE)
  
  if (verbose) {
    message("Current year: ", curyear)
    message("*starthtmlfile*")
  }
  
  return(htmlfile)
}
