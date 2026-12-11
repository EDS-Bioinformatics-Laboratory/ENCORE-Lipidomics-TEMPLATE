fillreadme <- function(htmlfile, pth) {
  load(pth$logging)
  print("Hallo")
  # only modes whose page has content (annotationmodes(): Results/fillreadme.R)
  modes <- annotationmodes(pth, unique(logging$data$samplelist$Mode))
  links <- c('../0_README.html',paste("..",c("Clusters",modes),"0_README.html",sep='/'))
  
  headers <- c("Results Index","Clusters",modeformat(modes,2))
  listtype <- "ul"
  listattr <- "class='nav nav-underline'"
  writeclusters(htmlfile, pth,
                file =  "Processing/Annotation/MS_data.xlsx")
  modestr <- liformat(headers,
                      link = links,
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'",active = "Clusters")
  replacetag(htmlfile,"MODES",modestr,replaceempty=FALSE)
  
  
}

#' Write Clusters Information to HTML
#'
#' This function processes lipidomics MS data, creates lipid summary tables, 
#' and inserts them into an HTML report with clickable links for annotated peak diagrams.
#'
#' @param htmlfile The path to the HTML file where the output will be written.
#' @param pth A list containing paths used in the pipeline (e.g., results and settings).
#' @param file The MS data Excel file. Default is "Processing/Annotation/MS_data.xlsx".
#' 
#' @return Updated HTML file with embedded lipid summary tables and clickable diagrams.
#' @examples
#' writeclusters(htmlfile = "output.html", pth = mypaths)
writeclusters <- function(htmlfile, pth,
                          file =  "Processing/Annotation/MS_data.xlsx") {
  
  # Retrieve output formatting options
  pptopts <- lipidomics_settings0("outputformatting.tsv",
                                  filepath = pth$pipeline$settings,
                                  as.list = TRUE)
  
  # Set figure column width
  ncolumns <- pptopts$figcolumns
  width <- 100 / ncolumns
  
  # Paths for relative and annotated diagrams
  rel <- relativepaths(pth, paste(pth$annotation$results, "Clusters", sep = '/'))
  diagpath <- paste(rel$Annotation, "annotated_peakdiagrams", sep = '/')
  
  # Lists to process
  lists <- c("Equivalents", "Primary list")
  
  for (lst in lists) {
    # Read and filter the MS data for the current list
    msdata <- read_msdataxlsx(pth, file, sheet = paste(lst, "(normalized)"))
    msdata <- msdata[!is.na(msdata$class),]
    
    if (lst == "Primary list") {
      # Create a summary table for lipid classes
      sumtable0 <- as.data.frame(table(msdata$class))
      names(sumtable0) <- c("Class", "Size")
      nlipids <- sum(sumtable0$Size)
      totsize <- paste("<b>", as.character(nlipids), "</b>", sep = "")
      
      # Retrieve raw MS data for additional class details
      msdata <- read_msdataxlsx(pth, file, sheet = paste(lst, "(raw)"))
      
      # Remove rows where msdata$name ends with "(IS)" these are not present in normalized
      msdata <- msdata[!grepl("\\(IS\\)$", msdata$name), ]
      
      cols <- c("class", "adduct", "column")
      msdata <- distinct(msdata[!is.na(msdata$class), cols])
      row.names(msdata) <- msdata$class
      
      sumtable0 <- sumtable0 %>% arrange(match(Class, msdata$class))
      print("match here")
      print(msdata)
      for (col in cols) {
        sumtable0[col] <- msdata[col]
      }
      sumtable0$tag <- gsub("\\W", "", sumtable0$Class)
      
      print(sumtable0)
      sumtag <- "SUMTABLE"
    } else {
      # Processing for "Equivalents"
      msdata$classadduct <- paste(msdata$class, msdata$adduct, msdata$column)
      sumtable0 <- as.data.frame(table(msdata$classadduct))
      names(sumtable0) <- c("Class", "Size")
      nlipids <- sum(sumtable0$Size)
      totsize <- paste("<b>", as.character(nlipids), "</b>", sep = "")
      
      cols <- c("class", "adduct", "column", "classadduct")
      msdata <- distinct(msdata[, cols])
      sumtable0 <- sumtable0 %>% arrange(match(Class, msdata$classadduct))
      for (col in cols) {
        sumtable0[col] <- msdata[col]
      }
      sumtable0$Class <- sumtable0$class
      # a class with more than one column/adduct gets them in its label:
      # "PE(RP-)", or "PE(RP [M+Na]+)" when column and charge do not suffice
      sign <- ifelse(grepl("\\+\\)?$", sumtable0$adduct), "+", "-")
      lab <- paste(sumtable0$class, "(", sumtable0$column, sign, ")", sep = "")
      idx <- sumtable0$class %in% sumtable0$class[duplicated(sumtable0$class)]
      sumtable0$Class[idx] <- lab[idx]
      idx2 <- idx & lab %in% lab[duplicated(lab)]
      sumtable0$Class[idx2] <- paste(sumtable0$class, "(", sumtable0$column, " ",
                                     sumtable0$adduct, ")", sep = "")[idx2]
      
      sumtag <- "SUMEQUIVALENTS"
    }
    
    # Check if annotated peak diagrams exist
    if (!dir.exists(file.path(pth$Annotation, "annotated_peakdiagrams"))) {
      sumtable0$click <- sumtable0$Class
    } else {
      # Generate URLs for the annotated peak diagrams
      urlpresent <- file.exists(paste(pth$Annotation, "/annotated_peakdiagrams/", paste(msdata$class, msdata$adduct, msdata$column), ".png", sep = ""))
      
      sumtable0$url <- paste(diagpath, "/", URLencode(paste(msdata$class, msdata$adduct, msdata$column), reserved = TRUE), ".png", sep = "")
      sumtable0$url[!urlpresent] <- ""
      
      sumtable0$column[sumtable0$column == "NP"] <- "Normal Phase"
      sumtable0$column[sumtable0$column == "RP"] <- "Reversed Phase"
      sumtable0 <- sumtable0 %>% mutate(caption = paste(class, ": ", Size, " lipids", " / ", lst, " / ", column, " ", adduct, sep = ""))
      
      sumtable0$click <- paste("<span onclick='showAnnotation(\"", sumtable0$url, "\",\"", sumtable0$caption, "\",\"leftplot\")'", 
                               " oncontextmenu='showAnnotation(\"", sumtable0$url, "\",\"", sumtable0$caption, "\",\"rightplot\");return false;'>", 
                               sumtable0$Class, "</span>", sep = '')
      # no diagram: plain text instead of a click that shows an empty plot
      sumtable0$click[!urlpresent] <- sumtable0$Class[!urlpresent]
    }
    
    print(as.character(sumtable0$click))
    print(sumtable0$size)
    
    # Create summary table for the HTML output
    sumtable1 <- as.data.frame(cbind(as.character(sumtable0$click), sumtable0$Size),
                               stringsAsFactors = FALSE)
    names(sumtable1) <- c("click", "Size")
    sumtable1 <- rbind(sumtable1, list("click" = "<b>Total</b>", "Size" = totsize))
    
    print(sumtable1)
    # Determine how to split the table across rows
    if ("clusterrows" %in% names(pptopts) && !is.na(pptopts$clusterrows)) {
      pptopts$clusterrows <- as.numeric(pptopts$clusterrows)
      sumtable <- split_df(sumtable1, pptopts$clusterrows)
      totalrow <- nrow(sumtable1) %% pptopts$clusterrows
      if (totalrow == 0) totalrow <- pptopts$clusterrows
    } else {
      sumtable <- sumtable1
      totalrow <- nrow(sumtable1)
    }
    
    # Replace placeholders in the HTML file
    replacetag(htmlfile, sumtag, as.htmltable(sumtable, header = rep(c("Class", "Size"), ncol(sumtable) / 2)), replaceempty = TRUE)
  }
  
    if (dir.exists(file.path(pth$Annotation, "annotated_peakdiagrams"))) {
         replacetag(htmlfile, "INSTRUCTIONS", "Right/Left click Class in table below to change Left/Right plot", 
               replaceempty = TRUE, rmtags = TRUE)
    # Update the function call in the HTML
    replacetag(htmlfile, "MYFUNCTIONCALL", paste("showAnnotation(\"", sumtable0$url[1], "\",\"", sumtable0$caption[1], "\",\"leftplot\")\n", 
                                                 "showAnnotation(\"", sumtable0$url[2], "\",\"", sumtable0$caption[2], "\",\"rightplot\")\n", sep = ""), 
               replaceempty = TRUE, rmtags = TRUE)
  }
  return(htmlfile)
}
