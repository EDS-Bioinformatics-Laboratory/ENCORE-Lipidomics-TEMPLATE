

#' Write Annotation Plots
#'
#' This function generates HTML code for displaying annotated peak diagrams from a specified directory. The plots are arranged in a grid layout.
#'
#' @param pth A list containing paths used within ENCORE sFSS.
#' @param ncolumns Integer specifying the number of columns for the grid layout.
#' @param mode Character string specifying the mode used for filtering files.
#' @return A string containing the HTML code for the summary card with the annotated peak diagrams.
#' @export
#'
#' @examples
#' # Generate HTML for annotation plots in the specified mode
#' html_code <- writeannotationplots(pth, ncolumns = 3, mode = "some_mode")
writeannotationplots <- function(pth, ncolumns, mode) {
    diagpath <- paste(pth$Annotation, "annotated_peakdiagrams", sep = '/')
      
    if(!dir.exists(file.path(pth$Annotation,"annotated_peakdiagrams"))) {
        return("")
    }

  rel <- relativepaths(pth, paste(pth$annotation$results, mode, sep = '/'))
  files <- list.files(diagpath)
  # charge sign directly after the adduct: "[M-H]-", or "[M-2H](2-)"
  idx <- str_detect(files, modeformat(mode, 6)) &
         str_detect(files, paste('\\](\\(\\d+)?\\', modeformat(mode, 8), sep = ''))
  # only diagrams of a class/adduct/column with annotated lipids (in the
  # primary list or the equivalents); the annotation tool also writes
  # diagrams without any annotation
  annotated <- tryCatch({
    unlist(lapply(c("Primary list (normalized)", "Equivalents (normalized)"), function(sheet) {
      msdata <- read_msdataxlsx(pth, sheet = sheet)
      msdata <- msdata[!is.na(msdata$class), ]
      unique(paste(msdata$class, msdata$adduct, msdata$column))
    }))
  }, error = function(e) NULL)
  if (!is.null(annotated)) {
    idx <- idx & str_replace(files, "\\.(png|PNG)$", "") %in% annotated
  }
  files <- files[idx]
  diagpath <- paste(rel$Annotation, "annotated_peakdiagrams", sep = '/')
  urls <- paste(diagpath, URLencode(files, reserved = TRUE), sep = '/')
  nfiles <- length(files)
  subimgstr <- paste("<figure class='figure'>\n",
                     "  <a href='%s'><img src='%s' width=100%%></a>\n",
                     "  <figcaption class='figure-caption'>%s</figcaption>\n",
                     "</figure>\n",
                     sep = '')
  str <- ""
  
  if (dir.exists(diagpath)) {
    print("file.exists(list.files(diagpath))")
  }
  
  if (nfiles > 0) {
    for (i in 1:nfiles) {
      if ((i - 1) %% ncolumns == 0) {
        str <- paste(str, "<div class='row'>", sep = "\n")
      }
      str <- paste(str, "<div class='column'>",
                   sprintf(subimgstr, urls[i], urls[i],
                           gsub(paste(modeformat(mode, 6), ".png|.PNG", sep = ''), "", files[i])),
                   "</div>", sep = "\n")
      if ((i - 1) %% ncolumns == ncolumns - 1 || i == nfiles) {
        str <- paste(str, "</div>", sep = "\n")
      }
    }
    return(fillsummarycard(pth, "Annotated Peak Diagrams", str))
  } else {
    return("")
  }
}



#' Annotation Modes with Content
#'
#' The modes whose annotation results page has something to show: annotated
#' peak diagrams, or files and plots in its directory (ISs, EICs, ...). Only
#' these get a page and a navigation link.
#'
#' @param pth A list containing paths used within ENCORE sFSS.
#' @param modes Character vector of measurement modes.
#' @return The modes with content, in the given order.
annotationmodes <- function(pth, modes) {
  keep <- vapply(modes, function(mode) {
    modedir <- paste(pth$Annotation, "Results", mode, sep = "/")
    files <- setdiff(list.files(modedir, recursive = TRUE), "0_README.html")
    length(files) > 0 || nzchar(writeannotationplots(pth, 1, mode))
  }, logical(1))
  modes[keep]
}

fillreadme <- function(htmlfile, pth) {

    load(pth$logging)

  modes <- annotationmodes(pth, unique(logging$data$samplelist$Mode))

  listtype <- "ul"
  listattr <- "class='nav nav-underline'"

  headers <- c("Results Index","Clusters",modeformat(modes,2))

  modestr <- liformat(headers,
                      link = c('',paste(c("Clusters",modes),"0_README.html",sep='/')),
                      listtype = listtype,
                      listattr = listattr,
                      li = "li class='nav-item'",
                      dash = "&mdash;",
                      a="a class='nav-link'")
      
  replacetag(htmlfile,"MODES",modestr,replaceempty=FALSE)

  msdatastr <- msdata.html(pth,
                         "Processing/Annotation/MS_data.xlsx",
                         link = "../MS_data.xlsx")
    if(str_length(msdatastr) == 0) {
        str <- paste(
            "<div class='alert alert-warning alert-dismissible fade show' role='alert'>",
            "    <strong>Warning</strong> file &mdash; ",
            "'Processing/Annotation/MS_data.xlsx' ",
            "does not exists.",
            "No Annotation Results generated. ",
            "  <button type='button' class='btn-close' data-bs-dismiss='alert' ",
            "          aria-label='Close'></button>",
            "</div>\n",
            sep="\n")
    } else {
        replacetag(htmlfile,"MSDATA",
                   msdatastr,
                   replaceempty=FALSE,rmtags = TRUE)

        for (mode in modes) {
            startreadme(paste("Processing/Annotation/Results",mode,sep = "/"),
                        setpaths(mode),verbose = TRUE, subs = modes)
        }
            startreadme("Processing/Annotation/Results/Clusters",
                        pth, verbose = TRUE)
    }
}
