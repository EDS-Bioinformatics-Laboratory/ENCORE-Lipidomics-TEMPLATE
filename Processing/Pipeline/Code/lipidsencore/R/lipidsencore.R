#'
#' Combines a parent directory and a child directory into a single path with "/" as the separator. Optionally, it creates the child directory if it doesn't exist.
#'
#' @param parentdir A character string representing the parent directory.
#' @param childdir A character string representing the subdirectory of `parentdir`.
#' @param createdir A logical value indicating whether to create `childdir` if it doesn't exist. Default is `TRUE`.
#' @return A character string representing the combined path "parentdir/childdir".
#' @examples
#' # Combine directories without creating the child directory
#' setdir("C:/Documents", "newdir", FALSE)
#'
#' # Combine directories and create the child directory if it doesn't exist
#' setdir("C:/Documents", "newdir", TRUE)
#' @export
#' 
setdir <- function(parentdir, childdir, createdir = TRUE) {
  # newdir <- file.path(parentdir, childdir)
  newdir <- paste(parentdir, childdir, sep = "/")
  if(createdir==T) {
    suppressWarnings(dir.create(newdir))
  }
  return(newdir)
}

#' Set All Paths Relative to the "Code" Directory
#'
#' Returns a list of paths inside the ENCORE sFSS for quick access. This function must be run from the 'Code' directory.
#'
#' @param thissubdir A character string representing a preprocessing directory (subdirectory of 'Processing').
#' @param curprocessing A character string representing the current processing directory. Default is "Pipeline".
#' @param subdirname A character string representing a specific subdirectory name. Default is "mode".
#' @return A list of paths inside the ENCORE sFSS for quick access.
#' @examples
#' \dontrun{
#' pth <- setpaths(thissubdir = "PreProcessing", curprocessing = "Pipeline", subdirname = "mode")
#' }
#' @export
setpaths <- function(thissubdir = "", curprocessing = "Pipeline", subdirname = "mode") {
  pth <- list()
  
  if (basename(getwd()) != "Code") {
    stop("Error setpaths(): setpaths must be called from 'Code' directory inside ENCORE sFSS")
  }
  
  # Define root and processing paths
  pth$root <- dirname(dirname(dirname(getwd())))
  pth$Processing <- setdir(pth$root, "Processing")
  curpath <- setdir(pth$Processing, curprocessing)
  curcode <- setdir(curpath, "Code")
  
  # Define HTML configuration paths
  pth$htmlconf <- setdir(curcode, ".htmlconf")
  pth$img <- setdir(pth$htmlconf, "img")
  dirs <- list.dirs(paste(pth$htmlconf, "Home", sep = "/"), full.names = FALSE, recursive = FALSE)
  
  for (dr in dirs) {
    pth[[dr]] <- setdir(pth$root, dr)
    if (dr == "Data") {
      default_dirs <- c("Raw", "Processed", "Meta")
      pth[[tolower(dr)]] <- list()
      for (subdir in default_dirs) {
        pth[[tolower(dr)]][[tolower(subdir)]] <- setdir(pth[[dr]], subdir)
      }
    }
  }
  
  # look in htmlconf
  allprocessing <- list.dirs(paste(pth$htmlconf, "Home/Processing", sep = "/"),
                             recursive = FALSE, full.names = TRUE)
  # Remove rows where msdata$name ends with "(IS)"
  allprocessing <- allprocessing[!grepl("SoftwareEnvironment$", allprocessing)]
  
  for (processing in allprocessing) {
    processing_name <- basename(processing)
    # create capitalised processing main directory
    pth[[stringr::str_to_title(processing_name)]] <- setdir(pth$Processing, processing_name)
    pth[[tolower(processing_name)]] <- list()
    
    allsubs <- list.dirs(processing, recursive = FALSE, full.names = TRUE)
    
    for (subdir in allsubs) {
      if (file.exists(paste(subdir, "0_README.html", sep = "/")) ||
          basename(subdir) == "Results") {
        pth[[tolower(processing_name)]][[tolower(basename(subdir))]] <- 
          paste(pth$root, str_split_i(subdir, ".htmlconf/Home/", 2), sep = "/")
      }
    }
    
    if (processing_name == curprocessing) {
      if (!"results" %in% names(pth[[tolower(processing_name)]])) {
        pth[[tolower(processing_name)]]$results <- setdir(pth[[stringr::str_to_title(processing_name)]], "Results")
      }
      pth$logging <- paste0(pth[[tolower(processing_name)]]$results, "/logging.RData")
      pth$jsonlogging <- paste0(pth[[tolower(processing_name)]]$results, "/logging.json")
    }
    
    # only preprocessing and annotation have results per mode; Statistics/Results
    # and Pipeline/Results would otherwise get empty <mode> directories
    if (thissubdir != "" && processing_name %in% c("PreProcessing", "Annotation")) {
      pth[[tolower(processing_name)]][[subdirname]] <- setdir(pth[[tolower(processing_name)]]$results, thissubdir)
    }
  }
  
  pth$Sharing <- setdir(pth$root, "Sharing")

  # the statistics pipeline writes its output to Sharing/Statistics (shared with
  # the researcher); the html pages and the EIC plots after statistics stay in
  # Processing/Statistics/Results
  pth$statistics$pages <- setdir(pth$Statistics, "Results")
  pth$statistics$results <- setdir(pth$Sharing, "Statistics")
  
  pth$projectname <- basename(dirname(dirname(dirname(getwd()))))
  
  return(pth)
}


#' Read Sample Lists into One Data Frame
#'
#' Reads all sample lists into one combined data frame from either CSV files or
#' Excel files, depending on the \code{annotation} flag. Optionally throws an
#' error when no sample lists are found.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#'   Expected elements include:
#'   \itemize{
#'     \item \code{data$meta}: Directory containing CSV sample list files.
#'     \item \code{Annotation}: Directory containing Excel sample list files.
#'     \item \code{logging}: Path to an \code{.RData} file used when
#'       \code{annotation = TRUE}.
#'   }
#' @param samplefilters Optional filters that remove samples. Currently unused.
#'   Default is \code{NULL}.
#' @param annotation Logical flag indicating the source of sample lists.
#'   If \code{FALSE} (default), reads CSV files from \code{pth$data$meta}.
#'   If \code{TRUE}, reads Excel files from \code{pth$Annotation}.
#' @param erroronmissing Logical flag indicating how to handle the absence of
#'   sample list files. If \code{TRUE}, the function stops with an error when
#'   no sample lists are found. If \code{FALSE} (default), a warning is issued
#'   and \code{NULL} is returned.
#'
#' @details
#' When \code{annotation = FALSE}, the function:
#' \enumerate{
#'   \item Initializes logging with \code{setlogging(pth, "data")}.
#'   \item Lists all \code{.csv} files in \code{pth$data$meta}.
#'   \item Stores the file basenames in \code{logging$data$samplelists}.
#'   \item Reads each CSV file into a data frame using \code{read.csv()}.
#' }
#'
#' When \code{annotation = TRUE}, the function:
#' \enumerate{
#'   \item Loads the logging object from \code{pth$logging}.
#'   \item Lists all Excel files in \code{pth$Annotation} that do not start
#'     with temporary prefixes (e.g. \code{~$}) and end with \code{.xlsx}.
#'   \item Reads each Excel file using \code{readxl::read_excel()} and coerces
#'     it to a data frame.
#'   \item Keeps only those data frames that contain all required columns:
#'     \code{"Sample.Type"}, \code{"Sample.ID"}, \code{"Comment"},
#'     \code{"File.Name"}.
#' }
#'
#' If no valid sample lists are found (\code{length(lsts) == 0}):
#' \itemize{
#'   \item If \code{erroronmissing = TRUE}, the function calls
#'     \code{stop("ERROR: No samplelists in ", fpath)}.
#'   \item If \code{erroronmissing = FALSE}, the function issues a warning and
#'     returns \code{NULL}.
#' }
#'
#' For all successfully read sample lists, a column \code{csv} is added
#' containing the originating file name. Columns that are not present in all
#' files are removed by intersecting the column names across all data frames.
#' The remaining data frames are row-bound into a single data frame, and any
#' factor columns are converted to character.
#'
#' @return A data frame containing all sample lists combined across files, or
#'   \code{NULL} if no sample lists are found and
#'   \code{erroronmissing = FALSE}.
#'
#' @examples
#' \dontrun{
#' pth <- setpaths(thissubdir = "NP_Pos")
#'
#' ## Default behavior: return NULL with a warning if nothing is found
#' samplelist <- readsamplelists(pth)
#'
#' ## Fail with an error if no sample lists are found
#' samplelist <- readsamplelists(pth, erroronmissing = TRUE)
#' }
#'
#' @export
readsamplelists <- function(pth,
                            samplefilters = NULL,
                            annotation = FALSE,
                            erroronmissing = FALSE) {

  if (annotation == FALSE) {
    logging <- setlogging(pth, "data")
    fpath <- pth$data$meta
    csvfiles <- list.files(pth$data$meta, full.names = TRUE, pattern = "*.csv")
    logging$data$samplelists <- basename(csvfiles)

    lsts <- lapply(csvfiles, read.csv, header = TRUE, sep = ",")
    names(lsts) <- logging$data$samplelists
  } else {
    load(pth$logging)
    csvfiles <- list.files(
      pth$Annotation,
      full.names = TRUE,
      pattern = "^[^~$].*\\.xlsx$"
    )
    tmplsts <- lapply(csvfiles, readxl::read_excel, col_names = TRUE)
    tmplsts <- lapply(tmplsts, data.frame)
    names(tmplsts) <- basename(csvfiles)
    lsts <- list()
    fpath <- pth$Annotation
    hds <- c("Sample.Type", "Sample.ID", "Comment", "File.Name")
    for (df in tmplsts) {
      if (all(hds %in% names(df))) {
        lsts <- append(lsts, list(df))
      }
    }
  }

  if (length(lsts) == 0) {
    if (erroronmissing) {
      stop("ERROR: No samplelists in ", fpath)
    } else {
      warning("WARNING: No samplelists in ", fpath, " returning NULL")
      return(NULL)
    }
  }

  for (file in names(lsts)) {
    lsts[[file]]$csv <- file
  }

  # remove columns not present in all files
  cols <- Reduce(intersect, lapply(lsts, names))
  for (file in names(lsts)) {
    lsts[[file]] <- lsts[[file]] %>% dplyr::select(all_of(cols))
  }

  samplelist <- do.call(rbind, lsts)

  samplelist %>%
    mutate(across(where(is.factor), as.character)) -> samplelist

  return(samplelist)
}


#' Read Sample Filters
#'
#' Reads sample filters from a specified file path.
#'
#' @param filepath The location of 'samplefilters.tsv'. Default is `"../../../Data/Meta"`.
#' @return A data frame containing the sample filters, or `NULL` if no filters are defined.
#' @examples
#' \dontrun{
#' filters <- readsamplefilters()
#' }
#' @export
readsamplefilters <- function(filepath = "../../../Data/Meta", verbose = FALSE) {
  
  samplefilters <- lipidomics_settings("samplefilters.tsv", filepath = filepath, as.list = FALSE,
                                       verbose = verbose)
  
  if (!is.null(samplefilters)) {
    samplefilters <- samplefilters %>% dplyr::filter(!(is.na(value) | value == ""))
    if (nrow(samplefilters) == 0) {
      samplefilters <- NULL
    } else if(verbose) {
      message("Filtering out samples where:")
      for( i in 1:nrow(samplefilters)) {
        message("'",samplefilters$variable[i],"' == '",
                samplefilters$value[i],"' Reason: ",
                samplefilters$description[i])
      }
      
    }
  }
  
  return(samplefilters)
}




#' Filter Samples Based on Criteria
#'
#' Filters a list of samples by removing entries that match specified criteria.
#'
#' @param pth A list of paths within the ENCORE sFSS for quick access.  Used here for logging and saving filtered data.
#' @param samplelist A data frame containing the samples to be filtered.
#' @param samplefilters A data frame with variables and values to filter out from `samplelist`. The `variable` column specifies the column name to filter, and the `value` column specifies the value to be filtered out.
#' @param step A character string indicating the step of the filtering process. Default is `"init"`.
#' @return A filtered data frame with samples that do not match the specified `samplefilters`.
#' @details This function iterates over the `samplefilters` data frame to remove samples from `samplelist` that match the criteria.
#' If `step` is `"init"`, it logs the removed samples and the updated sample list.
#' @examples
#' \dontrun{
#' # Example: Filter samples based on specified criteria
#' pth <- list(logging = "path/to/logging/file")
#' samplelist <- data.frame(ID = 1:5, Mode = c("A", "B", "A", "B", "C"), Value = c(10, 20, 30, 40, 50))
#' samplefilters <- data.frame(variable = "Mode", value = "B")
#' filtered_samples <- filtersamples(pth, samplelist, samplefilters)
#' }
#' @export
filtersamples <- function(pth, samplelist, samplefilters, step = "init",
                          verbose = FALSE) {
  logging <- setlogging(pth, "data")
  
  if (!is.null(samplefilters)) {
    # Ignore these samples (i.e., remove them from the samplelist)
    cnames <- colnames(samplelist)
    
    removed <- data.frame()
    if (!is.null(samplefilters)) {
      if(verbose) message("Filtering out samples where:")
      samplefilters$variable <- gsub(' ', '.', samplefilters$variable)
      for (i in 1:nrow(samplefilters)) {  # for-loop over rows
        key <- samplefilters[i, "variable"]
        if(verbose) message("'",samplefilters$variable[i],"' == '",
                            samplefilters$value[i],"' Reason: ",
                            samplefilters$description[i])
        if (key %in% cnames) {
          value <- samplefilters[i, "value"]
          removed <- rbind(removed, samplelist[samplelist[key] == value, ])
          if(verbose) {
            for(k in which(samplelist[key] == value)) {
              message("  Removed (", modeformat(samplelist$Mode[k],0),
                      "): '",samplelist$Group.Label[k],
                      "' sample: '", samplelist$Sample.Name[k],"'"
              )
            }
          }
          samplelist <- samplelist[samplelist[key] != value, ]
        }
      }
      if (step == "init") {
        logging$data$removed <- removed
      }
    }
  }
  if (step == "init") {
    logging$data$samplelist <- samplelist
    logging$modes <- unique(samplelist$Mode)
    save(logging, file = pth$logging)
  }
  return(samplelist)
}



#' Convert List of Paths to Relative Paths
#'
#' Converts a list of paths within the ENCORE sFSS to relative paths from a specified directory.
#' This function only works with '/' as the path separator.
#'
#' @param pth A list of paths within the ENCORE sFSS for quick access. If `NULL`, the function initializes it using `setpaths()`.
#' @param indir A character string representing the path from the root directory. This can be a directory or a file path.
#' @param indironly A character string representing a full path. If provided, the function will return only the relative path for this directory.
#' @return A list of relative paths from `indir`. If `indironly` is specified, only the relative path for this directory is returned.
#' @details This function calculates relative paths by removing the root part of the paths and adjusting them based on the given `indir`.
#' If `indir` is a file, only its directory part is considered. The function handles absolute paths by removing the `pth$root` prefix.
#' Trailing slashes in `indir` are removed to standardize the paths. 
#' 
#' @examples
#' \dontrun{
#' # Example 1: Convert list of paths with directory input
#' pth <- list(root = "/home/user/project", data = "/home/user/project/data/file.txt")
#' indir <- "/home/user/project/data"
#' relativepaths(pth, indir)
#'
#' # Example 2: Convert list of paths with file input
#' indir <- "/home/user/project/data/file.txt"
#' relativepaths(pth, indir)
#'
#' # Example 3: Convert list of paths and return only the relative path for a specific directory
#' indironly <- "/home/user/project/specific"
#' relativepaths(pth, indir, indironly)
#' }
#' @export
relativepaths <- function(pth, indir, indironly = NULL) {
  if (is.null(pth)) {
    pth <- setpaths()
  }
  # If indir is an absolute path: remove pth$root
  if (str_detect(indir, pth$root)) {
    indir <- gsub(paste(pth$root, '/', sep = ''), "", indir)
  }
  
  # Only get the directory part (if indir is a file)
  tstdir <- paste(pth$root, '/', indir, sep = '')
  
  pth[["indir"]] <- indironly
  relpth <- pth
  
  if (!dir.exists(tstdir)) {
    indir <- gsub(paste(pth$root, '/', sep = ''), "", dirname(tstdir))
  }
  
  # Remove trailing '/' (if present)
  if (stringr::str_sub(indir, -1) == '/') {
    indir <- stringr::str_sub(indir, end = -2)
  }
  # Handle root path
  if (indir == pth$root) {
    for (field in names(pth)) {
      if (is.list(pth[[field]])) {
        for (subfield in names(pth[[field]])) {
          relpth[[field]][[subfield]] <- gsub(indir, ".", relpth[[field]][[subfield]])
        }
      } else {
        relpth[[field]] <- gsub(indir, ".", relpth[[field]])
      }
    }
    return(relpth)
  }
  
  parts <- c(pth$root, str_split_1(indir, "/"))
  depth <- length(parts)
  prepath <- ""
  
  for (d in depth:1) {
    abspath <- paste(c(parts[1:d]), collapse = '/')
    for (field in names(pth)) {
      if (is.list(pth[[field]])) {
        for (subfield in names(pth[[field]])) {
          relpth[[field]][[subfield]] <- gsub(abspath, prepath, relpth[[field]][[subfield]])
          # Remove first character if it is "/"
          if (substring(relpth[[field]][[subfield]], 1, 1) == '/') {
            relpth[[field]][[subfield]] <- substring(relpth[[field]][[subfield]], 2)
          }
        }
      } else {
        relpth[[field]] <- gsub(abspath, prepath, relpth[[field]])
        # Remove first character if it is "/"
        if (substring(relpth[[field]], 1, 1) == '/') {
          relpth[[field]] <- substring(relpth[[field]], 2)
        }
      }
    }
    if (d == depth) {
      prepath <- ".."
    } else {
      prepath <- paste(prepath, "..", sep = "/")
    }
  }
  
  if (!is.null(indironly)) {
    return(relpth["indir"])
  } else {
    return(relpth)
  }
}



#' Get Relative Path
#'
#' Computes the relative path from one directory or file to another.
#'
#' @param from A character string representing the starting directory or file.
#' @param to A character string representing the target directory or file.
#' @return A character string representing the relative path from `from` to `to`.
#' @details This function calculates the relative path between two file system locations. If `from` does not exist as a directory, it considers `from` to be a file and uses its parent directory.
#' @examples
#' \dontrun{
#' # Example 1: From a directory to another directory
#' getrelpath("/home/user/docs", "/home/user/photos")
#'
#' # Example 2: From a file to a directory
#' getrelpath("/home/user/docs/report.txt", "/home/user/photos")
#' }
#' @export
getrelpath <- function(from, to) {
  if(!dir.exists(from)) {
    from <- dirname(from)
  }
  fromparts <- str_split_1(from,'/')
  toparts <- str_split_1(to,'/')
  endparts <- NULL
  startparts <- NULL
  for(idx in 1:min(length(toparts),length(fromparts))) {
    if(fromparts[idx]!=toparts[idx]) {
      break
    }
  }
  
  toparts <- toparts[idx:length(toparts)]
  fromparts <- fromparts[idx:length(fromparts)]
  
  return(paste(c(rep('..',length(fromparts)),toparts),collapse ='/'))
}


#' MATLAB Lines Colormap
#'
#' Generates a colormap where the first 7 colors are from the "MATLAB lines" colormap, followed by additional colors.
#'
#' @return A character vector of hex color codes where the first 7 colors are from the "MATLAB lines" colormap.
#' @examples
#' colors <- matlabcolors()
#' print(colors)
#' @export
matlabcolors <- function() {
  matlab <- c('#0072BD', '#D95319', '#EDB120', '#7E2F8E', '#77AC30', '#4DBEEE',
              '#A2142F', '#FF80C0', '#FF8000', '#00FF00', '#8000FF', '#C0C0C0',
              '#00FFFF', "red", "#999999", "#E69F00", "#56B4E9", "#009E73",
              "#F0E442", "#0072B2", "#D55E00", "#CC79A7")
  
  return(matlab)
}

#' List of Logged Information
#'
#' Creates or updates a logging list with specified sublists of logged information.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param newlist A sublist of logged information to be added. Can be a single name or a vector of two names.
#'
#' @return A logging list of logged information. If `newlist` is not `NULL`, the logging list contains `newlist` as a member.
#' @examples
#' \dontrun{
#' pth <- setpaths(thissubdir = "PreProcessing")
#' logging <- setlogging(pth, newlist = "data")
#' logging <- setlogging(pth, newlist = c("data", "samplelists"))
#' }
#' @export
setlogging <- function(pth, newlist = NULL) {
  if ("logging" %in% names(pth)) {
    load(pth$logging)
  } else {
    logging <- pth
  }
  
  if (!is.null(newlist)) {
    if (length(newlist) == 1) {
      if (!(newlist %in% names(logging))) {
        logging[[newlist]] <- list()
      }
    } else if (length(newlist) == 2) {
      if (!(newlist[1] %in% names(logging))) {
        logging[[newlist[1]]] <- list()
      }
      if (!(newlist[2] %in% names(logging[[newlist[1]]]))) {
        logging[[newlist[1]]][[newlist[2]]] <- list()
      }
    } else {
      stop("Error in setlogging: maximum length of newlist is 2")
    }
  }
  return(logging)
}

#' Initialize Project Logging
#'
#' Initializes logging by reading project information from a template if present. 
#' This function sets up logging with system information, git information, 
#' and project details from a specified template.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' 
#' @return Updated logging list with project information.
#' @export
#'
#' @examples
#' \dontrun{
#' pth <- setpaths(thissubdir = "PreProcessing")
#' initproject(pth)
#' }


#' Read the project block from a LipidEncore project-form HTML
#'
#' LipidEncore (the ENCORE lipidomics start-folder builder) files the project
#' form as \code{Data/Meta/Template/Project_Form_<code>.html}, carrying a
#' machine-readable \code{<pre id="project-form-json">} block. This returns the
#' \code{project} element of that JSON, or \code{NULL} when it cannot be read.
#' It is the HTML counterpart of the legacy "Required information" xlsx sheet.
#'
#' @param file Path to the project-form HTML file.
#'
#' @return A named list (the \code{project} object), or \code{NULL}.
#'
#' @noRd
#'
read_projectform_html <- function(file) {
  txt <- tryCatch(
    paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    error = function(e) NULL
  )
  if (is.null(txt)) return(NULL)

  json <- NA_character_

  # Prefer a real HTML parser (xml2 is pulled in by roxygen2, already loaded by
  # init_lipidspipeline.R): it resolves the HTML entities the JSON is escaped
  # with. Fall back to a plain regex + manual unescape if xml2 is unavailable.
  if (requireNamespace("xml2", quietly = TRUE)) {
    node <- tryCatch(
      xml2::xml_find_first(xml2::read_html(file), '//pre[@id="project-form-json"]'),
      error = function(e) NULL
    )
    if (!is.null(node) && !inherits(node, "xml_missing")) {
      json <- xml2::xml_text(node)
    }
  }
  if (is.na(json)) {
    m <- regmatches(txt, regexpr('(?s)<pre id="project-form-json">.*?</pre>', txt, perl = TRUE))
    if (length(m) == 1) {
      json <- sub('</pre>$', '', sub('^<pre id="project-form-json">', '', m))
      for (ent in list(c("&quot;", '"'), c("&#34;", '"'), c("&#x27;", "'"),
                       c("&#39;", "'"), c("&lt;", "<"), c("&gt;", ">"), c("&amp;", "&"))) {
        json <- gsub(ent[1], ent[2], json, fixed = TRUE)
      }
    }
  }
  if (is.na(json) || !nzchar(json)) return(NULL)

  form <- tryCatch(rjson::fromJSON(json), error = function(e) NULL)
  if (is.null(form) || is.null(form$project)) return(NULL)
  form$project
}


#' Init logging reads project information from template (if present)
#'
#' @param pth - A list of paths inside the ENCORE sFSS for quick access
#'
#' @export
#'
initproject <- function(pth) {
  logging <- setlogging(pth)
  
  os <- Sys.info()['sysname']
  # HPC context (Slurm job submitted by lipidspipeline.sh/run_once.sh, run in
  # an Apptainer image); empty on a desktop
  slurm <- Sys.getenv(c("SLURM_CLUSTER_NAME", "SLURM_JOB_ID", "SLURMD_NODENAME",
                        "SLURM_CPUS_ON_NODE", "SLURM_MEM_PER_NODE",
                        "IMAGE_LOCATION", "APPTAINER_CONTAINER", "SINGULARITY_CONTAINER"))
  slurm <- as.list(slurm[nzchar(slurm)])
  if (!os %in% names(logging)) {
    logging[[os]] <- as.list(Sys.info())
    logging[[os]]$session <- session_info()
    if (length(slurm) > 0) {
      logging[[os]]$hpc <- slurm
      logging[[os]]$hpc$jobs <- slurm$SLURM_JOB_ID
    }
  } else if (!is.null(slurm$SLURM_JOB_ID) && !is.null(logging[[os]]$hpc) &&
             !slurm$SLURM_JOB_ID %in% logging[[os]]$hpc$jobs) {
    # later jobs of the same chain
    logging[[os]]$hpc$jobs <- c(logging[[os]]$hpc$jobs, slurm$SLURM_JOB_ID)
  }

  if (dir.exists(paste(pth$root, ".git", sep = "/"))) {
    git <- function(args) {
      out <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(pth$root), args),
                                               stdout = TRUE, stderr = FALSE)),
                      error = function(e) character(0))
      if (!is.null(attr(out, "status"))) character(0) else out
    }
    commit <- git(c("log", "-1", "--format=%H"))
    # only (re)record when git answers, so a run without git keeps what was logged
    if (length(commit) == 1) {
      # every template version that ran in this project, with the OS and the
      # time it was first used: the latest version need not be the one that
      # made the earlier results (e.g. preprocessing on Linux, html later)
      runs <- logging$git$runs
      logging$git <- list()
      logging$git$log <- git(c("log", "-10"))
      logging$git$remote <- str_extract(git(c("remote", "-v"))[1], "https.*git")
      logging$git$commit <- commit
      logging$git$date <- git(c("log", "-1", "--format=%cd"))
      logging$git$describe <- git(c("describe", "--tags", "--always"))
      if (is.null(runs) || !any(runs$commit == commit & runs$os == os)) {
        runs <- rbind(runs, data.frame(
          describe = if (length(logging$git$describe) == 1) logging$git$describe else substr(commit, 1, 7),
          commit = commit, os = unname(os), first = format(Sys.time(), "%Y-%m-%d %H:%M"),
          stringsAsFactors = FALSE))
      }
      logging$git$runs <- runs
    }
  }
  
  logging <- setlogging(logging, "project")
  
  if (!"date" %in% names(logging$project)) {
    logging$project$date <- format(Sys.Date(), "%d %b %Y")
  }
  
  template_path <- setdir(pth$data$meta, "Template")
  template_files <- list.files(template_path, full.names = TRUE,
                               pattern = "^[^~$].*\\.(xlsx|html?)$")
  logging <- setlogging(logging, "data")
  logging$data$template <- basename(template_files)

  xlsx_template <- grep("\\.xlsx$", template_files, value = TRUE)
  html_template <- grep("\\.html?$", template_files, value = TRUE)

  if (length(xlsx_template) > 0) {
    template <- xlsx_template[1]
    data <- data.frame(readxl::read_xlsx(template, sheet = "Required information", col_names = FALSE, .name_repair = "unique_quiet"))
    data <- data[!is.na(data[, 1]), ]
    rownames(data) <- data[, 1]
    data[, 3] <- NULL

    logging$project$number <- data["Projectnumber", 2]
    logging$project$name <- data["Project name", 2]
    logging$project$goal <- data["Background / goal of the study", 2]
    logging$project$design <- data["Statistical setup / data design", 2]
    logging$project$researcher <- data["Email contact (researcher)", 2]
    logging$project$responsible <- data["Email responsible researcher (PI, if applicable)", 2]

    str <- paste('[', logging$project$researcher, '](mailto:', logging$project$researcher, ')', sep = '')
    str <- paste('[', logging$project$responsible, '](mailto:', logging$project$responsible, ')', sep = '')

  } else if (length(html_template) > 0) {
    # LipidEncore writes the project form as Project_Form_<code>.html, carrying
    # the same six "Required information" fields in a machine-readable
    # <pre id="project-form-json"> block.
    template <- html_template[1]
    project <- read_projectform_html(template)
    if (is.null(project)) {
      warning(paste("WARNING: no readable project-form JSON in", template))
    } else {
      emptyToNA <- function(x) {
        if (is.null(x) || length(x) == 0 || !nzchar(trimws(as.character(x[1])))) NA
        else as.character(x[1])
      }
      logging$project$number <- emptyToNA(project$projectNumber)
      logging$project$name <- emptyToNA(project$projectName)
      logging$project$goal <- emptyToNA(project$background)
      logging$project$design <- emptyToNA(project$statisticalSetup)
      logging$project$researcher <- emptyToNA(project$researcherEmail)
      logging$project$responsible <- emptyToNA(project$piEmail)
    }

  } else {
    warning(paste("WARNING:", "no template found in", template_path))
  }
  
  # Project code in the folder name: a P/D-number (26P0049 / 26D0011) or a
  # temporary CFM code (CFM-F5YB32). Same set as LipidEncore's
  # classify_project_code().
  code_pat <- "\\d{2}[PD]\\d{4}|CFM-[A-Za-z0-9]{4,8}"
  if (!"number" %in% names(logging$project) || is.na(logging$project$number)) {
    logging$project$number <- str_extract(pth$projectname, code_pat)
  }
  if (!"name" %in% names(logging$project) || is.na(logging$project$name)) {
    logging$project$name <- str_replace(pth$projectname, paste0("(", code_pat, ")(_|\\s)*"), "")
  }
  logging$project$title <- sprintf("%s %s", logging$project$number, logging$project$name)
  
  save(logging, file = pth$logging)
}


#' Bioinformatician shown on the HTML pages
#'
#' The bioinformatician is the user of the first run under Windows (stored by
#' initproject() in logging$Windows), so a later run under Linux (WSL, HPC
#' cluster) does not replace it with the user name inside the container.
#' Without a Windows run it is the current user. Name and e-mail address come
#' from users_local.tsv in .htmlconf when that file lists the user, otherwise
#' from users.tsv. users_local.tsv is not part of the repository: a facility
#' can put its own list there when a project is created.
#'
#' @param pth - A list of paths inside the ENCORE sFSS for quick access
#' @param logging - The run log (loaded from pth$logging)
#' @param subject - Subject of the e-mail link
#'
#' @return HTML: an e-mail link with name and address, or the bare user name
#' @export
#'
bioinformatician <- function(pth, logging, subject = "") {
  user <- logging$Windows$user
  if (is.null(user) || is.na(user) || !nzchar(user)) {
    user <- Sys.info()[["user"]]
  }
  users <- NULL
  for (file in file.path(pth$htmlconf, c("users_local.tsv", "users.tsv"))) {
    if (file.exists(file)) {
      tbl <- read.csv(file, sep = "\t", colClasses = "character")
      users <- rbind(users, tbl[, c("User", "Name", "Email")])
    }
  }
  if (!is.null(users)) {
    # Windows user names are not case sensitive
    users <- users[!is.na(users$User) & tolower(users$User) == tolower(user), , drop = FALSE]
  }
  if (is.null(users) || nrow(users) == 0) {
    return(user)
  }
  paste0("<a href=\"mailto:", users$Email[1], "&subject=", subject, "\">",
         users$Name[1], " &lt;", users$Email[1], "&gt;</a>")
}


#' Read/Write Settings File
#'
#' This function reads or writes a settings file in TSV format. It allows for various output formats
#' including dataframes and lists, and can create separate variables in the global environment.
#'
#' @param filename Character string specifying the name of the settings file (default: "Settings.tsv").
#' @param filepath Character string specifying the path of the settings file (default: "../Settings").
#' @param as.list Logical value indicating if the result should be returned as a list (default: FALSE).
#' @param outvars Logical value indicating if separate variables should be created in the global environment (default: FALSE).
#' @param numeric Logical value indicating if the function should attempt to convert values to numeric or logical (default: FALSE).
#' @param write Dataframe to write to file if not NULL (default: NULL).
#' @param retval Logical value indicating if an empty result should be returned when the file is empty or non-existent (default: FALSE).
#'
#' @return A dataframe or list containing the settings, or NULL if the file does not exist and retval is FALSE.
#' @export
#'
#' @examples
#' # Read settings into a dataframe
#' settings_df <- lipidomics_settings()
#'
#' # Read settings into a list
#' settings_list <- lipidomics_settings(as.list = TRUE)
#'
#' # Write settings to a file
#' lipidomics_settings(write = settings_df)
lipidomics_settings <- function(filename = "Settings.tsv", filepath = "../Settings",
                                as.list = FALSE, outvars = FALSE, numeric = FALSE,
                                split = FALSE,
                                write = NULL, retval = FALSE, empty = list(NULL),
                                verbose = FALSE) {
  # Construct the full file path
  file <- file.path(filepath, filename)
  if(verbose) {
    message("Reading settings file: \n", file, "...")
  }
  # If write is not NULL, write the dataframe to file and return
  if (!is.null(write)) {
    write.table(write, file = file, sep = "\t", row.names = FALSE, quote = FALSE)
    return(invisible())
  }
  
  # Check if the file exists
  if (!file.exists(file)) {
    if (retval) {
      return(if (as.list) list() else data.frame())
    } else {
      return(NULL)
    }
  }
  
  # Read the settings file
  settings <- read.csv(file, sep = "\t", stringsAsFactors = FALSE)
  
  # Handle empty settings file
  if (nrow(settings) == 0) {
    if (retval) {
      return(if (as.list) list() else data.frame())
    } else {
      return(NULL)
    }
  }
  
  # Set row names if 'variable' column has unique values
  if (length(unique(settings$variable)) == nrow(settings)) {
    rownames(settings) <- settings$variable
  }
  
  # Initialize variables list
  variables <- list()
  
  # Process each row in the settings dataframe
  for (i in seq_len(nrow(settings))) {
    value <- settings[i, "value"]
    if (numeric) {
      # Convert to logical if possible, otherwise to numeric
      if (value %in% c("TRUE", "FALSE")) {
        val <- as.logical(value)
      } else if(value == "") {
        val <- empty
      } else {
        val <- suppressWarnings(as.numeric(value))
        if (is.na(val)) val <- value
      }
      if(is.character(val) && split == TRUE && length(value) > 0) {
        val <- unlist(str_split(value,";|\\|"))
      }
    } else {
      val <- value
    }
    variables[[settings[i, "variable"]]] <- val
  }
  
  # Create variables in the global environment if outvars is TRUE
  if (outvars) {
    list2env(variables, envir = .GlobalEnv)
  }
  
  # Return the result as a list or dataframe based on as.list parameter
  if (as.list) {
    return(variables)
  } else {
    return(settings)
  }
}

#' Read/Write Lipidomics Settings File with Convenient Defaults compared to lipidomics_settings
#'
#' This function reads or writes a settings file in TSV format. It supports various output formats, including dataframes and lists, and can handle numeric and logical conversions.
#'
#' @param filename Character string specifying the name of the settings file (default: "Settings.tsv").
#' @param filepath Character string specifying the path of the settings file (default: "../Settings").
#' @param as.list Logical value indicating if the result should be returned as a list (default: TRUE).
#' @param numeric Logical value indicating if the function should attempt to convert values to numeric or logical (default: TRUE).
#' @param write Dataframe to write to the file if not NULL (default: NULL).
#' @param retval Logical value indicating if an empty result should be returned when the file is empty or non-existent (default: FALSE).
#' @return A dataframe or list containing the settings, or NULL if the file does not exist and retval is FALSE.
#' @export
#'
#' @examples
#' # Read settings into a dataframe
#' settings_df <- lipidomics_settings0()
#'
#' # Read settings into a list
#' settings_list <- lipidomics_settings0(as.list = TRUE)
#'
#' # Write settings to a file
#' lipidomics_settings0(write = settings_df)
lipidomics_settings0 <- function(filename = "Settings.tsv", filepath = "../Settings",
                                 as.list = TRUE, numeric = TRUE,
                                 write = NULL, retval = FALSE) {
  # Construct the full file path
  file <- file.path(filepath, filename)
  
  # If write is not NULL, write the dataframe to file and return
  if (!is.null(write)) {
    write.table(write, file = file, sep = "\t", row.names = FALSE, quote = FALSE)
    return(invisible())
  }
  
  # Check if the file exists
  if (!file.exists(file)) {
    if (retval) {
      return(if (as.list) list() else data.frame())
    } else {
      return(NULL)
    }
  }
  
  # Read the file
  df <- read.csv(file, sep = "\t", stringsAsFactors = FALSE)
  
  # Handle empty file
  if (nrow(df) == 0) {
    if (retval) {
      return(if (as.list) list() else data.frame())
    } else {
      return(NULL)
    }
  }
  
  # Set row names if 'variable' column has unique values
  if (length(unique(df$variable)) == nrow(df)) {
    rownames(df) <- df$variable
  }
  
  # Initialize the list
  lst <- list()
  
  # Process each row in the dataframe
  for (i in seq_len(nrow(df))) {
    value <- df[i, "value"]
    if (numeric) {
      if(df[i, "variable"] == "filters") {
        val <- string2filters(value)
      } else {
        
        # Convert to logical if possible, otherwise to numeric
        if (value %in% c("TRUE", "FALSE")) {
          val <- as.logical(value)
        } else if (is.na(value) || value == "") {
          val <- NULL
        } else {
          val <- suppressWarnings(as.numeric(value))
          if (is.na(val)) val <- value
        }
        # Split the value if it's a character and splitting is needed
        if (is.character(val) && !is.na(val) && any(grepl(";|\\|", value))) {
          value <- unlist(strsplit(value, ";|\\|"))
          val <- suppressWarnings(as.numeric(value))
          if(any(is.na(val))) {
            val[is.na(val)] <- value[is.na(val)]
          }
        }
      }
    } else {
      val <- value
    }
    lst[[df[i, "variable"]]] <- val
  }
  
  # Return the result as a list or dataframe based on the as.list parameter
  if (as.list) {
    return(lst)
  } else {
    return(df)
  }
}

#' Read Sheet from Annotation Results Workbook
#'
#' This function reads data from a specified sheet in an annotation results workbook.
#'
#' @param pth List, a list of paths inside the ENCORE sFSS for quick access.
#' @param file Character, the relative path to the annotation results workbook. Default is "Processing/Annotation/MS_data.xlsx".
#' @param sheet Character, the sheet name containing the data to read. Default is "Primary list (normalized)".
#' @param as.list Logical, if TRUE, the data is returned as a list. Default is FALSE.
#'
#' @return Data frame containing the data from the specified sheet in the workbook.
#' @export
#'
#' @examples  
#' \dontrun{
#' pth <- list(root = "/path/to/root")
#' msdata <- read_msdataxlsx(pth, file = "Processing/Annotation/MS_data.xlsx", sheet = "Primary list (normalized)")
#' }
#' 
read_msdataxlsx <- function(pth,
                            file = "Processing/Annotation/MS_data.xlsx",
                            sheet = "Primary list (normalized)", 
                            as.list = FALSE) {
  # Construct the full path to the Excel file
  xlfile <- file.path(pth$root, file)
  
  # Read the specified sheet from the Excel file into a data frame
  MS_data <- data.frame(readxl::read_excel(xlfile, sheet = sheet, col_names = TRUE),
                        stringsAsFactors = FALSE)
  if(grepl("\\(normalized\\)$", sheet)) {
    raw <- data.frame(readxl::read_excel(xlfile,
                                         sheet = str_replace(sheet,"normalized","raw"),
                                         col_names = TRUE),
                      stringsAsFactors = FALSE)
    
    # Remove rows where raw$name ends with "(IS)" these are not present in normalized
    raw <- raw[!grepl("\\(IS\\)$", raw$name), ]
    
    # match on name, and also on adduct and column when the sheet has them: in
    # the Equivalents sheets a name occurs once per adduct/column, so matching
    # on name alone assigns the wrong adduct, column, m/z and RT
    keycols <- intersect(c("name", "adduct", "column"), names(MS_data))
    rowkey <- function(d) do.call(paste, c(unname(as.list(d[keycols])), sep = "\r"))
    raw <- raw[match(rowkey(MS_data), rowkey(raw)), ]

    MS_data$m.z <- raw$m.z
    MS_data$RT <- raw$RT
    MS_data$adduct <- raw$adduct
    MS_data$column <- raw$column
    MS_data$IS <- raw$IS
  }
  # Optionally return the data as a list
  if (as.list) {
    return(as.list(MS_data))
  }
  
  return(MS_data)
}


#' Write MS_data.xlsx for the Statistics Pipeline without Excluded Groups
#'
#' The statistics pipeline cannot handle the blank groups. This function copies
#' the annotation results workbook and removes, on every sheet, the columns of
#' the sample groups whose samples are all excluded by \code{filters} (default:
#' the samples with Sample.Type "blank"). The groups are recognised by the
#' second row of a sheet, which holds the group of each sample column. Sheets
#' without such columns are left as they are.
#'
#' @param infile Character, full path of the annotation results workbook (MS_data.xlsx).
#' @param outfile Character, full path of the workbook to write.
#' @param samplelist Data frame with all samples (not filtered), with the column
#'   \code{groupcol} and the columns used in \code{filters}.
#' @param filters List with sublists \code{include} and \code{exclude}, as returned
#'   by \code{string2filters()}. A group is removed when none of its samples passes
#'   the filters. Default: \code{string2filters("Sample.Type!=blank")}.
#' @param groupcol Character, the column of \code{samplelist} with the sample group.
#'   Its values, with underscores read as spaces, are the group labels in the
#'   workbook. Default is "Comment".
#' @param verbose Logical, if TRUE report the removed groups. Default is TRUE.
#'
#' @return Invisibly, a character vector with the removed groups as labelled in the workbook.
#' @export
#'
#' @examples
#' \dontrun{
#' msdata_for_statistics("Processing/Annotation/MS_data.xlsx",
#'                       "Processing/Statistics/Data/MS_data.xlsx",
#'                       readsamplelists(pth))
#' }
msdata_for_statistics <- function(infile, outfile, samplelist,
                                  filters = string2filters("Sample.Type!=blank"),
                                  groupcol = "Comment", verbose = TRUE) {
  if (is.null(filters)) {
    filters <- string2filters("Sample.Type!=blank")
  }
  for (key in c(groupcol, names(filters$exclude), names(filters$include))) {
    if (!key %in% names(samplelist)) {
      stop("msdata_for_statistics: no column '", key, "' in the sample lists")
    }
  }

  # samples that pass the filters
  keep <- rep(TRUE, nrow(samplelist))
  for (key in names(filters$exclude)) {
    keep <- keep & !(samplelist[[key]] %in% filters$exclude[[key]])
  }
  for (key in names(filters$include)) {
    keep <- keep & samplelist[[key]] %in% filters$include[[key]]
  }

  # remove a group only when none of its samples passes the filters
  groups <- samplelist[[groupcol]]
  removed <- unique(groups[!keep])
  partial <- removed[removed %in% groups[keep]]
  if (length(partial) > 0) {
    warning("msdata_for_statistics: group(s) ", paste(partial, collapse = ", "),
            " not removed, they also have samples that pass the filters")
  }
  removed <- setdiff(removed, partial)

  normlabel <- function(x) trimws(gsub("[_ ]+", " ", x))
  cell2char <- function(v) {
    if (length(v) == 0 || is.na(v)) NA_character_ else as.character(v)
  }
  # one column of cells to a vector: numeric when all cells are numbers or empty
  cells2vector <- function(cells) {
    empty <- vapply(cells, function(v) length(v) == 0 || is.na(v), logical(1))
    if (all(empty | vapply(cells, is.numeric, logical(1)))) {
      out <- rep(NA_real_, length(cells))
      out[!empty] <- vapply(cells[!empty], as.numeric, numeric(1))
      out
    } else {
      vapply(cells, cell2char, character(1))
    }
  }

  wb <- openxlsx2::wb_load(infile)
  found <- character()
  for (sheet in openxlsx2::wb_get_sheet_names(wb)) {
    cells <- readxl::read_excel(infile, sheet = sheet, col_names = FALSE,
                                col_types = "list", .name_repair = "minimal")
    if (nrow(cells) < 2 || length(removed) == 0) {
      next
    }
    grouprow <- vapply(cells, function(col) cell2char(col[[2]]), character(1))
    drop <- which(normlabel(grouprow) %in% normlabel(removed))
    if (length(drop) == 0) {
      next
    }
    found <- union(found, grouprow[drop])
    cells <- cells[, -drop]

    # rewrite the sheet: header and group row as text, below that one type per column
    wb <- openxlsx2::wb_clean_sheet(wb, sheet = sheet)
    header <- as.data.frame(lapply(cells, function(col) vapply(col[1:2], cell2char, character(1))),
                            stringsAsFactors = FALSE)
    wb <- openxlsx2::wb_add_data(wb, sheet = sheet, x = header, col_names = FALSE,
                                 start_row = 1, na.strings = NULL)
    if (nrow(cells) > 2) {
      body <- as.data.frame(lapply(cells, function(col) cells2vector(col[-(1:2)])),
                            stringsAsFactors = FALSE)
      wb <- openxlsx2::wb_add_data(wb, sheet = sheet, x = body, col_names = FALSE,
                                   start_row = 3, na.strings = NULL)
    }
    if (verbose) {
      message("  ", sheet, ": removed ", length(drop), " sample columns")
    }
  }
  openxlsx2::wb_save(wb, file = outfile, overwrite = TRUE)

  notfound <- removed[!normlabel(removed) %in% normlabel(found)]
  if (verbose) {
    message("MS_data.xlsx for statistics: ", outfile)
    message("  removed group(s): ",
            if (length(found) > 0) paste(found, collapse = ", ") else "none")
    if (length(notfound) > 0) {
      message("  not in ", basename(infile), ": ", paste(notfound, collapse = ", "))
    }
  }
  return(invisible(found))
}


#' Read a Sample List (csv) as Text, without the Filtered Samples
#'
#' Reads a sample list from Data/Meta with all cells as text and the column
#' names as they are ("Sample Name"), and removes the samples that
#' \code{samplefilters} removes. The filters work as in \code{filtersamples()}:
#' a sample is removed when its value in the column \code{variable} equals
#' \code{value} (a space in \code{variable} matches a space or a dot).
#'
#' @param csvfile Character, full path of the sample list (csv).
#' @param samplefilters Data frame from \code{readsamplefilters()}, or NULL
#'   (no filters).
#'
#' @return A data frame of character columns, with attribute \code{"removed"}:
#'   the number of samples removed by the filters.
#' @noRd
read_samplelist_csv <- function(csvfile, samplefilters = NULL) {
  df <- read.csv(csvfile, header = TRUE, sep = ",", check.names = FALSE,
                 colClasses = "character", na.strings = NULL)
  keep <- rep(TRUE, nrow(df))
  if (!is.null(samplefilters)) {
    cols <- make.names(names(df))
    for (i in seq_len(nrow(samplefilters))) {
      j <- match(gsub(" ", ".", samplefilters$variable[i]), cols)
      if (!is.na(j)) {
        keep <- keep & trimws(df[[j]]) != trimws(samplefilters$value[i])
      }
    }
  }
  out <- df[keep, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "removed") <- sum(!keep)
  out
}


#' Write a Sample List (csv) as the xlsx that MATLAB reads
#'
#' Cells are typed as Excel would type them when opening the csv: numbers
#' (not those with a leading zero such as "001", or longer than 15 digits),
#' date/times ("2023-01-27 13:21:28", only when the whole column holds them),
#' empty cells and text. Strings are written as shared strings: MATLAB without
#' Excel (Linux) does not read inline strings.
#'
#' @param csvfile Character, full path of the sample list (csv, as in Data/Meta).
#' @param xlsxfile Character, full path of the xlsx to write.
#' @param sheet Character, name of the worksheet. Default: the csv file name
#'   without extension.
#' @param samplefilters Data frame from \code{readsamplefilters()}: the samples
#'   it removes are left out, as in the preprocessing. Default NULL (all
#'   samples).
#'
#' @return Invisibly, the number of samples (rows) written.
#' @export
samplelist2xlsx <- function(csvfile, xlsxfile,
                            sheet = tools::file_path_sans_ext(basename(csvfile)),
                            samplefilters = NULL) {
  df <- read_samplelist_csv(csvfile, samplefilters)
  sheet <- substr(gsub("[][*?/\\\\:]", "_", sheet), 1, 31)

  isnum <- function(v) {
    grepl("^-?(0|[1-9][0-9]*)(\\.[0-9]*)?([eE][-+]?[0-9]+)?$|^-?\\.[0-9]+$", v) &
      nchar(gsub("[^0-9]", "", sub("[eE].*$", "", v))) <= 15
  }
  isdate <- function(v) {
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}( [0-9]{2}:[0-9]{2}(:[0-9]{2})?)?$", v)
  }

  typed <- df
  mixed <- list()
  for (j in seq_along(df)) {
    v <- trimws(df[[j]])
    empty <- v == ""
    num <- isnum(v) & !empty
    if (all(num | empty)) {
      typed[[j]] <- ifelse(empty, NA_real_, suppressWarnings(as.numeric(v)))
    } else if (all(isdate(v) | empty)) {
      typed[[j]] <- as.POSIXct(ifelse(empty, NA_character_, v), tz = "UTC",
                               tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d"))
    } else {
      typed[[j]] <- ifelse(empty, NA_character_, df[[j]])
      if (any(num)) {
        mixed[[as.character(j)]] <- which(num)
      }
    }
  }

  wb <- openxlsx2::wb_workbook()
  wb <- openxlsx2::wb_add_worksheet(wb, sheet = sheet)
  wb <- openxlsx2::wb_add_data(wb, sheet = sheet, x = typed, na.strings = NULL,
                               inline_strings = FALSE)
  # a column with both numbers and text: the numbers as numbers, cell by cell
  for (j in names(mixed)) {
    for (i in mixed[[j]]) {
      wb <- openxlsx2::wb_add_data(wb, sheet = sheet, x = as.numeric(trimws(df[[as.integer(j)]][i])),
                                   dims = openxlsx2::wb_dims(i + 1, as.integer(j)),
                                   col_names = FALSE)
    }
  }
  tmp <- file.path(dirname(xlsxfile), paste0("~tmp_", basename(xlsxfile)))
  openxlsx2::wb_save(wb, file = tmp, overwrite = TRUE)
  if (!file.rename(tmp, xlsxfile)) {
    file.remove(tmp)
    stop("samplelist2xlsx: cannot write ", xlsxfile, " (open in Excel?)")
  }
  return(invisible(nrow(df)))
}


#' Prepare Processing/Annotation for the annotation in MATLAB
#'
#' Data/Meta holds the only version of the sample lists and of
#' internal_standards.tsv; MATLAB reads them in Processing/Annotation. This
#' function puts them there:
#' \itemize{
#'   \item every sample list in Data/Meta (csv) as \code{<name>_<Phase>.xlsx}
#'     (\code{DEV-EncoreBarth_samplelist_NP.csv} gives
#'     \code{DEV-EncoreBarth_samplelist_NP.xlsx}), with the phase from its
#'     column Phase, without the samples that \code{samplefilters.tsv} in
#'     Data/Meta removes (as in the preprocessing). Written when it is
#'     missing, older than the csv, or holds other samples (File Name) than
#'     the filtered csv, for instance after a change of samplefilters.tsv.
#'     MATLAB needs exactly one \code{*_<Phase>.xlsx} per phase: when another
#'     one exists, nothing is written for that phase (warning).
#'   \item \code{internal_standards.tsv} copied from Data/Meta, replacing a
#'     different copy in Processing/Annotation.
#' }
#'
#' @param pth List, the project paths from \code{setpaths()}.
#' @param verbose Logical, if TRUE report what is written. Default is TRUE.
#'
#' @return Invisibly, a character vector with the files written.
#' @export
prepare_annotation <- function(pth, verbose = TRUE) {
  setdir(dirname(pth$Annotation), basename(pth$Annotation))
  written <- character()
  samplefilters <- readsamplefilters(filepath = pth$data$meta)

  # the File Names in an existing xlsx, NULL when it cannot be read
  xlsxfilenames <- function(xlsx) {
    tryCatch({
      x <- readxl::read_excel(xlsx, col_types = "text", .name_repair = "minimal")
      if ("File Name" %in% names(x)) trimws(x[["File Name"]]) else NULL
    }, error = function(e) NULL)
  }

  csvfiles <- list.files(pth$data$meta, full.names = TRUE, pattern = "\\.csv$")
  phases <- vapply(csvfiles, function(f) {
    p <- unique(trimws(read.csv(f, header = TRUE, sep = ",", colClasses = "character")$Phase))
    p <- p[!is.na(p) & p != ""]
    if (length(p) == 1) p else NA_character_
  }, character(1))
  for (k in seq_along(csvfiles)) {
    csv <- csvfiles[k]
    phase <- phases[k]
    if (is.na(phase)) {
      warning("prepare_annotation: ", basename(csv), " has no single Phase, not converted to xlsx")
      next
    }
    if (sum(phases == phase, na.rm = TRUE) > 1) {
      warning("prepare_annotation: more than one sample list for ", phase, " in Data/Meta, none converted")
      next
    }
    stem <- sub(paste0("[_ -]?", phase, "$"), "", tools::file_path_sans_ext(basename(csv)))
    target <- file.path(pth$Annotation, paste0(stem, "_", phase, ".xlsx"))
    existing <- list.files(pth$Annotation, full.names = TRUE, ignore.case = TRUE,
                           pattern = paste0("^[^~].*_", phase, "\\.xlsx$"))
    others <- existing[tolower(basename(existing)) != tolower(basename(target))]
    if (length(others) > 0) {
      warning("prepare_annotation: ", paste(basename(others), collapse = ", "), " in ",
              pth$Annotation, "; ", basename(target), " not written (MATLAB needs exactly one *_",
              phase, ".xlsx)")
      next
    }
    filtered <- read_samplelist_csv(csv, samplefilters)
    nremoved <- attr(filtered, "removed")
    if (nrow(filtered) == 0) {
      warning("prepare_annotation: samplefilters.tsv removes all samples of ", basename(csv),
              ", ", basename(target), " not written")
      next
    }
    if (!file.exists(target) || file.mtime(csv) > file.mtime(target) ||
        !identical(xlsxfilenames(target), trimws(filtered[["File Name"]]))) {
      n <- samplelist2xlsx(csv, target, samplefilters = samplefilters)
      written <- c(written, target)
      if (verbose) {
        message("Sample list for MATLAB: ", target, " (", n, " samples",
                if (nremoved > 0) paste0(", ", nremoved, " removed by samplefilters.tsv"), ")")
      }
    }
  }

  isfile <- file.path(pth$data$meta, "internal_standards.tsv")
  target <- file.path(pth$Annotation, "internal_standards.tsv")
  if (file.exists(isfile)) {
    if (!file.exists(target) || tools::md5sum(isfile) != tools::md5sum(target)) {
      if (file.exists(target)) {
        warning("prepare_annotation: ", target, " differed from Data/Meta and is replaced",
                " (edit internal_standards.tsv in Data/Meta only)")
      }
      file.copy(isfile, target, overwrite = TRUE, copy.date = TRUE)
      written <- c(written, target)
      if (verbose) message("Internal standards for MATLAB: ", target)
    }
  } else {
    warning("prepare_annotation: no internal_standards.tsv in ", pth$data$meta)
  }
  return(invisible(written))
}


#' Read MS Data as a List
#'
#' This function reads MS data from an Excel file and returns it as a list.
#'
#' @param file Character, full filename of the MS_data.xlsx file.
#' @param primary Logical, if TRUE reads primary lists, if FALSE reads equivalent lists. Default is TRUE.
#' @param lipids Character vector, if not NULL, only select rows for these lipids. Default is NULL.
#' @param ISs Logical, if TRUE select IS rows. Default is FALSE.
#' @param mode Character, if not NULL, only select rows for lipids measured in this mode. Default is NULL.
#'
#' @return List, containing MS data information and intensities.
#' @export
#'
#' @examples
#' \dontrun{
#' msdata <- read_msdatalist(file = "path/to/MS_data.xlsx", primary = TRUE, mode = "RP_Pos")
#' }
read_msdatalist <- function(file, primary = TRUE, lipids = NULL, ISs = FALSE, mode = NULL) {
  
  pre <- ifelse(primary, "Primary list", "Equivalents")
  
  # Read raw data sheet
  msdata_raw <- data.frame(readxl::read_excel(file, sheet = paste(pre, "(raw)"), col_names = FALSE))
  colnames(msdata_raw) <- msdata_raw[1, ]
  idxintensities <- which(!is.na(msdata_raw[2, ]))
  
  MS_data <- list()
  MS_data$samplabs <- gsub(" ", "_", msdata_raw[1, idxintensities])
  MS_data$grouplabs <- gsub(" ", "_", msdata_raw[2, idxintensities])
  
  msdata_raw <- msdata_raw[-c(1, 2), ]
  rownames(msdata_raw) <- msdata_raw$name
  
  MS_data$intensities <- msdata_raw[, idxintensities]
  MS_data$info <- msdata_raw[, -idxintensities]
  
  # Add mode column
  MS_data$info <- MS_data$info %>%
    dplyr::mutate(mode = dplyr::case_when(
      # charge sign: the last character, also before a bracket as in [M-2H](2-)
      grepl("\\+\\)?$", adduct) ~ paste(column, "Pos", sep = "_"),
      grepl("-\\)?$", adduct) ~ paste(column, "Neg", sep = "_")
    ))
  
  MS_data$info[["m/z"]] <- abs(as.numeric(MS_data$info[["m/z"]]))
  
  # Read normalized data sheet
  msdata_norm <- data.frame(readxl::read_excel(file, sheet = paste(pre, "(normalized)"), col_names = TRUE))
  msdata_norm <- msdata_norm[, -2]
  
  idxintensities_norm <- which(!is.na(msdata_norm[1, ]))
  
  y <- merge(MS_data$info, msdata_norm, all.x = TRUE, sort = FALSE)
  rownames(y) <- y$name
  z <- y[rownames(MS_data$info), ]
  
  nintensities <- length(idxintensities_norm)
  if (nintensities == length(MS_data$samplabs)) {
    dims <- dim(z)
    MS_data$normalized <- z[, (dims[2] - nintensities + 1):dims[2]]
  }
  names(MS_data$normalized) <- names(MS_data$intensities)
  rownames(MS_data$normalized) <- rownames(MS_data$intensities)
  
  # Filter by mode if specified
  if (!is.null(mode)) {
    for (x in c("normalized", "intensities", "info")) {
      MS_data[[x]] <- MS_data[[x]][MS_data$info$mode == mode, ]
    }
  }
  
  # Select IS rows if specified
  if (ISs) {
    lipids <- MS_data$info$name[endsWith(MS_data$info$name, "(IS)")]
  }
  
  # Filter by specified lipids if provided
  if (!is.null(lipids)) {
    for (x in c("normalized", "intensities", "info")) {
      MS_data[[x]] <- MS_data[[x]][rownames(MS_data$info) %in% lipids, ]
    }
  }
  
  return(MS_data)
}

#' folds the colums of dataframe DF
#'
#' @param DF dataframe
#' @param nrows number of rows in resulting dataframe
#' @param repnames repeat original columnnames to new column names
#'
#' @return dataframe with folded columns
#' @export
#'
#' @examples split_df(DF,nrows = 10) # if df is 30x2 the result is the 10x6
split_df <- function(DF, nrows = ceiling(nrow(DF)/2),repnames=FALSE){
  if(repnames==FALSE) {
    DF %>%
      mutate(id = rep(1:nrow(.), each = nrows, len = nrow(.))) %>%
      gather(variable, value, -id) %>%
      unite(temp, id, variable) %>%
      group_by(temp) %>%
      mutate(id = 1:n()) %>%
      spread(temp, value) %>%
      dplyr::select(-id) %>%
      data.frame()
  } else {
    DF %>%
      mutate(id = rep(1:nrow(.), each = nrows, len = nrow(.))) %>%
      gather(variable, value, -id) %>%
      unite(temp, id, variable) %>%
      group_by(temp) %>%
      mutate(id = 1:n()) %>%
      spread(temp, value) %>%
      dplyr::select(-id) %>%
      data.frame() %>%
      setNames(rep(names(DF), ceiling(nrow(DF)/nrows)))
  }
  
}
##' Convert from Thermo RAW to mzXML/mzML Format
#'
#' This function converts Thermo RAW files to mzXML or mzML format using ProteoWizard's `msconvert`.
#' It checks for the presence of all required RAW files, provides a detailed error message if any are missing,
#' and verifies that the expected mzXML/mzML files are created in the correct output directories. Optionally, it prints messages about the process.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param samplelist Data frame, list of all measurements in all modes with columns: Path, File.Name, Scanmode, Instrument.Method, Mode, and Comment.
#' @param force Logical, if TRUE, overwrites results of earlier conversions. Default is FALSE.
#' @param verbose Logical, if TRUE (default), prints messages about found directories and process steps.
#'
#' @return None. This function performs file conversion and logging.
#' @export
#'
#' @examples
#' \dontrun{
#' msconvert(pth, samplelist, force = FALSE, verbose = TRUE)
#' }
msconvert <- function(pth, samplelist, force = FALSE, verbose = TRUE) {
  winpath <- function(x) gsub("/", "\\", x, fixed = TRUE)

  # === Check if mzXML/mzML files already exist ===
  xmlfiles <- list.files(
    pth$data$processed, recursive = TRUE, full.names = TRUE,
    pattern = "\\.(mzML|mzXML)$", ignore.case = TRUE
  )
  
  if (length(xmlfiles) == 0 || force) {
    logging <- startlogging(pth, "msconvert")
    
    pw <- lipidomics_settings("proteowizard.tsv", filepath = pth$pipeline$settings, as.list = TRUE)
    msconvert_exe <- paste0("\"", winpath(pw$msconvert), "\"")
    
    switching <- any(grepl("switching", unique(samplelist$Instrument.Method), fixed = TRUE))
    flags <- if (switching) {
      paste0(pw$flags, " --filter \"polarity ", samplelist$Scanmode, "\"")
    } else {
      pw$flags
    }
    
    # === Build list of expected RAW file paths ===
    filenames <- file.path(samplelist$Path, paste0(samplelist$File.Name, ".raw"))
    rawdir <- unique(samplelist$Path)
    filespresent <- file.exists(filenames)
    found_dir <- NULL
    
    # === If not all files are present, try alternative directories ===
    if (!all(filespresent)) {
      if ("datadir" %in% names(pw)) {
        dirs <- strsplit(pw$datadir, ';')[[1]]
        dirs <- c(pth$data$raw, dirs)
        for (d in dirs) {
          alt_filenames <- file.path(d, paste0(samplelist$File.Name, ".raw"))
          alt_filespresent <- file.exists(alt_filenames)
          if (all(alt_filespresent)) {
            filenames <- alt_filenames
            filespresent <- alt_filespresent
            rawdir <- d
            found_dir <- d
            break
          }
        }
      }
    } else {
      found_dir <- rawdir
    }
    
    # === If still not all files are present, give a detailed error ===
    if (!all(filespresent)) {
      missing_files <- filenames[!filespresent]
      stop(
        sprintf(
          "ERROR: The following RAW files could not be found in the searched directories:\n%s",
          paste(missing_files, collapse = "\n")
        )
      )
    }
    
    # === Verbose message about found directory ===
    if (verbose) {
      message("All RAW files found in directory: ", rawdir[1])
    }
    
    # paths for Windows (msconvert, logged commands, pages) with backslashes only
    logging$msconvert$rawdir <- winpath(rawdir)
    logging$msconvert$command <- paste(msconvert_exe, flags, "-o")

    # === Prepare command for msconvert ===
    filenames_quoted <- paste0("\"", winpath(filenames), "\"")
    # Output directory per sample
    output_dirs <- file.path(pth$data$processed, samplelist$Mode, samplelist$Comment)
    output_dirs_quoted <- paste0("\"", winpath(output_dirs), "\"")
    cmd <- paste(msconvert_exe, flags, "-o", output_dirs_quoted, filenames_quoted)
    
    if (verbose) {
      message("Starting msconvert, this can take a while...")
    }
    start_time <- proc.time()
    
    # === Run msconvert in parallel ===
    suppressWarnings(
      bplapply(
        cmd, system,
        BPPARAM = BiocParallel::bpparam(),  # the workers registered by setup_bpparam()
        ignore.stderr = TRUE
      )
    )
    
    logging$msconvert$cmd <- cmd
    
    # === Log ProteoWizard version info ===
    proteowizard_info <- system(paste0("\"", pw$msconvert, "\""), intern = TRUE)
    logging$proteowizard$release <- regmatches(proteowizard_info, regexpr("ProteoWizard relea.*", proteowizard_info))[1]
    logging$proteowizard$build <- regmatches(proteowizard_info, regexpr("Build.*", proteowizard_info))[1]
    
    stop_time <- proc.time()
    logging <- stoplogging(pth, "msconvert", child = NULL, logging = logging)
    
    if (verbose) {
      message("Time elapsed: ", round((stop_time - start_time)[[3]], 1), " seconds")
    }
    
    # === Check if all expected mzML/mzXML files are created in the correct output directory per sample ===
    expected_outputs_mzml <- file.path(output_dirs, paste0(samplelist$File.Name, ".mzML"))
    expected_outputs_mzxml <- file.path(output_dirs, paste0(samplelist$File.Name, ".mzXML"))
    # Check for either .mzML or .mzXML for each sample
    output_present <- file.exists(expected_outputs_mzml) | file.exists(expected_outputs_mzxml)
    if (!all(output_present)) {
      missing_outputs <- paste0(
        "File: ", samplelist$File.Name[!output_present], 
        "\nExpected in directory: ", normalizePath(output_dirs[!output_present])
      )
      stop(
        sprintf(
          "ERROR: The following mzML/mzXML files were NOT created by msconvert:\n%s",
          paste(missing_outputs, collapse = "\n\n")
        )
      )
    }
    if (verbose) {
      message("All expected mzML/mzXML files were successfully created in their respective directories.")
    }
  } else {
    if (verbose) {
      message("mzXML/mzML files already present. Skipping msconvert")
    }
  }
}

#' Check Whether Statistics Has Been Run
#'
#' This function checks whether statistical analysis has been completed by verifying the presence of result directories matching a specific pattern.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param stats Character, name of the statistics folder. Default is "statistics".
#'
#' @return Logical, TRUE if statistics has finished, FALSE otherwise.
#' @export
#'
#' @examples
#' \dontrun{
#' statistics_finished(pth)
#' }
statistics_finished <- function(pth, stats = "statistics") {
  # Check if the statistics results directory exists
  if (dir.exists(pth[[stats]]$results)) {
    # Get list of subdirectories within the results directory
    dirs <- list.dirs(pth[[stats]]$results, recursive = FALSE, full.names = FALSE)
    
    # Define the pattern to match the directories indicating completed statistics
    # group names may contain digits (e.g. Control_1mo), as in lipidspipeline.R and the pages
    pat <- "(\\d+\\s+Group_\\d+_)([a-zA-Z0-9_]+\\s+)(vs)(\\s+)(Group_\\d+_)([a-zA-Z0-9_]+)(\\.*)"
    
    # Check which directories match the pattern
    matches <- str_detect(dirs, pat)
    matched_dirs <- dirs[matches]
    
    # Return TRUE if there are any matched directories, otherwise FALSE
    if (length(matched_dirs) > 0) {
      return(TRUE)
    }
  }
  
  # Return FALSE if no matching directories are found
  return(FALSE)
}




#' Get Lipid Information for the Current Mode
#'
#' This function retrieves lipid information for a specified mode from a given dataframe. The mode and lipid names are used to filter the data appropriately.
#'
#' @param df Dataframe containing lipid information.
#' @param mode Character, current scan mode. Should be one of "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param others Character vector, names of lipids to filter.
#'
#' @return Dataframe containing lipid information for the specified mode.
#' @export
#'
#' @examples
#' \dontrun{
#' get_other_lipids(df, "NP_Neg", c("LPE(19:0)", "PG(38:3)"))
#' }
get_other_lipids <- function(df, mode, others) {
  # Convert mode to column and polarity format
  col <- modeformat(mode, 6)
  polarity <- modeformat(mode, 4)
  
  # Filter lipids based on the mode and polarity
  if (polarity == "negative") {
    ISs <- df %>%
      dplyr::filter(name %in% others) %>%
      dplyr::filter(m.z < 0, column == col)
    
    # Convert negative m/z values to positive
    if (nrow(ISs) > 0) {
      ISs$m.z <- -ISs$m.z
    }
  } else {
    ISs <- df %>%
      dplyr::filter(name %in% others) %>%
      dplyr::filter(m.z > 0, column == col)
  }
  
  # Clean up adduct column
  if (nrow(ISs) > 0) {
    ISs$adduct <- gsub("\\].*", "", gsub("\\[M\\-", "", ISs$adduct))
  }
  
  return(ISs)
}
#' Read Internal Standards (IS) Information
#'
#' This function retrieves internal standard information for a specified mode from either the annotation or preprocessing dataset.
#'
#' @param mode Character, current scan mode. Should be one of "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param pth List, a list of paths inside the ENCORE sFSS for quick access.
#' @param processing Character, indicates the processing stage ("annotation" or "preprocessing").
#' @param as.list Logical, if TRUE returns a list, otherwise returns a dataframe. Default is TRUE.
#' @param other Character vector, names of additional lipids to include. Default is NULL.
#'
#' @return A list or dataframe containing internal standard information for the specified mode.
#' @export
#'
#' @examples
#' \dontrun{
#' read_ISs("NP_Neg", pth, "annotation", TRUE, c("Lipid1", "Lipid2"))
#' }
read_ISs <- function(mode, pth, processing = "preprocessing", as.list = TRUE, other = NULL) {
  
  col <- modeformat(mode, 6)
  polarity <- modeformat(mode, 4)
  
  if (processing == "annotation") {
    msdataname <- file.path(pth[[stringr::str_to_title(processing)]], "MS_data.xlsx")
    
    df <- data.frame(readxl::read_excel(msdataname, sheet = "Primary list (raw)", col_names = TRUE))
    
    # Select ISs for this mode
    ISs <- df %>% 
      dplyr::filter(grepl('(IS)', name)) %>%
      dplyr::filter(column == col)
    
    if (polarity == "negative") {
      ISs <- ISs %>% dplyr::filter(m.z < 0)
      ISs$m.z <- -ISs$m.z
    } else {
      ISs <- ISs %>% dplyr::filter(m.z > 0)
    }
    
    ISs$adduct <- gsub("\\].*", "", gsub("\\[M\\-", "", ISs$adduct))
    nISs <- nrow(ISs)
    
    if (!is.null(other)) {
      df_other <- get_other_lipids(df, mode, other)
      if (nrow(df_other) > 0) {
        ISs <- rbind(ISs, df_other)
      }
    }
    
    if (as.list) {
      idxintensities <- which(!is.na(df[1,]))
      lst <- list(
        ISs = ISs,
        nISs = nISs,
        processing = processing,
        idxintensities = idxintensities,
        grouplabs = gsub(" ", "_", df[1, idxintensities])
      )
      
      tmpnames <- colnames(df)[lst$idxintensities]
      
      lst$intensities <- lst$ISs[, lst$idxintensities]
      lst$intensities[] <- lapply(lst$intensities, as.numeric)
      lst$samplabs <- gsub("\\.", "_", tmpnames)
      colnames(lst$intensities) <- lst$samplabs
      
      return(lst)
    } else {
      return(ISs)
    }
  } else {
    IS_all <- read.csv(file.path(pth$pipeline$data, "MS_database/internal_standards_adducts.tsv"), sep = "\t")
    IS_all <- IS_all[IS_all[[mode]] != "",]
    #print(IS_all)
    #print(col)
    colnames(IS_all)[colnames(IS_all) == paste("RT", col, sep = "_")] <- "RT"
    colnames(IS_all)[colnames(IS_all) == mode] <- "adduct"
    IS_all <- IS_all %>% dplyr::select(name, trait, mass, RT, adduct) %>% mutate(mz = NA)
    
    if (polarity == "positive") {
      IS_all <- IS_all %>% mutate(mz = ifelse(adduct == "H", mass + 1.007825 - 0.00055, ifelse(adduct == "NH4", mass + 18.034374 - 0.00055, NA)))
    } else {
      IS_all <- IS_all %>% mutate(mz = ifelse(adduct == "H", mass - 1.007825 + 0.00055, ifelse(adduct == "NH4", mass - 18.034374 + 0.00055, NA)))
    }
    
    IS_tmp <- read.csv(file.path(pth$data$meta, "internal_standards.tsv"), sep = "\t")
    
    ISs <- IS_all %>% dplyr::filter(name %in% IS_tmp[, 1])
    ISs$RT <- as.numeric(ISs$RT) * 60 # Convert to seconds
    
    return(ISs)
  }
}

#' Read Comparison Data
#'
#' This function reads and processes statistical comparison data for specified groups.
#'
#' @param grouplabels Character vector, names of the groups to compare. Default is NULL.
#' @param srt Character, the column name to sort by. Default is "p_value".
#' @param top Integer, the number of top records to return. Default is 10.
#' @param processing Character, indicates the processing stage ("statistics"). Default is "statistics".
#'
#' @return A list containing the processed comparison data and metadata.
#' @export
#'
#' @examples
#' \dontrun{
#' read_comparison(c("Group_01_Control", "Group_02_Patient"))
#' }
read_comparison <- function(grouplabels = NULL, srt = "p_value", top = 10, processing = "statistics") {
  
  # Get results directory
  resultsdir <- pth$statistics$results
  dirs <- list.dirs(resultsdir, recursive = FALSE)
  print(dirs)
  print(grouplabels)
  # Construct the directory name for the comparison
  groupdir <- paste(grouplabels, collapse = " vs ")
  groupdir <- dirs[str_ends(dirs, groupdir)]
  
  if (length(groupdir) == 0) {
    stop("ERROR: Group directory not found.")
  }
  
  # Construct the path to the data file
  datafile <- file.path(groupdir, "_All statistical plots and data", "Group Statistical Data.xlsx")
  
  # Read the data file
  df <- data.frame(readxl::read_excel(datafile))
  # the statistics pipeline may write numbers as text; without converting them
  # back, sorting on p_value is alphabetical (1e-05 after 0.5)
  df[] <- lapply(df, function(x) if (is.character(x)) type.convert(x, as.is = TRUE) else x)
  grouplabs <- names(df)
  # Sort the dataframe based on the specified column
  if (srt %in% c("VIP_score")) {
    df <- df[order(df[[srt]], decreasing = TRUE),]
  } else {
    df <- df[order(df[[srt]], decreasing = FALSE),]
  }
  
  # Select the top records
  df <- head(df, n = top)
  
  # Add mode column
  df <- df %>%
    mutate(mode = case_when(
      # charge sign: the last character, also before a bracket as in [M-2H](2-)
      grepl("\\+\\)?$", adduct) ~ paste(column, "Pos", sep = "_"),
      grepl("-\\)?$", adduct) ~ paste(column, "Neg", sep = "_")
    ))
  
  # Get RT from MS data
  msdatafile <- file.path(pth$statistics$data, "MS_data.xlsx")
  msdata <- data.frame(readxl::read_excel(msdatafile, sheet = "Primary list (raw)", col_names = TRUE))
  msdata <- msdata[!is.na(msdata$name),]
  row.names(msdata) <- msdata$name
  df$RT <- msdata[df$name, "RT"]
  df$m.z <- abs(msdata[df$name, "m.z"])
  
  # Create output list
  data <- list()
  data$df <- df
  data$idxintensities <- which(str_ends(names(df), grouplabels[1]) | str_ends(names(df), grouplabels[2]))
  
  tmpnames <- colnames(df)
  data$samplabs <- str_split_i(tmpnames[data$idxintensities], "_Group", 1)
  data$intensities <- msdata[df$name, gsub("_", ".", data$samplabs)]
  
  data$intensities[] <- sapply(data$intensities, as.numeric)
  colnames(data$intensities) <- data$samplabs
  
  data$normalised <- df[, tmpnames[data$idxintensities]]
  data$normalised[] <- sapply(data$normalised, as.numeric)
  colnames(data$normalised) <- data$samplabs
  
  data$ISintensities <- data$intensities %/% data$normalised
  grouplabs <- grouplabs[data$idxintensities]
  grouplabs[str_ends(grouplabs, grouplabels[1])] <- grouplabels[1]
  grouplabs[str_ends(grouplabs, grouplabels[2])] <- grouplabels[2]
  data$grouplabs <- grouplabs
  #data$grouplabs <- grouplabs[data$idxintensities]
  data$processing <- processing
  data$srt <- srt
  
  data$df <- data$df[,-data$idxintensities]
  data$idxintensities <- NULL
  
  data$nsamples <- length(data$samplabs)
  data$nlipids <- nrow(data$df)
  
  return(data)
}

#' Add EICs to PowerPoint Presentation
#'
#' This function reads EIC (Extracted Ion Chromatogram) data and adds relevant images to a PowerPoint presentation.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param processing Character, the processing stage ("annotation"). Default is "annotation".
#' @param mode Character, the current scan mode ("NP_Neg"). Default is "NP_Neg".
#' @param pptx PowerPoint object, the presentation to which images will be added. Default is NULL.
#' @param subdir Character, the subdirectory containing the images. Default is "ISs".
#'
#' @return PowerPoint object with the added slides.
#' @export
#'
#' @examples
#' \dontrun{
#' pptx <- EICs_toppt(pth, processing = "annotation", mode = "NP_Neg", pptx = my_pptx)
#' }
EICs_toppt <- function(pth, processing = "annotation", mode = "NP_Neg", pptx = NULL, subdir = "ISs") {
  eicfile <- file.path(pth[[processing]]$mode, paste0("EICs_", mode, ".Rdata"))
  
  if (!is.null(pptx) && file.exists(eicfile)) {
    load(eicfile)
    message("*EICs_toppt")
    
    for (i in seq_along(EICs$name)) {
      lipid <- EICs$name[i]
      isfile <- file.path(pth[[processing]]$mode, subdir, paste0(gsub("\\W+", "", lipid), ".png"))
      
      if (file.exists(isfile)) {
        pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
        title_text <- paste(lipid, modeformat(EICs$mode[i], 2), sep = " ")
        pptx <- ph_with(pptx, value = title_text, location = ph_location_type(type = "title"))
        pptx <- ph_with(pptx, external_img(isfile), location = ph_location_type(type = "body"), use_loc_size = TRUE)
      }
    }
    
    message("*EICs_toppt completed")
  } else {
    message("EIC file does not exist or pptx is NULL.")
  }
  
  return(pptx)
}


#' Add TIC Chromatogram to PowerPoint Presentation
#'
#' This function adds a slide to a PowerPoint presentation containing a Total Ion Current (TIC) chromatogram image for the specified mode.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param mode Character, the current scan mode ("NP_Neg"). Default is "NP_Neg".
#' @param pptx PowerPoint object, the presentation to which the TIC chromatogram will be added. Default is NULL.
#'
#' @return PowerPoint object with the added slide.
#' @export
#'
#' @examples
#' \dontrun{
#' pptx <- TIC_toppt(pth, mode = "NP_Neg", pptx = my_pptx)
#' }
TIC_toppt <- function(pth, mode = "NP_Neg", pptx = NULL) {
  if (!is.null(pptx)) {
    ticfile <- file.path(pth$preprocessing$mode, paste0("TICsplot", mode, ".png"))
    
    if (file.exists(ticfile)) {
      pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
      title_text <- paste("Total Ion Current (TIC) Chromatograms", modeformat(mode, 0), sep = " ")
      pptx <- ph_with(pptx, value = title_text, location = ph_location_type(type = "title"))
      pptx <- ph_with(pptx, external_img(ticfile), location = ph_location_type(type = "body"), use_loc_size = TRUE)
    } else {
      message("TIC file does not exist: ", ticfile)
    }
  } else {
    message("pptx is NULL.")
  }
  
  return(pptx)
}

#' Add Two Logged Durations
#'
#' Adds a duration to a running total while respecting time units. `sum()` on
#' difftime objects drops the units and adds the raw numbers (seconds and
#' minutes alike), so totals are accumulated in seconds instead.
#'
#' @param total The running total: a difftime, a number of seconds, or NULL.
#' @param duration The difftime to add; empty or NA leaves the total unchanged.
#'
#' @return A difftime in seconds.
#' @noRd
add_duration <- function(total, duration) {
  as_secs <- function(x) {
    if (length(x) == 0 || all(is.na(x))) return(0)
    if (inherits(x, "difftime")) as.numeric(x, units = "secs") else as.numeric(x)
  }
  as.difftime(as_secs(total) + as_secs(duration), units = "secs")
}

#' Start Logging for Nested Levels
#'
#' This function starts logging by setting the start time and OS information for the specified grandparent, parent, and optional child levels.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param grandparent Character, name of the grandparent sublist of logging with logging information.
#' @param parent Character, name of the parent sublist of logging$grandparent with logging information.
#' @param child Character, name of the child sublist of logging$grandparent$parent with logging information. Default is NULL.
#' @param logging List, with logging information. If NULL, pth$logging is loaded from disk.
#'
#' @return List, with updated logging information.
#' @export
#'
#' @examples
#' \dontrun{
#' logging <- startlogging3(pth, "Experiment1", "Phase1", "Step1")
#' }
startlogging3 <- function(pth, grandparent, parent, child = NULL, logging = NULL) {
  if (is.null(logging)) {
    if (!file.exists(pth$logging)) {
      logging <- list()
      save(logging, file = pth$logging)
    } else {
      load(pth$logging)
    }
  }
  
  if (!grandparent %in% names(logging)) {
    logging[[grandparent]] <- list(os = Sys.info()['sysname'], tstart = Sys.time())
  }
  
  if (!parent %in% names(logging[[grandparent]])) {
    logging[[grandparent]][[parent]] <- list(os = Sys.info()['sysname'], tstart = Sys.time())
  }
  
  # a child is started once per run: a new start replaces an earlier entry,
  # e.g. one left without tend by an interrupted run
  if (!is.null(child)) {
    logging[[grandparent]][[parent]][[child]] <- list(os = Sys.info()['sysname'], tstart = Sys.time())
  }
  
  save(logging, file = pth$logging)
  return(logging)
}

#' Stop Logging for Nested Levels
#'
#' This function terminates logging by calculating the duration and updating the logging information for the specified grandparent, parent, and optional child levels.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param grandparent Character, name of the grandparent sublist of logging with logging information.
#' @param parent Character, name of the parent sublist of logging$grandparent with logging information.
#' @param child Character, name of the child sublist of logging$parent with logging information. Default is NULL.
#' @param logging List, with logging information. If NULL, pth$logging is loaded from disk.
#' @param sumduration Logical, if TRUE sums the durations of child to calculate the duration of parent.
#'
#' @return List, with updated logging information.
#' @export
#'
#' @examples
#' \dontrun{
#' logging <- stoplogging3(pth, "Experiment1", "Phase1", "Step1")
#' }
stoplogging3 <- function(pth, grandparent, parent, child = NULL, logging = NULL, sumduration = TRUE) {
  if (is.null(logging)) {
    load(pth$logging)
  }
  
  end_time <- Sys.time()
  duration <- difftime(end_time, logging[[grandparent]][[parent]][[child]]$tstart)
  
  logging[[grandparent]][[parent]][[child]]$tend <- end_time
  logging[[grandparent]][[parent]][[child]]$duration <- duration
  if (sumduration) {
    logging[[grandparent]][[parent]]$duration <- add_duration(logging[[grandparent]][[parent]]$duration, duration)
    logging[[grandparent]]$duration <- add_duration(logging[[grandparent]]$duration, duration)
  }
  
  save(logging, file = pth$logging)
  return(logging)
}

#' Start Logging for Parent and Optional Child Levels
#'
#' This function starts logging by setting the start time and OS information for the specified parent and optional child levels.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param parent Character, name of the parent sublist of logging with logging information.
#' @param child Character, name of the child sublist of logging$parent with logging information. Default is NULL.
#' @param logging List, with logging information. If NULL, pth$logging is loaded from disk.
#'
#' @return List, with updated logging information.
#' @export
#'
#' @examples
#' \dontrun{
#' logging <- startlogging(pth, "Phase1", "Step1")
#' }
startlogging <- function(pth, parent, child = NULL, logging = NULL) {
  if (is.null(logging)) {
    if (!file.exists(pth$logging)) {
      logging <- list()
      save(logging, file = pth$logging)
    } else {
      load(pth$logging)
    }
  }
  
  if (!parent %in% names(logging)) {
    logging[[parent]] <- list(os = Sys.info()['sysname'], tstart = Sys.time())
  }
  
  # a child is started once per run: a new start replaces an earlier entry,
  # e.g. one left without tend by an interrupted run
  if (!is.null(child)) {
    logging[[parent]][[child]] <- list(os = Sys.info()['sysname'], tstart = Sys.time())
  }
  
  save(logging, file = pth$logging)
  return(logging)
}

#' Stop Logging for Parent and Optional Child Levels
#'
#' This function terminates logging by calculating the duration and updating the logging information for the specified parent and optional child levels.
#'
#' @param pth List, containing paths inside the ENCORE sFSS for quick access.
#' @param parent Character, name of the parent sublist of logging with logging information.
#' @param child Character, name of the child sublist of logging$parent with logging information. Default is NULL.
#' @param logging List, with logging information. If NULL, pth$logging is loaded from disk.
#' @param sumduration Logical, if TRUE sums the durations of child to calculate the duration of parent.
#'
#' @return List, with updated logging information.
#' @export
#'
#' @examples
#' \dontrun{
#' logging <- stoplogging(pth, "Phase1", "Step1")
#' }
stoplogging <- function(pth, parent, child = NULL, logging = NULL, sumduration = TRUE) {
  if (is.null(logging)) {
    load(pth$logging)
  }
  
  end_time <- Sys.time()
  if (!is.null(child)) {
    logging[[parent]][[child]]$tend <- end_time
    logging[[parent]][[child]]$duration <- difftime(end_time, logging[[parent]][[child]]$tstart)
    
    if (sumduration) {
      logging[[parent]]$duration <- add_duration(logging[[parent]]$duration, logging[[parent]][[child]]$duration)
    }
  } else {
    if (!"duration" %in% names(logging[[parent]])) {
      logging[[parent]]$tend <- end_time
      logging[[parent]]$duration <- difftime(end_time, logging[[parent]]$tstart)
    }
  }
  
  save(logging, file = pth$logging)
  return(logging)
}

##
#' Extracts table data and calculates neutral mass
#'
#' This function extracts a table with headers (mz, RT), mass/formula, and ppm from a given string.
#' It splits the (mz, RT) column into two separate columns (mz and RT) and adds a neutral mass column
#' by matching text under the table on mass/formula. The input string can be read from the clipboard
#' if specified.
#'
#' @param input_string A character string containing the table data. If NULL, the function will attempt
#' to read the string from the Windows clipboard.
#' @return A data frame with columns: mz, RT, mass_formula, ppm, and neutral_mass.
#' @export
#' @examples
#' input_string <- "No 13C isotopes selected; assuming ion charge of 1
#'  
#' (mz,RT)              |  mass/formula         |  ppm       
#' ----------------------------------------------------------
#' (1567.3808,15.0306)  |  m1  [M+H]+           |  0.010026  
#' (1591.3809,14.9771)  |  m1  +  C2  [M+H]+    |  0.091565  
#' (1593.3964,15.0638)  |  m1  +  C2H2  [M+H]+  |  -0.0089656
#' (1617.3965,15.0129)  |  m1  +  C4H2  [M+H]+  |  0.046812  
#' (1619.412,15.0854)   |  m1  +  C4H4  [M+H]+  |  -0.027347 
#' (1643.412,15.0487)   |  m1  +  C6H4  [M+H]+  |  -0.020863 
#' (1645.4275,15.1212)  |  m1  +  C6H6  [M+H]+  |  -0.087689 
#'  
#' Neutral mass
#' m1:  1566.3724 Da         
#' m1  +  C2:  1590.3724 Da  
#' m1  +  C2H2:  1592.388 Da 
#' m1  +  C4H2:  1616.388 Da 
#' m1  +  C4H4:  1618.4037 Da
#' m1  +  C6H4:  1642.4037 Da
#' m1  +  C6H6:  1644.4193 Da"
#' extract_untargeted_table(input_string)
extract_untargeted_table <- function(input_string = NULL) {
  
  # Check if input_string is NULL, if so read from clipboard
  if (is.null(input_string)) {
    if (.Platform$OS.type == "windows") {
      input_string <- readClipboard()
    } else {
      stop("Clipboard reading is only supported on Windows. Please provide a string.")
    }
  }
  
  # Split the input string into lines
  lines <- unlist(strsplit(input_string, "\n"))
  
  # Extract the table lines
  table_lines <- lines[grep("^\\(\\d", lines)]
  
  # Extract the neutral mass lines
  neutral_mass_lines <- lines[grep("^m1", lines)]
  
  # Initialize vectors to store the extracted data
  mz <- RT <- mass_formula <- ion <- ppm <- neutral_mass <- numeric(0)
  
  # Process the table lines
  for (line in table_lines) {
    parts <- unlist(strsplit(line, "\\s*\\|\\s*"))
    mz_rt <- unlist(strsplit(gsub("[()]", "", parts[1]), ","))
    mz <- c(mz, as.numeric(mz_rt[1]))
    RT <- c(RT, as.numeric(mz_rt[2]) * 60)  # seconds
    #    mass_formula <- c(mass_formula, parts[2])
    mass_formula <- c(mass_formula, trimws(sub("\\[.*", "", parts[2])))
    ion <- c(ion, trimws(regmatches(parts[2], regexpr("\\[.*\\][+-]", parts[2]))))
    ppm <- c(ppm, as.numeric(parts[3]))
  }
  mass_formula <- gsub("\\s+"," ",mass_formula)
  # Process the neutral mass lines
  neutral_mass_map <- list()
  for (line in neutral_mass_lines) {
    parts <- unlist(strsplit(line, ":\\s+"))
    formula <- gsub("\\s+"," ",gsub("\\s+Da", "", parts[1]))
    mass <- as.numeric(gsub("\\s+Da", "", parts[2]))
    neutral_mass_map[[formula]] <- mass
  }
  # Map neutral masses to the corresponding mass/formula
  for (formula in mass_formula) {
    neutral_mass <- c(neutral_mass, neutral_mass_map[[formula]])
  }
  
  # Create the resulting data frame
  result_df <- data.frame(
    mz = mz,
    RT = RT,
    mass_formula = mass_formula,
    ion = ion,
    ppm = ppm,
    neutral_mass = neutral_mass
  )
  
  return(result_df)
}

#' Process input TSV file into a structured list
#'
#' This function reads an input TSV file and processes it into a structured list.
#' The first row contains the headers, the second row contains group information.
#' The list contains the following elements:
#' 1. $df: A dataframe excluding the group information row.
#' 2. $nrow: The number of rows in the dataframe.
#' 3. $idxintensities: The indices of the non-empty columns of row two in the original file with the group information.
#' 4. $grouplabs: The non-empty elements of the second row.
#' 5. $intensities: The $idxintensities columns of $df.
#' 6. $samplabs: The $idxintensities elements of the first (header) row.
#' 
#' Additional modifications:
#' - Add an extra column "mode" to $df, consisting of "column_Pos" or "column_Neg" based on the sign of "m.z".
#' - Modify the "m.z" column by taking the absolute value.
#' - If an element in the "label" column is empty, construct a label using sprintf with "mz=%f@RT=%f".
#'
#' @param filepath A character string specifying the path to the input TSV file.
#' @return A list containing the processed elements as described.
#' @export
#' @examples
#' read_exportedpeaks("/path/to/chatpeaks.tsv")
read_exportedpeaks <- function(filepath) {
  #print(filepath)
  # Read the input file
  lines <- readLines(filepath, warn=FALSE)
  #print("lines")
  #print(lines)
  # Extract headers and group information
  headers <- unlist(strsplit(lines[1], "\t"))
  group_info <- unlist(strsplit(lines[2], "\t"))
  #print(headers)
  #print(group_info)
  # Read the data into a dataframe, excluding the group information row
  #  df <- read.table(filepath, sep = "\t", header = TRUE, stringsAsFactors = FALSE)
  #  df <- df[-1,]
  
  df <- read.table( text = lines[-2],
                    sep = "\t", header = TRUE, stringsAsFactors = FALSE)
  # reset index to start at 1 instead of 2
  rownames(df) <- NULL
  
  # Get the number of rows in the dataframe
  nrow_df <- nrow(df)
  
  # Identify non-empty columns in the group information row
  idxintensities <- which(group_info != "")
  df[,idxintensities] <- sapply(df[,idxintensities],as.numeric)
  grouplabs <- group_info[idxintensities]
  
  # Extract the intensities columns from the dataframe
  intensities <- df[, idxintensities, drop = FALSE]
  
  # Extract the sample labels from the headers
  samplabs <- headers[idxintensities]
  
  df$m.z <- as.numeric(df$m.z)
  df$RT <- as.numeric(df$RT)
  
  # Add "mode" column to the dataframe
  df$mode <- ifelse(df$m.z > 0, paste0(df$column, "_Pos"), paste0(df$column, "_Neg"))
  
  # Modify the "m.z" column by taking the absolute value
  df$m.z <- abs(df$m.z)
  
  # Construct labels for empty "label" column entries
  empty_labels <- is.na(df$label)
  df$label[empty_labels] <- df$name[empty_labels]
  
  empty_labels <- is.na(df$label)
  # Create defaults
  df$label[empty_labels] <- ""
  
  # check for chemical predictions
  txt_file <- sub(pattern = "(.*)\\.(.*$)", replacement = "\\1\\.txt", filepath)
  if(file.exists(txt_file)) {
    tbl2 <- extract_untargeted_table(read_file(txt_file))
    #print(tbl2)
    df <- merge_mz_RT(df,tbl2)
    df$label[empty_labels] <- df$mass_formula[empty_labels]
  } else {
    
    #df$label[empty_labels] <- sprintf("m/z=%.2f@RT=%.1fs", df$m.z[empty_labels], df$RT[empty_labels])
    df$label[empty_labels] <- ""
  }
  
  #print("png_file")
  png_file <- sub(pattern = "(.*)\\.(.*$)", replacement = "\\1\\.png", filepath)
  #print(png_file)
  png_file <- ifelse(file.exists(png_file), png_file, "")
  #print("png_file")
  #print(png_file)
  #print("png_file")
  
  # Construct the output list
  result <- list(
    df = df,
    nrow = nrow_df,
    idxintensities = idxintensities,
    grouplabs = grouplabs,
    intensities = intensities,
    samplabs = samplabs,
    png = png_file
  )
  
  return(result)
}

#' Merge columns of df2 into df1 based on minimum difference
#'
#' This function merges the columns of df2 into df1 based on the minimum difference between df1$m.z and df2$mz 
#' and df1$RT and df2$RT. If columns from df2 are already present in df1, the function appends the column name 
#' with "2".
#'
#' @param df1 A data frame containing columns: name, adduct, label, class, m.z, RT, column, and other intensity columns.
#' @param df2 A data frame containing columns: mz, RT, mass_formula, ion, ppm, neutral_mass.
#' @return A data frame with the merged columns from df2 added to df1.
#' @export
#' @examples
#' df1 <- data.frame(name = NA, adduct = NA, label = c("mz=1567.38@RT=901.8", "mz=1591.38@RT=898.6", "mz=1593.40@RT=903.8", "mz=1617.40@RT=900.8", "mz=1619.41@RT=905.1", "mz=1643.41@RT=902.9", "mz=1645.43@RT=907.3"), class = NA, m.z = c(1567.381, 1591.381, 1593.396, 1617.397, 1619.412, 1643.412, 1645.428), RT = c(901.836, 898.626, 903.828, 900.774, 905.124, 902.922, 907.272), column = 'RP', Spleen_13 = c(11439900, 2189100, 11851300, 5376380, 29906900, 8278710, 26819200), Spleen_14 = c(12084800, 1697890, 11785800, 5797170, 32807900, 9431520, 31921100))
#' df2 <- data.frame(mz = c(1567.381, 1591.381, 1593.396, 1617.397, 1619.412, 1643.412, 1645.428), RT = c(15.0306, 14.9771, 15.0638, 15.0129, 15.0854, 15.0487, 15.1212), mass_formula = c("m1", "m1  +  C2", "m1  +  C2H2", "m1  +  C4H2", "m1  +  C4H4", "m1  +  C6H4", "m1  +  C6H6"), ion = c("[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+"), ppm = c(0.0100260, 0.0915650, -0.0089656, 0.0468120, -0.0273470, -0.0208630, -0.0876890), neutral_mass = c(1566.372, 1590.372, 1592.388, 1616.388, 1618.404, 1642.404, 1644.419))
#' merged_df <- merge_mz_RT(df1, df2)
merge_mz_RT <- function(df1, df2) {
  
  # Define the tolerance for matching m.z and RT values
  mz_tolerance <- 0.01
  rt_tolerance <- 0.01
  #print("df1")
  #print(df1)
  #print("df2")
  #print(df2)
  # Initialize vectors to store the best matches
  best_match_idx <- integer(nrow(df1))
  
  # Find the best match for each row in df1
  for (i in 1:nrow(df1)) {
    differences <- sqrt((df1$m.z[i] - df2$mz)^2 + (df1$RT[i] - df2$RT)^2)
    best_match_idx[i] <- which.min(differences)
  }
  
  # Extract the best matches from df2
  matched_df2 <- df2[best_match_idx, ]
  
  # Modify column names in df2 to avoid conflicts with df1
  new_colnames <- colnames(matched_df2)
  for (j in 1:length(new_colnames)) {
    if (new_colnames[j] %in% colnames(df1)) {
      new_colnames[j] <- paste0(new_colnames[j], "2")
    }
  }
  colnames(matched_df2) <- new_colnames
  
  # Add the new columns to df1
  df1 <- cbind(df1, matched_df2)
  
  return(df1)
}

#' Convert String Representation of Filters to a List
#'
#' This function takes a string representation of filters and converts it to a 
#' list with two sublists: `include` and `exclude`, based on the presence of 
#' "=" or "!=" in the string.
#'
#' @param filterstring A string representing the filters, where filters are 
#'   separated by the pipe symbol ("|"), and conditions within filters are 
#'   separated by commas (","). The "=" symbol indicates inclusion, and 
#'   the "!=" symbol indicates exclusion.
#'
#' @return A list containing two sublists: `include` and `exclude`. Each sublist 
#'   contains named elements corresponding to the fields specified in the 
#'   filterstring.
#'
#' @examples
#' filterstring <- "Sample.Type!=blank,technical|Sample.Name!=sample1|Group.Number=1,2,4|Scanmode=RP_Neg"
#' filters <- string2filters(filterstring)
#' print(filters)
#' # $include
#' # $include$Group.Number
#' # [1] 1 2 4
#' # 
#' # $include$Scanmode
#' # [1] "RP_Neg"
#' # 
#' # $exclude
#' # $exclude$Sample.Type
#' # [1] "blank" "technical"
#' # 
#' # $exclude$Sample.Name
#' # [1] "sample1"
#'
#' @export
string2filters <- function(filterstring = "") {
  # Initialize empty lists for include and exclude filters
  filters <- list(include = list(), exclude = list())
  
  if(is.null(filterstring)) {
    return(filters)
  }
  
  # Split the filterstring by the pipe symbol to separate different filters
  filter_pairs <- unlist(strsplit(filterstring, "\\s*\\|\\s*"))
  
  # Loop through each filter pair
  for (pair in filter_pairs) {
    # Check if the filter is for inclusion or exclusion
    if (grepl("!=", pair)) {
      # If exclusion, split by "!="
      split_pair <- unlist(strsplit(pair, "!="))
      key <- split_pair[1]
      values <- unlist(strsplit(split_pair[2], ","))
      # Convert numeric values if possible
      numeric_values <- suppressWarnings(as.numeric(values))
      if (!any(is.na(numeric_values))) {
        values <- numeric_values
      }
      # Add to the exclude list
      filters$exclude[[key]] <- values
    } else if (grepl("=", pair)) {
      # If inclusion, split by "="
      split_pair <- unlist(strsplit(pair, "="))
      key <- split_pair[1]
      values <- unlist(strsplit(split_pair[2], ","))
      # Convert numeric values if possible
      numeric_values <- suppressWarnings(as.numeric(values))
      if (!any(is.na(numeric_values))) {
        values <- numeric_values
      }
      # Add to the include list
      filters$include[[key]] <- values
    }
  }
  
  return(filters)
}



#' Setup BiocParallel backend according to system and SLURM settings
#'
#' Configures a BiocParallel backend according to the operating system and
#' whether the session is running under a SLURM job.  
#'
#' On Linux/macOS, uses \code{\link[BiocParallel]{MulticoreParam}};  
#' on Windows, uses \code{\link[BiocParallel]{SnowParam}}.
#'
#' If running in a SLURM job (detected via \code{SLURM_CPUS_ON_NODE}),
#' the number of workers is set to the allocated SLURM cores with no cores reserved.  
#' Otherwise, the number of workers is determined by
#' \code{\link[parallel]{detectCores}} with logical cores counted
#' and reduced by \code{reserve_cores}.
#'
#' @param reserve_cores Integer. Number of cores to leave unused on non-SLURM systems.
#'        This helps keep the OS responsive. Ignored (set to 0) under SLURM. Default is 2.
#' @param verbose Logical. If TRUE, prints diagnostic messages. Default is TRUE.
#'
#' @return A \code{BiocParallelParam} object (e.g., MulticoreParam or SnowParam),
#'         registered globally. Also invisibly returns the same object.
#'
#' @examples
#' BPPARAM <- setup_bpparam()
#' someFunction(..., BPPARAM = BPPARAM)
#'
#' @export
setup_bpparam <- function(reserve_cores = 2, verbose = TRUE) {
  os <- Sys.info()[["sysname"]]
  
  # Detect SLURM allocation if present
  slurm_cores <- as.integer(Sys.getenv("SLURM_CPUS_ON_NODE", unset = NA))
  slurm <- !is.na(slurm_cores)
  
  # Determine total cores to use
  if (slurm) {
    total_cores <- slurm_cores
    reserve_cores <- 0L  # Use all allocated cores
  } else {
    # Use logical cores for better OS scheduling awareness
    total_cores <- parallel::detectCores(logical = TRUE)
  }
  
  # Ensure at least 1 worker
  workers <- max(1L, total_cores - reserve_cores)
  
  # Choose backend
  if (os == "Windows") {
    BPPARAM <- BiocParallel::SnowParam(workers = workers)
    backend <- "SnowParam"
  } else if (os %in% c("Linux", "Darwin")) {
    BPPARAM <- BiocParallel::MulticoreParam(workers = workers)
    backend <- "MulticoreParam"
  } else {
    BPPARAM <- BiocParallel::SerialParam()
    backend <- "SerialParam (fallback)"
    workers <- 1L
  }
  
  # Register globally
  BiocParallel::register(BPPARAM, default = TRUE)
  
  # Verbose output
  if (verbose) {
    message("Operating System: ", os)
    if (slurm) {
      message("SLURM environment detected.")
      message("SLURM_CPUS_ON_NODE = ", slurm_cores)
    } else {
      message("Detected ", total_cores, " logical cores (non-SLURM)")
      message("Reserving ", reserve_cores, " core(s) for OS responsiveness")
    }
    message("Using backend: ", backend)
    message("Parallel processing enabled with ", BiocParallel::bpworkers(), " workers")
  }
  
  invisible(BPPARAM)
}
