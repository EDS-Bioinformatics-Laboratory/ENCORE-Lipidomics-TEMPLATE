if(as.numeric(R.version$major) != 4) {
  stop("ERROR: R major version must be 4 now it is: ", R.version$major)
}

verbose = TRUE

if(interactive()==TRUE) {
  setwd(utils::getSrcDirectory(function(){}))
} else {
  # configure Core Facility Genomics HPC
  if(dir.exists("/scratch")) {
    args = commandArgs(trailingOnly=TRUE)
    if(length(args) == 0) {
      project <- basename(dirname(dirname(dirname(getwd()))))
    } else {
      project <- args[1]
    }
    
    fp <- file.path('/scratch',project,'Processing/Pipeline/Code')
    message('File Path: ',fp,' exists ',dir.exists(fp))
    setwd(fp)
  }
}

wd <- getwd()
if(verbose) message("Working Directory: ",wd)

if(verbose) message("\nLibrary paths: \n",paste(.libPaths(), collapse = "\n"),"\n")


if(basename(wd)!="Code" && basename(basename(wd))!="Pipeline") {
  stop("ERROR init_lipidspipeline.R: Working Directory should end in 'Pipeline/Code'")
}

if(verbose) message("lipidspipeline running under R version: ",
                    paste(R.version$major,R.version$minor,sep="."))


if(getRversion() >= "4.2.0") {

  library(devtools) #Error: package usethis could not be loaded

  libs <- c("shiny",
            "shinyFiles",
            "xcms",
            "shinyalert",
            "shinyWidgets",
            "shinybusy",
            "DT",
            "rstudioapi",
            "officer",
            "tidyverse",
            "xtable",
            "rjson",
            "ff",
            "Biobase",
            "MSnbase",
#            "MetaboCoreUtils",
            "roxygen2",
            "flextable",
            "openxlsx2")
    lapply(libs, require, character.only = TRUE)

  # V 3 libs
  # "Spectra",
  # "rstudioapi",
  # "MsExperiment",
  # "SummarizedExperiment"
    
  # surf removed: flextable,
  # tidyverse replaces: stringr, dplyr, readr, tidyr) #, devtools) #,  
  # rcdk, 
  # multcomp, # XLConnect, XLConnectJars, 
  # Rdisop, OrgMassSpecR, lattice, magrittr, multtest, ggplot2, manipulate, htmlwidgets, 
  # shinyBS, ggvis, dplyr, plotly, mixOmics, rhandsontable,
  # filesstrings, stringr, filesstrings,data.table,foreach,doParallel, ggforce) # , ) #, customLayout) 
} else { # older R (with XCMS 3.14) is no longer supported
  stop("ERROR: R version must be at least 4.2.0 now it is: ", R.version$major, 
       ".", R.version$minor)
}

roxygen2::roxygenise("lipidsencore")

#devtools::load_all("lipidsencore")

pth <- setpaths()
if(verbose) message("Setting Encore paths for project: ", pth$projectname)
setup_bpparam(verbose = verbose)

# use matlab colors for plotting
if(verbose) message("Setting Matlab Color Palette")
palette(matlabcolors())

if(!file.exists(pth$logging)) {
  if(verbose) message("Initialising logging...")
  # init file for logging run information
  logging <- list()
  save(logging,file=pth$logging)
}
if(verbose) message("Run log information: ", pth$logging)
# read all samplelists into one big data frame

samplefilters <- readsamplefilters(filepath = pth$data$meta, verbose = FALSE)

samplelist <- readsamplelists(pth,samplefilters, erroronmissing = TRUE)

if(0) {
  loads(pth$logging)
  logging$samplelist <- samplelist
  save(logging,file=pth$logging)
}
samplelist <- filtersamples(pth,samplelist,samplefilters,verbose = verbose)
# determine measurement modes
modes <- unique(samplelist$Mode)

# create mode specific paths
#pth <- setpaths(modes)

# modes <- "NP_Neg"
os <- Sys.info()['sysname']
run<-lipidomics_settings0("lipidspipeline.tsv", filepath = pth$pipeline$settings, as.list = T)
for(step in names(run)) {
  run[[step]]<-os %in% run[[step]]
}
if(os == "Linux") {
  # msconvert only runs under windows (ignore value in settings file)
  run$msconvert <- FALSE
}
