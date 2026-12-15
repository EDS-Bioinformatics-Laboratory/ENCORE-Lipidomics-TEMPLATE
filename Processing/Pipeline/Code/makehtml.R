

# set ENCORE paths
pth <- setpaths()

# define things that are used on multiple pages
projectname <- gsub("_"," ",pth$projectname)
navblock <- read_file(paste(pth$htmlconf,"/navdefault.html",sep=""))

# Home/0_PROJECT.html


if(1){
  readme_verbose <- FALSE

  # DASHBOARD (first, so that the other pages get its menu): interactive TICs,
  # retention time correction and internal standard EICs from the saved results
  tryCatch(writedashboard(pth),
           error = function(e) warning("writedashboard stopped: ", conditionMessage(e),
                                       call. = FALSE, immediate. = TRUE))
  # writehome(pth)
  #writepipeline(pth)
  #writeresults(pth)
  # writesoftware(pth = pth)
  # writedatahtml(pth = pth)
  #writesettings(pth)
  #writecode(pth)
  #writexcmsdatahtml(pth)
  #source("statshtml.R")
  # source("annotation.R")
  
  # NON PROCESSING DIRECTORIES
  startreadme("Home",pth,verbose = readme_verbose)
  startreadme("Data",pth,verbose = readme_verbose)
  startreadme("Home",pth,verbose = readme_verbose,
              filename = "0_PROJECT.html",
              rfilename = "fillproject.R")
  startreadme("Processing/0_SoftwareEnvironment",pth,verbose = readme_verbose)
  
  #PIPELINE
  startreadme("Processing/Pipeline",pth,verbose = readme_verbose)
  startreadme("Processing/Pipeline/Code",pth,verbose = readme_verbose)
  startreadme("Processing/Pipeline/Data",pth,verbose = readme_verbose)
  startreadme("Processing/Pipeline/Settings",pth,verbose = readme_verbose)
  
  #PREPROCESSING
  startreadme("Processing/PreProcessing",pth,verbose = readme_verbose)
  startreadme("Processing/PreProcessing/Data",pth,verbose = readme_verbose)
  startreadme("Processing/PreProcessing/Results",pth,verbose = readme_verbose)
  startreadme("Processing/PreProcessing/Code",pth,verbose = readme_verbose)
  startreadme("Processing/PreProcessing/Settings",pth,verbose = readme_verbose)
  
  #ANNOTATION
  #if(preprocessing_finished) {
    startreadme("Processing/Annotation",pth,verbose = readme_verbose)
    startreadme("Processing/Annotation/Code",pth,verbose = readme_verbose)
    startreadme("Processing/Annotation/Data",pth,verbose = readme_verbose)
    if(file.exists(paste(pth$Annotation,"MS_data.xlsx",sep="/"))) {
      message("Processing/Annotation/Results")
      startreadme("Processing/Annotation/Results",pth,verbose = readme_verbose)
    }
  #}
  
  #if(file.exists(file.path(pth$statistics$data,"MS_data.xlsx"))) {
    
    startreadme("Processing/Statistics",pth,verbose = readme_verbose)
    startreadme("Processing/Statistics/Data",pth,verbose = readme_verbose)
    
    startreadme("Processing/Statistics/Code",pth,verbose = readme_verbose)
    startreadme("Processing/Statistics/Results",pth,verbose = readme_verbose)
  #}
}

