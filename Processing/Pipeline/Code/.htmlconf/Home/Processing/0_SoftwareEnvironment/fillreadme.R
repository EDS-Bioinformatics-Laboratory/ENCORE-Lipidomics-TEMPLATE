fillreadme <- function(softwarefile,pth) {
  load(pth$logging)
  
#  templatename <- "software"
#  softwarefile <- starthtmlfile("Processing/0_SoftwareEnvironment/0_README.html",
#                                templatename, pth, "Software Environment")
  
  oss <- c("Windows","Linux")
  for(os in oss) {
    if(os %in% names(logging)) {
      #      print("*")
      osblock <- read_file(file.path(pth$htmlconf,"os.html"))
      if(os=="Windows") {
        osblock <- replacetag(osblock,"OSCOLOR","primary",rmtags=TRUE,fromfile=FALSE)
      } else {
        osblock <- replacetag(osblock,"OSCOLOR","success",rmtags=TRUE,fromfile=FALSE)
      }
      osblock <- replacetag(osblock,"OS",os,rmtags=TRUE,fromfile=FALSE)
      if(logging[[os]]$session$platform$ui == "RStudio") {
        osblock <- replacetag(osblock,"RSTUDIO",rmtags=TRUE,"/RStudio",fromfile=FALSE)
      }
      # header "OS (ARCHITECTURE, RELEASE)": the hardware and the OS R ran in
      # (inside a container that is the image's OS, not the host's)
      release <- logging[[os]]$session$platform$os
      if (is.null(release)) release <- paste(logging[[os]]$release, logging[[os]]$version)
      osblock <- replacetag(osblock,"ARCHITECTURE",rmtags=TRUE,logging[[os]]$machine,fromfile=FALSE)
      osblock <- replacetag(osblock,"RELEASE",rmtags=TRUE,release,fromfile=FALSE)
      computer <- paste0("<code>", logging[[os]]$nodename, "</code>")
      hpc <- logging[[os]]$hpc
      if (!is.null(hpc)) {
        image <- c(hpc$IMAGE_LOCATION, hpc$APPTAINER_CONTAINER, hpc$SINGULARITY_CONTAINER)
        # the cluster name only when the node name does not already show it
        cluster <- hpc$SLURM_CLUSTER_NAME
        if (!is.null(cluster) && grepl(cluster, logging[[os]]$nodename, fixed = TRUE)) cluster <- NULL
        computer <- paste0(
          "HPC (Slurm",
          if (!is.null(cluster)) paste0(", cluster <code>", cluster, "</code>"),
          "), node ", computer,
          if (!is.null(hpc$SLURM_CPUS_ON_NODE)) paste0(", ", hpc$SLURM_CPUS_ON_NODE, " CPUs"),
          if (!is.null(hpc$SLURM_MEM_PER_NODE))
            paste0(", ", round(as.numeric(hpc$SLURM_MEM_PER_NODE) / 1024), " GB memory"),
          if (length(hpc$jobs) > 0)
            paste0("<br>\n\t\t  Slurm job(s): <code>", paste(hpc$jobs, collapse = ", "), "</code>"),
          if (length(image) > 0)
            paste0("<br>\n\t\t  Apptainer image: <code>", image[1], "</code>"))
      }
      osblock <- replacetag(osblock,"COMPUTER",rmtags=TRUE,computer,fromfile=FALSE)
      osblock <- replacetag(osblock,"SESSION",rmtags=TRUE,
                            sessiontext(logging[[os]]$session),
                            fromfile=FALSE)
      if("msconvert" %in% names(logging) && "proteowizard" %in% names(logging) && logging$msconvert$os == os) {
#        print("**msconvert***")
        pwblock <- read_file(file.path(pth$htmlconf,"proteowizard.html"))
        # proteowizard Card
        pwblock <- replacetag(pwblock,"PWRELEASE",logging$proteowizard$release,fromfile=FALSE)
        pwblock <- replacetag(pwblock,"PWBUILD",logging$proteowizard$build,fromfile=FALSE)
        pwblock <- replacetag(pwblock,"PWRUN",paste(logging$msconvert$command,collapse = "\n"),fromfile=FALSE)
#        print(pwblock)
        osblock <- replacetag(osblock, "PROTEOWIZARD", pwblock,rmtags=FALSE,fromfile=FALSE)
        
      }
      #      osblock <- replacetag(osblock,"SESSION",rmtags=TRUE,str_replace_all(toString(capture.output(print(logging[[os]]$session))),",","\n"),
      #                           fromfile=FALSE)
      #print(osblock)
      #      osblock <- replacetag(osblock,"SESSION",rmtags=TRUE,session_info())
      replacetag(softwarefile, toupper(os), osblock,rmtags=FALSE,fromfile=TRUE)
      
      # writeLines(osblock,paste(pth$root,"Processing/0_SoftwareEnvironment/OS.html",sep = "/"))
    }
  }
  
  # Git Card
  # "tag: commit (date)", or "commit (date)" when the commit has no tag; older
  # logging without the separate fields is read from the logged git log
  gitversion <- function(git) {
    commit <- git$commit
    date <- git$date
    if (is.null(commit)) {
      commit <- sub("^commit\\s+", "", git$log[1])
      date <- sub("^Date:\\s+", "", grep("^Date:", git$log, value = TRUE)[1])
    }
    version <- paste0(commit, if (length(date) > 0 && !is.na(date)) paste0(" (", date, ")"))
    tag <- git$describe
    if (length(tag) == 1 && !startsWith(commit, tag)) version <- paste0(tag, ": ", version)
    version
  }
  if (length(logging$git$log) > 0) {
    replacetag(softwarefile, "GITREMOTE", logging$git$remote, rmtags=TRUE,fromfile=TRUE)
    # plain text in <pre>; author e-mail addresses are left out
    gitlog <- sub("^(Author:.*?)\\s*<[^>]*>\\s*$", "\\1", logging$git$log)
    replacetag(softwarefile, "GITLOG", escapehtml(paste(gitlog, collapse = "\n")), rmtags=FALSE,fromfile=TRUE)
    replacetag(softwarefile, "GITCOMMIT", gitversion(logging$git), rmtags=FALSE,fromfile=TRUE)
    runs <- logging$git$runs
    if (!is.null(runs) && nrow(runs) > 1) {
      replacetag(softwarefile, "GITRUNS",
                 paste0("Versions used in this project (operating system, first used):",
                        liformat(paste0("<code>", runs$describe, "</code> (", runs$os, ", ", runs$first, ")"),
                                 listtype = "ul")),
                 rmtags=TRUE, fromfile=TRUE)
    }
  } else {
    replacetag(softwarefile, "GITREMOTE", "repository not recorded", rmtags=TRUE,fromfile=TRUE)
    replacetag(softwarefile, "GITCOMMIT",
               "not recorded (the project folder was not a git clone of the template when the pipeline first ran)",
               rmtags=FALSE,fromfile=TRUE)
  }
  
  # proteowizard Card
  replacetag(softwarefile,"PWRELEASE",logging$proteowizard$release)
  replacetag(softwarefile,"PWBUILD",logging$proteowizard$build)
  replacetag(softwarefile,"PWRUN",paste(logging$msconvert$command,collapse = "\n"))
  #  replacetag(softwarefile,"PWRUN",format(logging$msconvert$tstart, "%b %d %H:%M:%S %Y"))
  
  
  #  if("msconvert" %in% names(logging)) {
  #    replacetag(softwarefile,"MSCONVERT",logprocess(logging$msconvert,pth,
  #                                                   "Raw to mzXML Conversion"))
  #  }
  replacetag(softwarefile,"TICS",logmodes(logging,"tics",softwarefile,pth,"Create TIC Plots"),
             replaceempty=FALSE)
  replacetag(softwarefile,"ISS",logmodes(logging,"iss",softwarefile,pth,"Create IS Plots"),
             replaceempty=FALSE)
  if("xcms" %in% names(logging)) {
    replacetag(softwarefile,"XCMS",logxcms(logging$xcms,softwarefile,pth))
  }
  replacetag(softwarefile,"ROOTPATH","../../", rmtags=TRUE)
}
