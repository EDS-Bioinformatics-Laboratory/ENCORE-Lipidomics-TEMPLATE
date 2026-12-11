fillreadme <- function(datafile, pth) {
  load(pth$logging)
  
  scripts <- c("lipidspipeline.R", "makehtml.R", "makeppt.R","init_lipidspipeline.R",
               "lipidspipeline.sh", "run_once.sh")
  script_descriptions <- c("This runs the pipeline and writes run information",
                           "Collects the run information and uses that to create ENCORE README.html files",
                           "Collects run information and creates Powerpoint output",
                           "(Re)initialises the pipeline called by lipidspipeline.R",
                           "Bash shell script that runs lipidspipeline.R in the Apptainer image: on an HPC cluster as a chain of Slurm jobs (run_once.sh), on a Linux PC or in WSL in the background, started again after an error before preprocessing is done",
                           "One Slurm job: runs lipidspipeline.R in the Apptainer image and stops the chain when preprocessing is done")
  
  replacetag(datafile,"MAINSCRIPTS",
             liformat(scripts, link=scripts,
                      description = script_descriptions,
                      listtype="ol",dash="&mdash;"),TRUE)
  
  replacetag(datafile,"SCRIPTCOUNT",as.character(length(scripts)),TRUE)
  
  replacetag(datafile,"PROJECTNAME",pth$projectname,TRUE)
}
