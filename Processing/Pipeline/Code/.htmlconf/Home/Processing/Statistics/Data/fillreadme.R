fillreadme <- function(htmlfile, pth) {
  # Primary List
#  templatename <- "data"
#  htmlfile <- starthtmlfile("Processing/Statistics/Data/0_README.html",
#                            templatename, pth,activate=c("Statistics", "Data"),
#                            processing = "Statistics",verbose = FALSE)
  
  replacetag(htmlfile,"MSDATA",
             msdata.html(pth,
                         "Processing/Statistics/Data/MS_data.xlsx"),
             replaceempty=FALSE,rmtags = TRUE)
}
