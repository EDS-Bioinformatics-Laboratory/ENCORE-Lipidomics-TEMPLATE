# makeppt.R - Powerpoint summary in <Project>/Processing/Pipeline/Results
# Run by lipidspipeline.R (step pptx), or on its own from this directory: Rscript makeppt.R
if(!exists("pipeline_running") || is.null(pipeline_running)) {
  os <- Sys.info()['sysname']
  
  if(os == "Windows") {
    if(interactive()==TRUE) {
      setwd(utils::getSrcDirectory(function(){}))
    }
  }
  
  # source("lipidomics_settings.R")
  
  source("init_lipidspipeline.R") # loads things replaces "auxiliary_functions_v1.R"
  #source(paste(pth$preprocessing$code,"auxiliary_functions_v2.R",sep="/")) # functions replaces "auxiliary_functions_
}
# use matlab colors for plotting
palette(matlabcolors())

pptopts<-lipidomics_settings("outputformatting.tsv", filepath = pth$pipeline$settings, as.list = T)

pth <- setpaths()

# read all samplelists into one big data frame
samplefilters <- readsamplefilters(filepath = pth$data$meta)
samplelist <- readsamplelists(pth,samplefilters)

# determine measurement modes
modes <- unique(samplelist$Mode)

# get first mode
df <- samplelist[samplelist$Mode==modes[1],]

ttl <-  gsub("_"," ", pth$projectname)

pptx <- read_pptx(paste(pth$pipeline$code, "/blank.pptx", sep=""))
# pptx <- read_pptx()
## Title slide
pptx <- add_slide(pptx, 
                  layout='Title Slide', 
                  master = "Office Theme")

pptx <- ph_with(pptx, value = ttl,
                location = ph_location_type(type = "ctrTitle"))
pptx <- ph_with(pptx, value = "Lipidomics data processing",
                location = ph_location_type(type = "subTitle"))

## Groups
tbl<-data.frame(table(gsub("_"," ", df$Comment)))
#this should be the same and is clearer but Comment is safer
#tbl<-data.frame(table(gsub("_"," ", df$Group.Label)))
colnames(tbl)<- c("Group", "n =")
pptx <- add_slide(pptx, layout="Two Content", master = "Office Theme")

pptx <- ph_with(x = pptx, value = ttl,
                location = ph_location_type(type = "title"))

pptx <- ph_with(x = pptx, value = autofit(flextable(tbl)),
                location = ph_location_right())
#                location = ph_location_type(type = "body"))
pptx <- ph_with(x = pptx, value = "",
                location = ph_location_left())
#pptx <- ph_with(x = pptx, value = flextable(tbl),
#                location = ph_location_type(id = 4))


p<-layout_properties ( x = pptx, layout = "Two Content" )
print(p)
#pptx <- ph_with(x = pptx, value =  gsub("_"," ", pth$projectname),
#                location = ph_location_type(type = "title"))

# No register() here: the slides need no parallel workers, and setup_bpparam()
# (init_lipidspipeline.R) has registered the ones for this machine.

for (mode in modes) {
  
  pth <- setpaths(mode)
  print(mode)
  
  # create tic plots
  #only creates the plots if they do not exist yet (to recreate: remove them first)
  
  # raw_data@processingData@files unfortunately has absolute paths convert when differnt os is used (to be done) save os with the data
  ##  raw_data <- loadrawdata(mode,pth,samplelist)
  
  TIC_toppt(pth, mode, pptx = pptx)
    
  # maketicplots(raw_data,mode,pth,pptx)
  makeretcorplot(mode,pth,pptx)
}

msdataname <- paste(pth$Annotation,"/MS_data.xlsx",sep="")
if (file.exists(msdataname)) {
  
  # count lipids and display in slide 
  MS_data<-data.frame(readxl::read_excel(msdataname,
                                         sheet = "Primary list (normalized)",col_names = TRUE))
  sumtable0<-as.data.frame(table(MS_data$class))
  print("*")
  # totals <- 
  names(sumtable0)<-c("Class","Size")
  sumtable0$Class <- as.character(sumtable0$Class)
  
  # sumtable0[nrow(sumtable0)+1,] <- list("Class" = "Total", "Size" = sum(sumtable0$Size))
  sumtable0 <- rbind(sumtable0,list("Class" = "Total", "Size" = sum(sumtable0$Size)))
  if("clusterrows" %in% names(pptopts) && !is.na(pptopts$clusterrows)) {
    pptopts$clusterrows <- as.numeric(pptopts$clusterrows)
    sumtable <- split_df(sumtable0, pptopts$clusterrows)
    totalrow <- nrow(sumtable0)%%pptopts$clusterrows
    if(totalrow==0) {
      totalrow=pptopts$clusterrows
    }
  } else {
    sumtable <- sumtable0
    totalrow <- nrow(sumtable0)
  }
  
  
  
  pptx <- add_slide(pptx, layout="Title and Content", master = "Office Theme")
  pptx <- ph_with(x = pptx, value = "Cluster Sizes", 
                  location = ph_location_type(type = "title"))
  #ft <- autofit(flextable(sumtable))
  ft <- flextable(sumtable)
  
  if("clusterrows" %in% names(pptopts) && !is.na(pptopts$clusterrows)) {
    ft <- set_header_labels(ft,
                            X1_Class = "Class", X2_Class = "Class", X3_Class = "Class",
                            X4_Class = "Class", X5_Class = "Class",
                            X6_Class = "Class", X1_Size = "Size", X2_Size = "Size",
                            X3_Size = "Size", X4_Size = "Size",
                            X5_Size = "Size", X6_Size = "Size")
    ft <- padding(ft, j=seq(1,ncol(sumtable)-1), padding.right = 30, part = "all")
  }
  ft <- bold(ft,part="header")
  ft <- bold(ft,i = totalrow, j = c(ncol(sumtable)-1,ncol(sumtable)))
  
  ft <- flextable::align(ft, j = seq(2,ncol(sumtable),2), align= "right")
  ft <- flextable::align(ft, j = seq(2,ncol(sumtable),2), align= "right",part="header")
  
  #ft <- line_spacing(ft, space = 1, part = "all")
  #ft <- align_nottext_col(ft, align = "right",header=T)
  ft
  pptx <- ph_with(x = pptx, autofit(ft),
                  location = ph_location_type(type = "body"), use_loc_size = TRUE)
  print(table(MS_data$class))
  if(1) {
    for (mode in modes) {
      
      pth <- setpaths(mode)
      EICs_toppt(pth, mode=mode, pptx = pptx)
      
      if(0) {
        # raw_data@processingData@files unfortunately has absolute paths convert when differnt os is used (to be done) save os with the data
        raw_data <- loadrawdata(mode,pth,samplelist)
        
        MS_data<-data.frame(readxl::read_excel(msdataname,
                                               sheet = "Primary list (raw)",col_names = TRUE))
        makeISplots(MS_data, raw_data, mode, pth, pptx, pptopts)
      }
    }
  }
}

## output
auto_version <- paste(pth$pipeline$results, "/_", pth$projectname, ".pptx", sep="")
print(pptx, target = auto_version) 
invisible()

edit_version <- paste(pth$pipeline$results, "/", pth$projectname, ".pptx", sep="")
if(!file.exists(edit_version)) {
  file.copy(from = auto_version, to = edit_version, overwrite = FALSE)
}

if(0) {
  
  pptx <- ph_add_text(pptx,
                      type = 'ctrTitle', 
                      str = gsub("_"," ", pth$projectname))
  
  pptx <- ph_add_text(pptx, 
                      type = 'subTitle',
                      str = 'Lipidomics data processing')
  
  pptx <- read_pptx(paste(pth$pipeline$code, "/blank.pptx", sep=""))
  
  # pptx <- read_pptx()
  # add title slide
  pptx <- add_slide(pptx, layout = "Title Slide", master = "Office Theme")
  
  # add Title text
  pptx <- ph_with(pptx, value = gsub("_"," ", pth$projectname),
                  location = ph_location_type(type = "title"))
  
  
  pptx <- add_slide(pptx, layout="Title and Content", master = "Office Theme")
  pptx <- ph_with(x = pptx, value =  gsub("_"," ", pth$projectname),
                  location = ph_location_type(type = "title"))
  
  simple_tbl <- fp_text(color = "black", font.size = 14, shading.color = "white")
  
  pptx <- ph_with(pptx, "", location = ph_location_type(type = "body"))
  
  print(pptx, target = paste(pth$pipeline$results, "/", pth$projectname, ".pptx", sep="")) 
  invisible()
  
  
  #pptx <- ph_add_text(pptx, str = as.data.frame(grps_tbl), style = simple_tbl)
  #pptx <- body_add_table(pptx, grps_tbl, style = simple_tbl)
  # pptx <- ph_with(x = pptx, value = grps_tbl, location = ph_location_type(type = "body"))
  # pptx <- phl_with_flextable(pptx, olay = tblLayout, 1, grps_tbl)
  # pptx <- ph_with(pptx, grps_tbl, location=ph_location_left(), table_conditional_formatting(no_hband=TRUE)) #, table_layout(type = "autofit"))
}
