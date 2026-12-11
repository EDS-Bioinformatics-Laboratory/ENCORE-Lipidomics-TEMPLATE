
## ----functions, include=FALSE------------------------------------------------------------------------------------------------------

shell("echo Loading functions... > CON")

# Function generate_heatmaps
# Goal: create heatmaps
# Arguments: dataframe, n_col_df (number of columns of dataframe), sorting_argument (column name to sort with), heatmaptitle and colourpallet, cexCol (column axis text size), cexRow (row axis text size), slice_n (create subset size),  outputfolder (save created heatmap to this folder location)
# Proposed improvements:
# Remarks: !! sym(sorting_argument): is dplyr syntax to convert character columnnames. If sorting on VIP_score you need top 50 highscores, thus descending order
# Note: Scaling and centering on row direction is performed, this might not always be preferable 

generate_heatmaps <- function(dataframe, group_info_heatmap, sorting_argument, heatmaptitle,colourpallet=col2,cexCol=0.5,cexRow=0.5,slice_n=50,outputfolder){
  
  heatmap_df <- dataframe %>%
    dplyr::as_tibble() %>%
    dplyr::arrange(!! sym(sorting_argument)) %>%
    {if(sorting_argument == "VIP_score") dplyr::arrange(.,desc(!! sym(sorting_argument))) else .} %>% 
    {if(sorting_argument == "FDR") dplyr::arrange(.,FDR,name) else .} %>% # In group comparisons the heatmap is not only sorted by FDR but also by name when the same low FDR values are found
    dplyr::slice_head(n = slice_n) %>%
    dplyr::select(c(1,which(grepl(paste(group_info_heatmap, collapse="|"), colnames(.))))) %>% # Wever, check ncol! (because its merged with data_vip in Multiple comparison) 
    {. ->> heatmap_name } %>%  # When you convert a tibble to a matrix you lose rownames, but they are needed for the heatmap
    dplyr::select(-c(name)) %>%
    as.data.frame() %>%
    dplyr::mutate(across(where(is.character), as.numeric)) %>%
    as.matrix()
  
  #dplyr::select(c(1,which(grepl(paste(general_classnames_checked_min_Batch, collapse="|"), colnames(general_df_checked_min_Batch_secundary)
  # set heatmap_df from heatmap
  rownames(heatmap_df) <- heatmap_name$name

  # col2 <- colorRampPalette(rev(c("#67001F", "#B2182B", "#D6604D", "#F4A582","#FDDBC7", "#FFFFFF", "#D1E5F0", "#92C5DE","#4393C3", "#2166AC", "#053061")))
  pdf(file = paste(outputfolder,"/",heatmaptitle,".pdf",sep = ""),useDingbats = FALSE, width = 10, height = 12)
  gplots::heatmap.2(heatmap_df, 
            main = heatmaptitle,
            Rowv=FALSE, 
            Colv=FALSE,
            dendrogram="none",  
            distfun=dist, na.rm=TRUE, 
            srtCol=315,    # angle of x-axis text
            adjCol=c(0,0), #position of x-axis text
            adjRow=c(0.0,0),
            offsetCol = 0,
            #offsetRow = 8,
            col=colourpallet(200),
            cexCol=cexCol, # size of the sample names
            cexRow=cexRow, #size of the metabolite names
            scale="row",  #BUG: 21-07-2022: D6_phytane dataset, Error in seq.default(-extreme, extreme, length = breaks) : 'from' must be a finite number
            tracecol=NULL,
            #breaks = 501,
            #ColSideColors=ff, 
            margins=c(8, 9),
            key=TRUE,
            #lhei=c(0.4,5), # add hashtag if you want to have legends
            #lwid=c(1,5), # add hashtag if you want to have legends
            keysize = 0.50, # size of z-score legend
            #key.par = list(cex=0.4),
            sepcolor = "black",
            sepwidth = c(0.005,0.005),
            colsep=1:ncol(heatmap_df),
            rowsep=1:nrow(heatmap_df),
            #( "bottom.margin", "left.margin", "top.margin", "left.margin" )
            key.par=list(mar=c(3.5,0,3,0))
            )
  dev.off()
}

# Function make_quality_report
# Goal: make quality report pdf from pool and/or batch samples data and save them locally or on G:
# Arguments: QC_sample; either Batch or Pool character vector, QC_sample_index, quality_df (dataframe containing batch and or pool samples), foldername
# Proposed improvements: Batch Pool renaming?

make_quality_report <- function(QC_sample, QC_sample_index,quality_df, myfoldername=foldername){
  if(QC_sample == "Pool"){
    my_folder_name <<- paste(myfoldername, "/Pool quality control", sep="") #2020v2 change
    dir.create(my_folder_name)
    setwd(my_folder_name)

  }else if (QC_sample == "Batch"){
    my_folder_name <<- paste(myfoldername, "/Batch quality control", sep="")
    dir.create(my_folder_name)
    setwd(my_folder_name)
  }
  
  # Select the Pool or batch samples, calculate mean,SD,CV% and save as xlsx
  Quality_control_df <<- subset(quality_df, select = QC_sample_index) %>% 
    dplyr::mutate(Average =rowMeans(.,na.rm = TRUE)) %>% #
    dplyr::mutate(SD =apply(.[,grep(pattern = QC_sample,x = colnames(.),ignore.case = TRUE)],1,sd,na.rm=TRUE)) %>% # BUG_11, SD was calculated with rowmeans column included!!!
    dplyr::mutate(CV =(SD/Average)*100) %>% 
    dplyr::mutate(Metabolite=quality_df$name) %>% # Wever: Metabolite=name ? That is safer option
    dplyr::relocate(where(is.character)) %>% 
    dplyr::arrange(Metabolite)
  
  # Note: when only 1 value is available, the CV will be 0, and the quality cannot be evaluated, it would be fair to reconstruct the CV as NA. 
  # It is highly unlikely that CV will be 0 because you have identical values
  
  Quality_control_df$CV[Quality_control_df$CV ==0] <- NA
  # v6.4.12 AD replaced WriteXLS by openxlsx2
  # WriteXLS::WriteXLS(Quality_control_df, 
  #       ExcelFileName = "Quality Data.xlsx", 
  #        SheetNames = "Quality data", 
  #        BoldHeaderRow = TRUE, 
  #        FreezeRow = "1", 
  #        FreezeCol = "1",
  #        AdjWidth = TRUE,
  #        AutoFilter = TRUE)
  write_excel_styled(
    x = Quality_control_df,
    file = "Quality Data.xlsx"
  )

  
  # UPDATE: TESTING 21P0081, if QC samples are empty the quality is overestimated, there needs to be a new category! This should be mentioned in the QC report!
  Quality_controle_df_selection <- Quality_control_df %>% 
    dplyr::select(c("Metabolite","Average", "SD", "CV")) %>%
    dplyr::arrange(Metabolite) %>% 
    dplyr::mutate(Significance=ifelse(CV <30,"1> Below 30 percent",NA)) %>%
    dplyr::mutate(Significance=ifelse(CV >30,"2> Above 30 percent",Significance)) %>%
    dplyr::mutate(Significance=ifelse(CV >50,"3> Above 50 percent",Significance)) %>%
    dplyr::mutate(Significance=ifelse(is.na(CV),"4> CV is NA", Significance)) %>%
    dplyr::group_by(Significance)
  
  # This should be a function: relation between plotsize and df dimensions
  plotsize_1 <- length(unique(Quality_controle_df_selection$Metabolite))/20
  plotsize_long_1 <- plotsize_1/5
  
  #pdf(file = "Qualplot.pdf",useDingbats = FALSE,  width = plotsize_1, height = plotsize_long_1)
  qual_plot <<- ggplot(dplyr::filter(Quality_controle_df_selection,!(is.na(CV))), 
                      aes(Metabolite, 
                          CV)) +
    geom_hline(yintercept = c(30, 50),linetype="dotted") +
    geom_point(aes(col=Significance),size=3) +
    
    scale_color_manual(values=c("dimgrey","darkgreen","darkred"), name=paste("Coefficient of variation")) +
    geom_text_repel(data=filter(as.data.frame(Quality_controle_df_selection), CV>50), aes(label=Metabolite)) +
    
    labs(y="CV percentage") +
    theme(axis.title.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.x=element_blank(),
          axis.line = element_line(size = .5, colour = "black"),
          plot.background = element_rect(fill = 'white', colour = 'white')
    )
  ggplot2::ggsave(filename = "Qualplot.pdf",width =plotsize_1,height=plotsize_long_1,limitsize = FALSE )
  #dev.off()
  
  # Bake a pie chart
  # Set in memory, this is used in the Latex file to create table
  Quality_controle_pie <<- Quality_controle_df_selection %>% 
    dplyr::summarize(counts=n())
  
  # 12-8-2022 Wever, ALD YORRICK: If all lipid species in the QC samples could be measured and all CV's could be calculated you have only 3 categories:
  if("4> CV is NA" %in% Quality_controle_pie$Significance){
    lbls <- c("Good", "Moderate", "Use caution","not measured in QC")
  } else{
    lbls <- c("Good", "Moderate", "Use caution")  
    }
    
  pct <- round(Quality_controle_pie$counts/sum(Quality_controle_pie$counts)*100,digits = 1)
  lbls <- paste(paste(lbls, pct),"%",sep="") # add % to labels 
  
  ggplot(Quality_controle_pie, aes(x = "" , y = pct, fill = forcats::fct_inorder(lbls))) + #couldnt find package?? forcats::fct_inorder(lbls))
    geom_bar(width = 1, stat = "identity") +
    coord_polar(theta = "y", start = 0 ) +
    scale_fill_brewer(palette = "Greens", direction = -4) +
    geom_label_repel(aes(label = paste0(pct, "%")), size=10, show.legend = FALSE, nudge_x = 1,force=2.5) +
    guides(fill = guide_legend(title = "Quality")) +
    theme_void()+
    theme(legend.title=element_text(size=15),legend.text = element_text(colour="black", size = 15))
  ggsave("Pie chart.pdf",width =10,height = 5)
  
  if(QC_sample == "Batch"){
    # save locally first!!! make report than move!
    QC_sample <<- "Batch"

    save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","quality_Batch.RData",sep = ""))

    
  } else if(QC_sample == "Pool"){
    QC_sample <<- "Pool"
    #save.image(file=paste(QC_archive_folder,"/Workspaces/quality_Pool.RData",sep = ""))
    save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","quality_Pool.RData",sep = ""))

  }
  
  # Generate quality control report
  setwd(my_folder_name)
  print(paste("Creating ", QC_sample," Quality report in ",my_folder_name,sep = ""))
  shell(paste0("echo Creating ", QC_sample," Quality report in ",my_folder_name," > CON"))

  print(Sweave(paste(input_stats_dir,"quality_report.Rnw",sep = ""), encoding = "UTF-8")) #v3 newest
  print(tools::texi2pdf("quality_report.tex"))
  
  file.remove("quality_report.aux","quality_report.log","quality_report.tex", "quality_report-concordance.tex","quality_report-plot1.pdf","Pie chart.pdf","Qualplot.pdf")
  
}
######## end QC report function #######

# Function remove_batch_pool
# Goal: Discard Batch and pool samples from classnames (group names) and dataframe (columns)
# Arguments: df; dataframe, usually annotation_IS, classnames
# Proposed improvements: What if there are no Batch and pool samples? empty df?
# Function is updated 18-2-2022 v4.2 because you want to discard empty samples before totals will be calculated

remove_batch_pool <- function(df,classnames){
  if(is.data.frame(df)){
    
    # adjust dataframe, remove Batch, pool and IS samples  
    df <- df[,grep(x = colnames(df), pattern = "Batch|Pool|_IS_|Quality_Control",ignore.case = TRUE,invert=TRUE)]

    # Remove Batch, Pool and IS from group info variable
    classnames <- as.character(classnames)
    classnames <- classnames[grep(x = classnames, pattern = "Batch|Pool|_IS_|Quality_Control",ignore.case = TRUE,invert=TRUE)] %>%
      as.factor()
    
    # Search for empty species
    search_empty_species <- which(apply(X = dplyr::select(df,which(grepl(paste(classnames, collapse="|"), colnames(df)))),1,function(x) all(is.na(x))))
    
    if(length(search_empty_species) != 0){
      print("The following lipid species are discared because all values, after Pool/Batch/Quality_Control deletion, are NA")
      shell("echo The following lipid species are discared because all values, after Pool/Batch/Quality_Control deletion, are NA > CON")
      shell(paste0("echo ", paste0(df$name[search_empty_species],collapse = " + ")," > CON"))

      print(df$name[search_empty_species])
      df<- df[-search_empty_species,]
      }
    
    }
  else {
    print("The remove_batch_pool function has a df argument which is not of class data.frame")
    shell("echo The remove_batch_pool function has a df argument which is not of class data.frame > CON")

    }
  return(list(df,classnames))
}

# Function generate_boxplots_pdf
# Goal: A default boxplotting function which is frequently used (e.g. main species)
# Arguments: df (dataframe),X_values (the values to plot on the x-axis),filename (filename to save pdf),plotsize (varying plot height depending on the amount of peakgroups per species), plotsize_long=NA (plot width parameter, depending on amount of peakgroups per species),outlier_size (outlier point size, not always needed),facet_wrap=FALSE (conditional in case facet_wrap is called)
# Proposed improvements: funs.arg= list(mult=1) Deprecated??

# Separate function needed for CPU parallelisation
generate_boxplots_pdf <- function(df,X_values,filename,plotsize, plotsize_long=NA,outlier_size,facet_wrap=FALSE,Statistics_level=NA){
  
  # BUG_15: Boxplots are made using non-imputed data, thus groups can be empty for some lipid species (i.e. KO phenotype). If this occurs
  # the layout will be changed and geom_points will not align with the boxplot. You want the groups still visible but empty space in boxplot?
  # The statistics for the equivalents data, don't have a totals Excel tab, and have to be calculated. When there are NA values for all the samples in a group,
  # the sum will be 0. Log10(0)= -Inf and datapoints will be discarded. Therefore remove 0 values and the layout will improve
  
  # if(length(df %>% dplyr::filter(Intensity == 0 | is.na(Intensity)))){
  #   #shell("echo creating Boxplots:There are missing lipid intensities or lipid class summations of intensities is zero, discarding (log10(0) = inf and NA are removed by ggplot) > CON")
  #   print("creating Boxplots:There are missing lipid intensities or lipid class summations of intensities is zero, discarding (log10(0) = inf and NA are removed by ggplot)")
  # }
  # Zero values are removed (result of manually calculating lipid class summed intensities containing all NA values)
  
  df <- df %>% 
    dplyr::filter(Intensity != 0)

  p1 <-ggplot(data = df, aes(x={{X_values}}, y=log10(Intensity), fill =Group)) + 
    stat_summary(fun.data = "mean_sdl", fun.args=list(mult=1),position=position_dodge(width = 0.75),aes(group = Group), geom = "pointrange", color = "gray") +
    geom_boxplot(outlier.color = "red", outlier.size=outlier_size, alpha = 0.5 ) + scale_x_discrete(drop = FALSE) +
    geom_point(shape = 1,size=outlier_size, position=position_dodge(width = .75),aes(group = Group))
  if(facet_wrap){
    if(Statistics_level =="Group_classes"){
      p1 + facet_wrap( ~ df$name, scales="free_y",labeller = label_value)+ theme(axis.text.x = element_text(angle = 45, hjust = 1)) +xlab(NULL) #+theme(axis.text.x=element_blank())

    }else{
      p1 + facet_wrap( ~ df[[X_values]], scales="free_y",labeller = label_value) + labs(x="lipids species",y="log10 Intensity") +theme(axis.text.x=element_blank())
    }

  }else{
    if(Statistics_level =="Group_classes"){
      p1 + theme(axis.text.x = element_text(angle = 90, hjust = 1)) + labs(x="lipids species",y="log10 Intensity") #BUG_15 facetgrid makes x-axis ugly, simplify
      #p1 + facet_grid(.~name)+ labs(x="lipids species",y="log10 Intensity") + theme(axis.text.x=element_blank()) #BUG_15 lipid species name in header, space is to little!
    } else{
      p1 + labs(x="lipids species",y="log10 Intensity") + theme(axis.text.x = element_text(angle = 45, hjust = 1))

    }
  }
  ggsave(filename = filename, width =plotsize,height = plotsize_long,limitsize = FALSE)

}

# Function set_plotsize
# Goal, adjusting boxplots according to amount of species and groups
# Arguments; df (dataframe), groups (group info variable e.g. classNames)
# Proposed improvements: find the optimal ratio between sz and plotsize and amount of species/groups

set_plotsize <- function(df, groups){
  # Set margins; This can be ratio dependent? Program a bit better later and in function
  
  plotsize <- length(unique(df))/2.5
  plotsize_long <- plotsize/20
  
  #in case the plot will end up too small, set size limit
  if((plotsize < 10)){
    plotsize <- 15
  }
  
  if((plotsize_long < 5)){
    plotsize_long <- 5
  }
  
  #plot all together
  sz <- 1
  if (length(levels(groups))/length(groups) > 40) { sz <- 0.8 }
  if (length(levels(groups))/length(groups) > 80) { sz <- 0.6 }
  if (length(levels(groups))/length(groups) > 120) { sz <- 0.4 }
  
  return(list(plotsize,plotsize_long,sz))
}

# Function species_main_function
# Goal: Function used in foreach for parallel computing. Calculates heatmaps, PCA, boxplots and RF if certain df conditions are meet. 
# Arguments: species (peakgroup: e.g. TG, DG),df,classNames (vector with grouping info),foldername (foldername for saving pdf's)
# Proposed improvements: 

species_main_function <- function(species,df,df_imputated,classNames,foldername){
  # create dir
  print(species)
  dir.create(paste(foldername,"/",species,sep = ""))
  
  # create subset
  # v5.3.4. introduce pivot_wider because gather is not supported anymore

  species_info_main_subset <- df %>% 
    dplyr::filter(class == species) %>% 
    dplyr::select(c("name","class",which(grepl(paste(classNames, collapse="|"), colnames(.))))) %>% 
    #tidyr::gather(Samples,Intensity,-c(name,class)) %>% 
    tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(name,class)) %>% 
    dplyr::mutate(Group = sapply(.$Samples, function(x){
      group <- levels(classNames)[sapply(levels(classNames),grepl,x)]})) #NOTE: nice solution! implement in df manipulation functions in previous steps
  
  # create subset
  # v5.3.4. introduce pivot_wider because gather is not supported anymore
  species_info_main_subset_imputated <- df_imputated %>% 
    dplyr::filter(class == species) %>% 
    dplyr::select(c("name","class",which(grepl(paste(classNames, collapse="|"), colnames(.))))) %>% 
    #tidyr::gather(Samples,Intensity,-c(name,class)) %>% 
    tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(name,class)) %>% 
    dplyr::mutate(Group = sapply(.$Samples, function(x){
      group <- levels(classNames)[sapply(levels(classNames),grepl,x)]}))
  
  
  
  # REVISION: PC gives error in the test set : non-conformable arrays, discard samples which contain only NA values, and adjust group info variable accordingly.
  # WEVER: shouldn't there be a check per species/group/sample if they are completely empty? Make function
  # Q V4.1 :It is possible to have empty species? Yes if a sample was deleted in NP or RP based on a bad TIC.
  # But you also don't want to miss KO vs WT effects!!! SO check beforehand if all species are NA for each column/mode combo
  
  # Find samples with only NA values
  filter_samples_species <- species_info_main_subset_imputated %>% 
    dplyr::group_by(Group,Samples) %>% 
    dplyr::summarise(total=sum(Intensity,na.rm = TRUE)) %>% 
    dplyr::ungroup() 
  
  #Retrieve index for these samples and adjust group info variable, but include safety
  if(length(which((filter_samples_species$total==0))) !=0){
    print(paste("The sample: ", paste0(filter_samples_species$Samples[which((filter_samples_species$total==0))],collapse = " | ")," for species ", species, " are all NA, or 0, are they empty or is there a WT/KO effect, or is the IS lower than the cut-off threshold?",sep = ""))
    shell(paste0("echo The sample: ", paste0(filter_samples_species$Samples[which((filter_samples_species$total==0))],collapse = " + ")," for species ", species, " are all NA, or 0, are they empty or is there a WT/KO effect, or is the IS lower than the cut-off threshold? > CON"))

  }

  # Set margins; This can be ratio dependent? Program a bit better later and in function
  calculate_plotsize <- set_plotsize(df = species_info_main_subset$name,groups = classNames)
  plotsize <-unlist(calculate_plotsize[1])
  plotsize_long <- unlist(calculate_plotsize[2])
  sz <- unlist(calculate_plotsize[3])
  
  # v6.4.7 there is only one lipid species per lipid class, the "Boxplot all.pdf" and "Boxplots.pdf" will be similar and therefor redundant.
  if(length(unique(species_info_main_subset$name)) > 1){
    generate_boxplots_pdf(df = species_info_main_subset,
                  X_values = name, # v5.1.3 adjusted species_info_main_subset$name
                  filename = paste(foldername,"/",species,"/Boxplots all.pdf",sep = ""),
                  plotsize = plotsize,
                  plotsize_long = plotsize_long,
                  outlier_size = sz,
                  Statistics_level = "NA" )
  }

  generate_boxplots_pdf(df = species_info_main_subset,
              X_values = "name",
              filename = paste(foldername,"/",species,"/Boxplots.pdf",sep = ""),
              plotsize = plotsize,
              plotsize_long = plotsize,
              outlier_size = sz,
              facet_wrap = TRUE,
              Statistics_level = "NA")
  
  # Generate heatmaps only if you have more than 2 samples? Check if this works for e.g. Cholesterol
  # This becomes messy and uninterpretable when many species are included.
  
  heatmap_df_main_species <- species_info_main_subset %>% 
    dplyr::select(-c(class,Group)) %>% 
    tidyr::pivot_wider(names_from = Samples, values_from = Intensity)
  
  # set condition, heatmap should at least have 2 rows and 2 columns
  if(nrow(heatmap_df_main_species) >= 2 & ncol(heatmap_df_main_species) >= 2){
      generate_heatmaps(dataframe = heatmap_df_main_species,
                        group_info_heatmap = classNames,
                        sorting_argument = "name",
                        heatmaptitle = paste(species,"Heatmap"), 
                        colourpallet=col2,
                        cexCol=0.5,
                        cexRow=0.5,
                        slice_n=1000,
                        outputfolder = paste(foldername,"/",species,sep = ""))
  }

  
  # Calculate random Forest Variance importance plot

  # Spread function is retired thus I implemented the pivot_wider function, this also makes a previous dplyr hack about the grouping obsolete. 
  # Here the imputated dataframe should be used
  # 16-6-2022 BUG 21P0081 Ribosomopathy dataset, empty TIC, PCA and RF are sensitive to these empty TIC's, take them out for the RF and PCA calculations
  # NOTE 16-6-2022 Check when there are no missing samples, if it doesn't crash
  
  ###### 20-2-2023 v6.4.5 MAJOR REVISION, KNOTNERUSS BUG_12######
  # Search for sample that match the name of the missing TICS detected earlier
  species_info_main_subset_imputated_TIC_CHECK <- species_info_main_subset_imputated %>% 
    filter(Samples %in% as.vector(filter_samples_species$Samples[which((filter_samples_species$total==0))]))
  
  # Check if for this lipid class all intensities are NA and if the dataframe is not empty (NO missing samples detected)
  if(nrow(species_info_main_subset_imputated_TIC_CHECK) !=0 & all(is.na(species_info_main_subset_imputated_TIC_CHECK$Intensity))){
    
    # delete the missing samples from the dataframe
    print(paste("Missing TIC's/sample detected, deleting sample(s): ",as.vector(filter_samples_species$Samples[which((filter_samples_species$total==0))])," for RF and PCA calculations in species stats section",sep = ""))
    shell(paste0("echo Missing TIC's/sample detected, deleting sample(s): ",paste0(as.vector(filter_samples_species$Samples[which((filter_samples_species$total==0))]),collapse = " + ")," for RF and PCA calculations in species stats section > CON"))
    
    # species_info_main_subset_imputated_TIC_CHECK <- species_info_main_subset_imputated %>% 
    #   filter(!(Samples %in% as.vector(missing_TIC$samples)))
    
    # In the filter_samples_species variable we have the summed intensities per sample, thus a sum of 0 indicates a missing TIC or a KO phenotype. The RF and PCA function cannot handle this thus
    # this sample should be discarded
    
    species_info_main_subset_imputated_TIC_CHECK <- species_info_main_subset_imputated %>% 
      filter(!(Samples %in% as.vector(filter_samples_species$Samples[which((filter_samples_species$total==0))])))
 
    classNames_TIC_CHECK <- species_info_main_subset_imputated_TIC_CHECK %>% 
      dplyr::select(Samples,Group) %>% 
      dplyr::distinct() %>% 
      dplyr::select(Group) %>%
      unlist(use.names = FALSE) %>% 
      as.factor()
    
    #species_info_main_subset_imputated_TIC_CHECK$Group
    
  } else{
    species_info_main_subset_imputated_TIC_CHECK <-species_info_main_subset_imputated
    classNames_TIC_CHECK <- classNames
  }
  
  # Now we have to transpose the dataset for the RF and PCA functions
  species_info_main_subset_rf_imputated <-species_info_main_subset_imputated_TIC_CHECK %>% 
    dplyr::select(-c(class, Group)) %>% 
    tidyr::pivot_wider(names_from = name, values_from = Intensity) %>%
    tibble::column_to_rownames(var = "Samples")

  # Extra check if the group info variable and the sample order in the dataframe match, this is crucial for RF reproducibility
  
  if(all(sapply(1:length(classNames_TIC_CHECK), function (y) grepl(pattern = classNames_TIC_CHECK[y], x = rownames(species_info_main_subset_rf_imputated)[y])))){
    print(paste(species,": ClassNames variable (group info) matches the rownames of the RF dataframe!",sep = ""))
    shell(paste0("echo ",species,": ClassNames variable (group info) matches the rownames of the RF dataframe! > CON"))
    
  } else{
    print(paste(species, "The ClassNames variable (group info) DOES NOT matches the rownames of the RF dataframe!",sep = ""))
    shell(paste0("echo ",species,"The ClassNames variable (group info) DOES NOT matches the rownames of the RF dataframe! > CON"))
    
    stop()
  }

  # If there are more than 2 peakgroups annotated than perform RF and PCA calculations.
  if(ncol(species_info_main_subset_rf_imputated)>2){
    data_pca <- generate_pca_pdf(df_pca =species_info_main_subset_rf_imputated,
                                 file_name_extension = "", 
                                 group_info_pca = classNames_TIC_CHECK,
                                 figure_col = cols_main[1:length(levels(classNames_TIC_CHECK))],
                                 figure_pch = 19, 
                                 foldername = paste(foldername,"/",species,"/",sep = ""))
    
    rf_output <- generate_rf_pdf(df_rf = species_info_main_subset_rf_imputated,
                                 group_info_rf =classNames_TIC_CHECK,
                                 filename = paste(foldername,"/",species,sep = ""),
                                 no_of_colors=50)

  }
}# end of species_main_function


  
# Function generate_pca_pdf
# Goal: Function to calculate PCA and create output pdf files
# Arguments: df_pca (dataframe),file_name_extension (character value for naming files),classNames_annotation (groupinformation (factors),figure_col (color vector used for plot),figure_pch (data point size in plots), foldername (folder location for generated pca pdf's)
# Proposed improvements: 

generate_pca_pdf <- function(df_pca,file_name_extension,group_info_pca,figure_col,figure_pch, foldername){

  #  v6.2.0 PCA on one species is nonsense, therefore only generate a plot if there are at least 2 lipid species available
  if(ncol(df_pca) > 1){
    result <- mixOmics::pca(df_pca, ncomp = 2, center = TRUE, scale = TRUE)
    
    pdf(file = paste(foldername,"/PCA",file_name_extension,".pdf",sep = ""),useDingbats = FALSE, width = 10, height = 10)
    plotIndiv(result,
            group = group_info_pca,
            title = "PCA",
            ind.names = FALSE,
            col = figure_col[1:length(levels(group_info_pca))],
            pch = figure_pch,
            ellipse = TRUE, 
            legend = TRUE
            )
    dev.off()
  } 
}

# Function generate_plsda_pdf
# Goal: Function to calculate PLS-DA and create output pdf files
# Arguments: df (dataframe),group_info (group information (factors), PredI (Integer: number of components (predictive components in case of PLS and OPLS) to extract)), foldername (path to save pdf results)
# Proposed improvements: 

generate_plsda_pdf <- function(df_plsda, group_info_plsda, predI=2, Statistics_level,file_name_extension="",figure_col = figure_col, figure_pch=figure_pch,foldername){
  
  # Only a PLSDA with 2 components is calculated, it is not an OPLSDA as discussed with Adrie, 13-12-2022 v6.2.0
  print("Creating PLS-DA")
  ## Create alternative PLS-DA plots ##
  shell("echo Creating PLS-DA > CON")

  plsda <- mixOmics::plsda(df_plsda, group_info_plsda, ncomp = 2) # where ncomp is the number of components wanted. IF NCOMP CHANGES YOU MIGHT HAVE TO SELECT ANOTHER COLUMN WITH VIP SCORES DURING THE DF MERGE (see discussion Perry)

  pdf(file = paste(foldername,"/PLS-DA",file_name_extension,".pdf",sep = ""),useDingbats = FALSE, width = 10, height = 10) 
  mixOmics::plotIndiv(plsda,
          title = "PLS-DA",
          ind.names = FALSE,
          col = figure_col[1:length(levels(group_info_plsda))],
          pch = figure_pch,
          ellipse = TRUE,
          legend = TRUE)
  dev.off()
  return(plsda)
  
}

# Function generate_rf_pdf
# Goal: Function to calculate Random Forest variable importance scores. RF cannot handle missing cases, thus 2 filter steps are performed, first; discard samples which have only NA values for all species, second; filter out incomplete species.
# Arguments: df_rf (dataframe),filename (character value for naming files),group_info_rf (groupinformation (factors)), no_of_colors (number of colors used)
# Proposed improvements: 

generate_rf_pdf <- function(df_rf,group_info_rf,filename,no_of_colors=85){
  
  # if there are any NA values in a lipid species because of missing TICS, otherwise it should be imputated!
  if(any(is.na(df_rf))){
    print("NA values found in Random Forest calculations, are there empty samples? TIC's? missing IS for normalization?, deleting lipid species, mentioned in text file")
    shell("echo NA values found in Random Forest calculations, are there empty samples? TIC's? missing IS for normalization?, deleting lipid species, mentioned in text file > CON")

    sink(file =paste(filename,"/Random_Forest_deleted_species.txt",sep = ""))
    print(colnames(df_rf)[!complete.cases(t(df_rf))])
    sink()
    
    df_rf <- df_rf[,which(complete.cases(t(df_rf)))]
    
  }
  
  # IMPORTANT NOTE: Because you set seed, the column index to create the trees will be the same, this means if you change column (i.e. sample) order in the same data frame, you can get different results, see statistics newsletter!
  # v5.3.2 Knotnerrus dataset bug: 
  
  if(length(df_rf)){
    set.seed(415) #Random number for the random forest calculation
    rf_results <- randomForest::randomForest(df_rf, group_info_rf, importance=TRUE)
  
    pdf(file = paste(filename,"/Random forest.pdf",sep=""),useDingbats = FALSE, width = 10, height = 10)
    randomForest::varImpPlot(rf_results,
               sort = T,
               n.var = min(50, nrow(rf_results$importance)),
               cex = 0.6,
               pt.cex = 1.3,
               bg = col2(no_of_colors),
               main = "Variable Importance"
    )
    dev.off()
    
    sink(file =paste(filename,"/Random Forest.txt",sep = ""))
    print(rf_results)
    sink()
  
    return(rf_results)
  } else{
    print(paste("The dataframe for species ", filesstrings::after_last(string = filename,pattern = "/")," is empty, most likely caused by a missing IS",sep = ""))
    shell(paste0("echo The dataframe for species ", filesstrings::after_last(string = filename,pattern = "/")," is empty, most likely caused by a missing IS > CON"))

  }

}

# function: calculate_summed_data_CV
# Goal: Function to create Excel file which calculates CV, mean and SD
# Arguments: df_summed_data (general dataframe; classNames_summed_data (general group info variable)); check_single_sample_totals (information about singles samples per group); output_folder (location of output);
# Return: main_comparison_summed_data_boxplots (dataframe to create boxplots)

calculate_summed_data_CV <- function(df_summed_data,classNames_summed_data,check_single_sample_totals=NA,output_folder){
  #df_summed_data_input_boxplots <- df_summed_data # df to create summary boxplots later. RETURN THIS DF
  
  # we still need the variable so we make a seperate variable for the calculate_summed_data_CV function argument
  # if(!(identical(check_single_sample_totals,character(0))) & !(is.na(check_single_sample_totals))){
  #     classNames_summed_data <- as.character(classNames_summed_data)
  #     classNames_summed_data <- classNames_summed_data[-which(grepl(x = classNames_summed_data,pattern =paste(check_single_sample_totals,sep = "",collapse = "|")))] %>% 
  #       as.factor()
  # }
  
  if(!(identical(check_single_sample_totals,character(0)))){
    #if(!(is.na(check_single_sample_totals))){ # v6.4.8 (2-1-2024) UMD Catalys set BUG: length>1: 3 groups with one sample, this gives 3x TRUE logical outcome instead of 1x TRUE, if statement will break. 
    # As there is no NA value as input anymore, this if statement is obsolete. 
      classNames_summed_data <- as.character(classNames_summed_data)
      classNames_summed_data <- classNames_summed_data[-which(grepl(x = classNames_summed_data,pattern =paste(check_single_sample_totals,sep = "",collapse = "|")))] %>% 
        as.factor()
     # }
    }
  
  for(i in 1:length(levels(classNames_summed_data))){
    # v6.4.8 Problem:  Equivalents had only one class (PE), thus one row, cannot perform rowMeans (need at least 2 rows)
    # Solution: added if statement
    
    # v6.4.8 BUG: SD is calculated with the average column included, so is underestimated! 
    # Solution: created df_summed_data_index with column positions prior to average column creation
    
    df_summed_data_index <- grep(levels(classNames_summed_data)[i],colnames(df_summed_data))
    
    if(nrow(df_summed_data)>1){
      df_summed_data <- df_summed_data %>% 
        as_tibble() %>% 
        dplyr::mutate(!!(paste("Average",levels(classNames_summed_data)[i],sep="_")) := rowMeans(sapply(df_summed_data[df_summed_data_index],as.numeric),na.rm = TRUE)) %>%
        dplyr::mutate(!!(paste("SD",levels(classNames_summed_data)[i],sep="_")) := apply(sapply(df_summed_data[df_summed_data_index],as.numeric),1, function(x) sd(x,na.rm = TRUE)))
      
      #mutate(!!(paste("COV",levels(classNames_annotation)[i],sep="_")) := df_summed_data_input[paste("SD",levels(classNames_summed_data)[i],sep="_")] / df_summed_data_input[paste("Average",levels(classNames_summed_data)[i],sep="_")])
      df_summed_data[paste("CV",levels(classNames_summed_data)[i],sep="_")] <- df_summed_data[paste("SD",levels(classNames_summed_data)[i],sep="_")] / df_summed_data[paste("Average",levels(classNames_summed_data)[i],sep="_")]
      } else {
        
      df_summed_data <- df_summed_data %>% 
        as_tibble() %>% 
        dplyr::mutate(!!(paste("Average",levels(classNames_summed_data)[i],sep="_")) := mean(sapply(df_summed_data[df_summed_data_index],as.numeric),na.rm = TRUE)) %>%
        dplyr::mutate(!!(paste("SD",levels(classNames_summed_data)[i],sep="_")) := sd(sapply(df_summed_data[df_summed_data_index],as.numeric),na.rm = TRUE))
      
      #mutate(!!(paste("COV",levels(classNames_annotation)[i],sep="_")) := df_summed_data_input[paste("SD",levels(classNames_summed_data)[i],sep="_")] / df_summed_data_input[paste("Average",levels(classNames_summed_data)[i],sep="_")])
      df_summed_data[paste("CV",levels(classNames_summed_data)[i],sep="_")] <- df_summed_data[paste("SD",levels(classNames_summed_data)[i],sep="_")] / df_summed_data[paste("Average",levels(classNames_summed_data)[i],sep="_")]
      }
    } 

  #dir.create(paste(folder_name_summed,"/_Summed major classes",sep = ""))

  # Check if the file is not open, which sometimes happen to check the data and want to rerun the stats. NO total_data.csv, no result!!
  tryCatch(write.csv(df_summed_data, file = paste0(output_folder,"/Class totals (normalized) CV.csv")), error=function(e) {
    print("File total_data.csv could not be saved, check if the file is open")
    shell("echo File total_data.csv could not be saved, check if the file is open > CON")
    stop("Totals Excel file is too important to skip, please check if file is open in Excel",call. = TRUE)
  })
}
########################################

  #Function: generate_vip_scores_Excel
  #Goal: merges the vip scores from the plsa-da
  #Arguments: plsda_results (df result from plsda), df_tibble_unimputated_data (df in tibble format with the correct amount of samples), classNames_for_vip_Excel (variable containing sample group info), Statistics_level (character vector directing to Main/MC/All group or group comparisons stats)
  #Return: df_Excel (dataframe, in memory, for ouput to Latex and Excel, groups_comparisons (tibble with requested group comparison, could be manually adjused, formaly know as the_matrix))
  #Improvements:
  
generate_vip_scores_Excel <- function(plsda_results, df_tibble_unimputated_data, df_tibble_imputated_data=NA, classNames_for_vip_Excel, Statistics_level, foldername, groups_comparisons=NA){

  # This can be a function, arguments: data_plsda, Main_df_tibble, classNames_annotation_Main; return: Main_df_Excel (memory for Latex)
  print("Creating VIP scores")
  shell("echo Creating VIP scores > CON")
  
  data_vip <- mixOmics::vip(plsda_results) 
  
  # Q: Wever column 1 or 2, seems that component 1 is more logical?? No, its the last column, depending on the amount of predI @Perry Moerland discussion
  data_vip <- as.matrix(data_vip[,ncol(data_vip)]) 
  colnames(data_vip) <- "VIP_score"
  data_vip <- data_vip %>% 
    as.data.frame() %>%
    tibble::rownames_to_column(var = "name") %>% 
    dplyr::as_tibble()
  
  # Multiple comparison
  print("calculating Row.oneway.ANOVA (all groups) or t-test (group comparisons) and creating Excel file")
  shell("echo calculating Row.oneway.ANOVA (all groups) or t-test (group comparisons) and creating Excel file > CON")
  
  if(Statistics_level == "Main"){
    print("calculating Row.oneway.ANOVA...")
    shell("echo calculating Row.oneway.ANOVA > CON")
    
    # As discussed in the metabolomics meeting, ANOVA and t-test are both calculated on log2 transformed data, as to give better representation.
    ANOVA <- HybridMTest::row.oneway.anova(log2(df_tibble_unimputated_data[, 2:ncol( df_tibble_unimputated_data)]), classNames_for_vip_Excel) %>%    
      dplyr::mutate(p_value =pval) %>%
      dplyr::mutate(name=df_tibble_unimputated_data$name) %>%
      dplyr::select(c(name,p_value))
    
    # Merge the dataframe with intensity values with the VIP scores
    df_tibble_unimputated_data <- left_join(df_tibble_unimputated_data,ANOVA,by="name")
      
  } else if (Statistics_level == "Group"){
    
    ### DEVELOPMENT 19-8-2021
    print("calculating t-test and fold change (imputated data) ...")
    shell("echo calculating t-test and fold change (imputated data) ... > CON")

    # fold-change group: treat / group: control
    # Wever: 13-9-2021: added na.rm=TRUE, ignore NA values
    # Wever: 14-6-2022: FC must be calculated from imputated data! 
    # v6.4 Fold_change calculation should depend on the groups_comparisons table, as sometimes reverse group comparison is requested
    
    ##### v6.4 ########
    # implement the group_comparison variable, as this is could be manually changed to create positive or negative log2 FC values, depending on the defect and control vs patient groups.
    
    #df_tibble_imputated_data$Fold_change<- (rowMeans(df_tibble_imputated_data[,grep(x=colnames(df_tibble_imputated_data),pattern = paste(levels(classNames_for_vip_Excel)[2]),ignore.case = TRUE)],na.rm = TRUE)) / (rowMeans(df_tibble_imputated_data[,grep(x=colnames(df_tibble_imputated_data),pattern = paste(levels(classNames_for_vip_Excel)[1]),ignore.case = TRUE)],na.rm = TRUE))
    df_tibble_imputated_data$Fold_change <- (rowMeans(df_tibble_imputated_data[,grep(x=colnames(df_tibble_imputated_data),pattern = paste(groups_comparisons$Treatment),ignore.case = TRUE)],na.rm = TRUE)) / (rowMeans(df_tibble_imputated_data[,grep(x=colnames(df_tibble_imputated_data),pattern = paste(groups_comparisons$Control),ignore.case = TRUE)],na.rm = TRUE))
    
    df_tibble_imputated_data$Log2_fold_change <- log2(df_tibble_imputated_data$Fold_change)
    
    # Now transfer FC columns to unimputated data! IMPORTNT THAT THEY MATCH! CHECK FOR SEC COMBILISTS STATS!
    if(identical(df_tibble_imputated_data$name,df_tibble_unimputated_data$name)){
      df_tibble_unimputated_data$Fold_change <-df_tibble_imputated_data$Fold_change
      df_tibble_unimputated_data$Log2_fold_change <- df_tibble_imputated_data$Log2_fold_change
    } else{
      print("Seems lipid species names from imputated and unimputated dataframes dont match!, transffering FC column from imputated dataframe to unimputated dataframe using name matching")
      shell("echo Seems lipid species names from imputated and unimputated dataframes dont match!, transffering FC column from imputated dataframe to unimputated dataframe using name matching > CON")
      
      df_tibble_unimputated_data <- df_tibble_unimputated_data %>% 
        dplyr::mutate(Fold_change=df_tibble_imputated_data$Fold_change[df_tibble_imputated_data$name ==df_tibble_unimputated_data$name ]) %>%
        dplyr::mutate(Log2_fold_change=log2(Fold_change))
      
    }
    
    # calculate p-value, if that is not possible, insert NA value, in the volcano plots they should be substituted with O values, so they are still visible.
    # Discuss with JB if for the t-test var.equal is TRUE or FALSE, @JB var.equal is FALSE
    # DOCUMENTATION: a logical variable indicating whether to treat the two variances as being equal. If TRUE then the pooled variance is used to estimate the variance otherwise the Welch (or Satterthwaite) approximation to the degrees of freedom is used.
    # As discussed in the metabolomics meeting, ANOVA and t-test are both calculated on log2 transformed data, as to give better representation.

    df_tibble_unimputated_data$p_value <- NA

    for (p in 1:nrow(df_tibble_unimputated_data)) { 
      tt <- tryCatch(t.test(x = log2(df_tibble_unimputated_data[p,grep(x=colnames(df_tibble_unimputated_data),pattern = paste(levels(classNames_for_vip_Excel)[1]),ignore.case = TRUE)]) , log2(df_tibble_unimputated_data[p,grep(x=colnames(df_tibble_unimputated_data),pattern = paste(levels(classNames_for_vip_Excel)[2]),ignore.case = TRUE)]), var.equal = FALSE), error = function(e) e)
      if(inherits(tt, "error")){next} else {df_tibble_unimputated_data$p_value[p] <- tt$p.value}
      } #end tryCatch

    # calculate adjusted p-values using different methods
    #df_tibble_vip_Excel <- as.vector(df_tibble_unimputated_data$pval)
    df_tibble_unimputated_data$HOLM <- p.adjust(df_tibble_unimputated_data$p_value, method = "holm", n = length(df_tibble_unimputated_data$p_value)) #calculated the adjusted p-values using HOLM method
    df_tibble_unimputated_data$BONFERRONI <- p.adjust(df_tibble_unimputated_data$p_value, method = "bonferroni", n = length(df_tibble_unimputated_data$p_value))  #calculated the adjusted p-values using BONFERONNI method
    df_tibble_unimputated_data$FDR <- p.adjust(df_tibble_unimputated_data$p_value, method = "fdr", n = length(df_tibble_unimputated_data$p_value))  #calculated the adjusted p-values using FDR method
    
    }# end elseif statistic_level == Groups

  # Q: WEVER: CHECK THIS! 14-10-2021
  df_tibble_unimputated_data <- left_join(df_tibble_unimputated_data,data_vip,by = "name") 
  
    # IF no P-value could be calculated because of NA's in one or both groups, they still could be interesting lipid species (e.g. WT vs KO)
  save_Excel_Groups_no_p_value <- df_tibble_unimputated_data[is.na(df_tibble_unimputated_data$p_value),]

  # Problems creating new Excel file: No such file or directory at C:/Program Files/R/R-3.6.1/library/WriteXLS/Perl/WriteXLSX.pl line 93.
  # This is caused by large UNC paths in Windows! i.e. path length is too big!!
  
  if(nchar(paste(getwd(),paste(Statistics_level," Statistical Data.xlsx",sep = ""),sep = "/"))> 254){
    shell("echo The Windows UNC path length is greater than the Windows limit, important file Statistical Data.xlsx will not be saved! > CON")
    stop("The Windows UNC path length is greater than the Windows limit, important file Statistical Data.xlsx will not be saved! ")
  } else{
      # v6.4.12 AD replaced WriteXLS by openxlsx2
      # WriteXLS::WriteXLS(x = c("df_tibble_unimputated_data","save_Excel_Groups_no_p_value"),
      #  ExcelFileName = paste(foldername,"/",Statistics_level," Statistical Data.xlsx",sep = ""), #CHANGE!
      #  SheetNames = c("Statistics","potential_interesting_species"),
      #  BoldHeaderRow = TRUE,
      #  FreezeRow = "1",
      #  FreezeCol = "1",
      #  AdjWidth = TRUE,
      #  AutoFilter = TRUE)
      write_excel_styled(
          x = list(df_tibble_unimputated_data, save_Excel_Groups_no_p_value),
          file = file.path(foldername, paste0(Statistics_level, " Statistical Data.xlsx")),
          sheet_names = c("Statistics", "potential_interesting_species")
      )

    }

  # Now that we have finished all the statistics, now we can also show the interesting species, which we cannot compute P-values from because one group is NA for some lipid species
  # For visualisation purposes I imputate 0 for NA values, purely to distinguish the groups!
  # The boxplot function doesnt work here, because it will transform the intensity values to Log10, and Log10(0) = Inf, or you need another if statement or parameter for the function
  
  interesting_lipid_species <- df_tibble_unimputated_data %>%
    dplyr::select("name","p_value", which(grepl(pattern = paste(levels(classNames_for_vip_Excel),sep = "", collapse = "|"),x = colnames(.)))) %>%
    tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(name,p_value)) %>%
    #tidyr::gather(Samples,Intensity,-c(name,p_value)) %>%
    dplyr::filter(is.na(p_value)) %>%
    mutate(Intensity = ifelse(is.na(Intensity), 0, Intensity)) %>%
    mutate(Group = sapply(.$Samples, function(x){
      group <- levels(classNames_for_vip_Excel)[sapply(levels(classNames_for_vip_Excel),grepl,x)]}))
  
  calculate_plotsize <- set_plotsize(df = interesting_lipid_species$name,
                                     groups = classNames_for_vip_Excel)
  
  plotsize <-unlist(calculate_plotsize[1])
  plotsize_long <- unlist(calculate_plotsize[2])
  sz <- unlist(calculate_plotsize[3])
  
  # interesting_lipid_species variable could be empty if fold changes could be calculated for all lipid species, therefor if statement
  if(nrow(interesting_lipid_species)){
    #pdf(file = "Possible Phenotype effect lipid species.pdf",useDingbats = FALSE, width = length(unique(interesting_lipid_species$name)) / 5, height = length(unique(interesting_lipid_species$name)) / 5)
    
    p1 <-ggplot(data = interesting_lipid_species, aes(x=Group, y=Intensity, fill =Group)) + 
      stat_summary(fun.data = "mean_sdl", fun.args = list(mult=1), position=position_dodge(width = 0.75), aes(group = Group), geom = "pointrange", color = "grey") +
      geom_boxplot(outlier.color = "red", outlier.size=sz, alpha = 0.5) +
      geom_point(shape = 1,size=sz, position=position_dodge(width = 0.75), aes(group = Group)) +
      labs(x="lipids species",y="Intensity") + theme(axis.text.x = element_text(angle = 45, hjust = 1)) + facet_wrap( ~ interesting_lipid_species[["name"]], scales="free_y",labeller = label_value)
    #print(p1 + labs(x="lipids species",y="log10 Intensity") + theme(axis.text.x = element_text(angle = 45, hjust = 1)))
    #dev.off()
    ggplot2::ggsave(filename = paste(foldername,"/Possible Phenotype effect lipid species.pdf",sep = ""),height= plotsize,width= plotsize,limitsize = FALSE)
  } else {
    print("Variable interesting_lipid_species is empty, no interesting lpid species to plot...")
    shell("echo Variable interesting_lipid_species is empty, no interesting lpid species to plot... > CON")

  }
  
  # Variable needs to be in memory otherwise Latex cannot find it.
  return(df_tibble_unimputated_data) 
  
}

#### END FUNCTION ######

#Function: data_volcano
#Goal: Function that creates volcano plots in group comparison statistic
#Arguments: df_volcano (dataframe containing significance and labels columns for coloring), colour_parameter (selected df column for coloring), pdf_name (text string with pdf name), text_label_df (filtered df for text labelling), legend_position, plot_width, plot_height
#Improvements:

data_volcano <- function(df_volcano, colour_parameter, pdf_name, text_label_df,legend_position = "right", plot_width=11.7, plot_height=8.3){
  #pdf(file = pdf_name,useDingbats = FALSE, width = plot_width, height = plot_height)                                                            
  ggplot(data =df_volcano,aes(x=Log2_fold_change,y=-log10(p_value))) + 
    geom_point(aes(colour=colour_parameter)) +
    # geom_point(aes(colour=cut(-log10(p_value),c(-Inf,-1,1,Inf))))+
    scale_color_manual(values =c("dimgrey", "darkgreen", "darkorange","darkred"))+ 
    geom_hline(yintercept = c(-log10(0.05),2,3), col="black", linetype="dashed",size=0.5) + 
    theme_bw()+
    geom_vline(xintercept = c(-1,1), col="black", linetype="dashed", size =0.5) + 
    labs(title="Volcano plot") + 
    xlab("Foldd change (log2)") +
    ylab("p-value (-log10)") +
    theme(plot.title = element_text(hjust = 0.5), legend.position = legend_position,panel.border = element_rect(color = "black",fill = NA,size = 1))+
    geom_text_repel(data= text_label_df,
                    aes(label=name),
                    box.padding = 1)
  ggplot2::ggsave(filename =pdf_name, width = plot_width, height = plot_height,limitsize = FALSE )
  #ev.off()
}
  
#Function: data_volcano2
#Goal: Improved Function that creates volcano plots in group comparison statistics
#Arguments: df_volcano (dataframe containing significance and labels columns for colouring), colour_parameter (df column name for coloring), pdf_name (text string with pdf name), text_label_df (filtered df for text labelling), data_subset_colour (df subset for different coloring), colour_selections (set colors), min_text_label_level (minimum text label threshold), legend_position, plot_width, plot_height
#Improvements:

data_volcano2 <- function(df_volcano, colour_parameter, pdf_name, text_label_df,text_label_parameter,legend_position = "right", plot_width=11.7, plot_height=8.3,data_subset_colour, colour_selections=c("dimgrey", "darkgreen", "darkorange","darkred"),min_text_label_level=2){
      
  #pdf(file = pdf_name,useDingbats = FALSE, width = plot_width, height = plot_height)                                                            
  plot_Q <- ggplot(data =df_volcano,aes(x=Log2_fold_change,y=-log10(p_value))) + 
    geom_point(size=2, color="grey") +
    geom_point(data=data_subset_colour,aes(x=Log2_fold_change, y=-log10(p_value), color=!! sym(colour_parameter))) +
      
    scale_color_manual(values =colour_selections) + 
    geom_hline(yintercept = c(-log10(0.05),2,3), col="black", linetype="dashed",size=0.5) + 
    theme_bw()+
    geom_vline(xintercept = c(-1,1), col="black", linetype="dashed", size =0.5) + 
    labs(title="Volcano plot") + 
    xlab("Fold change (log2)") +
    ylab("p-value (-log10)") +
    theme(plot.title = element_text(hjust = 0.5), legend.position = legend_position, panel.border = element_rect(color = "black",fill = NA,size = 1))
    
  # Volcano colored by class doen't need textboxes, seems redundant, and will become chaotic 
    if(text_label_parameter !="class"){
      
      # Volcano's can become a bit messy if there are a lot of significant values, so if there are (p_value <0.05) > 100 than select top 100 candidates
      if(dim(text_label_df)[1]>100){
        text_label_df <- text_label_df %>% 
          dplyr::arrange(p_value) %>%
          dplyr::slice_head(n = 100)
        
        plot_Q +geom_text_repel(data= text_label_df,
            aes(label=!! sym(text_label_parameter)),
            force=0.3,
            show.legend = F,
            #point.padding= 0.2,
            segment.colour = "black",
            #direction="x",
            size=2,
            #nudge_y=10,
            ylim = c(min_text_label_level,max(-log10(df_volcano$p_value)))
            )
      } else{
        plot_Q +geom_text_repel(data= text_label_df,
              aes(label=!! sym(text_label_parameter)),
              force=0.3,
              show.legend = F,
              #point.padding= 0.2,
              segment.colour = "black",
              #direction="x",
              size=2,
              #nudge_y=10,
              ylim = c(min_text_label_level,max(-log10(df_volcano$p_value)))
              )
      }

    }  
    ggplot2::ggsave(filename = pdf_name,width = plot_width, height = plot_height, limitsize = FALSE)
 #dev.off()
}



# function: generate_lipid_landscape
# Goal: Function to create lipid landscapes that show the distirbution of Log2 fold change values per lipid class
# Arguments: df_lipid_landscape (data frame with Log2 FC values; facet_wrap_on (logical value if you want to plot in separate plots)
# Improvements:

generate_lipid_landscape <- function(df_lipid_landscape,facet_wrap_on=TRUE, plot_width= 20,plot_height = 12,filename){
    
  # filter the dataset as geom_density_ridges_gradient does not show lipid classes with 2 or less values
  df_lipid_landscape <- df_lipid_landscape %>%
      dplyr::select(c(name,class,Log2_fold_change)) %>%
      group_by(class) %>% # Wever, isnt there a summary dplyr function missing?
      filter(n() >2)
    
  p <- ggplot(df_lipid_landscape, aes(x = Log2_fold_change, y = class, fill = ..x..)) +
    ggridges::geom_density_ridges_gradient(scale = 1, 
                                 rel_min_height = 0, 
                                 jittered_points=T, 
                                 point_alpha=0.3) +
    scale_fill_viridis(name = "Log2 fold change", option = "C") +
    labs(title = 'Lipid Landscape',subtitle = "Lipid classes with 2 or less subspecies are not shown")+
    theme_bw() +
    theme(
      legend.position="right",
      panel.spacing = unit(0.1, "lines"),
      strip.text.x = element_text(size = 8)) +
    ylab("Lipid class") +
    xlab("Log2 fold change")
  
  if(facet_wrap_on){
    #pdf(file = filename,useDingbats = FALSE, width = plot_width, height = plot_height)  
    #print(p+facet_wrap(~class,scales="free_y"))
    #dev.off()
    p+facet_wrap(~class,scales="free_y")
    ggplot2::ggsave(filename = filename,width = plot_width,height = plot_height,limitsize = FALSE)
    
  } else{
    # pdf(file = filename,useDingbats = FALSE, width = plot_width, height = plot_height)  
    # print(p)
    # dev.off()
    p
    ggplot2::ggsave(filename = filename,width = plot_width,height = plot_height,limitsize = FALSE)
    
  }
}

# function: generate_corplot
# Goal: Function to create correlation plot of the lipid species with the highest 100 VIP scores
# Arguments: data_excel_groups (data frame with VIP scores and P-values from non-imputated data), classNames_group_comparison (variable with group info), folder_group_all (directory to save results), imputated_data_matrix (matrix form of imputated data, used for RF earlier) 
# Improvements:

generate_corplot <- function(data_excel_groups,classNames_group_comparison,folder_group_all,imputated_data_matrix){
  # Q: Why you sort on vip_score and not on p_value? Because lower p_values should show correlation?
  
  # Get the lipid species names with the top 100 VIP scores
  top_VIP_score_species_corplot <- data_excel_groups %>%
    slice_max(order_by = VIP_score,n=100) %>%
    dplyr::select(name)
  
  # Get the 100 columns from the imputated data matrix
  data_corplot <- imputated_data_matrix[,which(colnames(imputated_data_matrix) %in% top_VIP_score_species_corplot$name)]
  
  # data_corplot <- data_excel_groups %>%
  #   slice_max(order_by = VIP_score,n=100) %>%
  #   dplyr::select(c(name,which(grepl(paste(classNames_group_comparison, collapse="|"), colnames(.))))) %>%
  #   t() %>% 
  #   as.matrix() %>% 
  #   `colnames<-`(.[1,]) %>% # set rownames with the species name from the first row
  #   .[-1,] # delete first row, as it is not needed
  
  #####
  cordata <-  Hmisc::rcorr(data_corplot,type = "pearson")
  
  #NOTE: Might be handy for visualization purposes, or generate report
  
  #cordata <- cor(corr_matrixt, use = "na.or.complete")  # old situation
  
  # flattenCorrMatrix <- function(cormat, pmat) {
  #   ut <- upper.tri(cormat)
  #   data.frame(
  #     row = rownames(cormat)[row(cormat)[ut]],
  #     column = rownames(cormat)[col(cormat)[ut]],
  #     cor  =(cormat)[ut],
  #     p = pmat[ut]
  #     )
  #   }
  
  # cordata_table <- flattenCorrMatrix(cordata$r, cordata$P) # 4.7K rows (!)
  write_cor_data <- list(r_values = data.frame(cordata$r,check.names = FALSE), p_values = data.frame(cordata$P,check.names = FALSE))
  
  # v6.4.12 AD replaced WriteXLS by openxlsx2
  # WriteXLS::WriteXLS(x=write_cor_data,
  #  ExcelFileName = paste(folder_group_all,"/Cormatrix Data.xlsx",sep = ""), 
  #  SheetNames = names(write_cor_data),
  #  BoldHeaderRow = TRUE,
  #  FreezeRow = "1",
  #  FreezeCol = "1",
  #  AdjWidth = TRUE,
  #  row.names = TRUE,
  #  col.names = TRUE)
  write_excel_styled(
      x = write_cor_data,
      file = file.path(folder_group_all, "Cormatrix Data.xlsx"),
      row_names = TRUE
  )

  #col2 <- colorRampPalette(c("#67001F", "#B2182B", "#D6604D", "#F4A582",
  #                       "#FDDBC7", "#FFFFFF", "#D1E5F0", "#92C5DE",
  #                       "#4393C3", "#2166AC", "#053061")) # red to blue # NOTE: CHANGE THIS FOR HEATMAPS!!
  
 # blue to red
  col2 <- colorRampPalette(c("#053061","#2166AC","#4393C3","#92C5DE","#D1E5F0","#FFFFFF","#FDDBC7","#F4A582","#D6604D","#B2182B","#67001F"))
  
  ### NOTE: CHECK SHOWS THAT THE CORRELATIONS ARE REVERSED! CHECK COMPARISONS!!! HEATMAPS etc.
  pdf(file = paste(folder_group_all,"/Correlation matrix_AOE.pdf",sep=""),useDingbats = FALSE, width = 10, height = 10)
  corrplot::corrplot(cordata$r,
           title = "Correlation matrix",
           method = "color", 
           type = "lower", 
           order = "AOE",  #v5.2 changed back from alphabet to AEO (the angular order of the eigenvectors)
           addgrid.col = "black",
           col = col2(200), 
           tl.col = "black",
           mar=c(0,0,5,0),
           tl.cex = 0.35,
           diag=FALSE)
  dev.off()
}

### START FUNCTION FOR PARALLELIZATION

  #Function: group_comparisons_stats
  #Goal: Function needed for parallelizationm computes statistics for each group comparison
  #Arguments: comparison_number (comparison number from group_comparisons df), Statistics_dir (outputfolder), 
  #groups_comparisons (df containing different group comparisons), group_info  (classNames i.e factor variable with group information), 
  #df_matrix (matrix data frame with sample names as rows and lipid species as columns), Totals_dataframe ( dataframe containing totals, either extracted from the MS_data.xlsx (primary) or calculated (Equivalents))
  #Improvements:


group_comparisons_stats <- function(comparison_number,Statistics_dir, groups_comparisons,df, df_imputated, group_info, df_matrix_imputated, Totals_dataframe){
   #https://stackoverflow.com/questions/66386771/sys-whichmake-empty-although-rtools-is-in-path
  # path <- Sys.getenv("PATH")
  # #path_backup <- Sys.getenv("PATH")
  # 
  # path <- c("C:/Strawberry/perl/bin", path) 
  # #Remember to substitute the two paths with your actual paths.
  # path <- paste(path,collapse=";")
  # 
  # #Then run
  # Sys.setenv(PATH=path)
  # Sys.which("perl")
  
  foldername_groups <- paste(Statistics_dir, "/0",comparison_number," ", groups_comparisons$Control[comparison_number], " vs ", groups_comparisons$Treatment[comparison_number], sep="") #2020 changed to put folders on top of the foodchain
  dir.create(foldername_groups)
  setwd(foldername_groups)
  
  folder_group_all <- paste(foldername_groups, "/_All statistical plots and data", sep="") #2020 changed
  dir.create(folder_group_all)
  
  # Make new variable because you are going to reuse the complete group_info variable
  # Select only the group comparison data
  classNames_group_comparison <- as.character(group_info)
    
  classNames_group_comparison <- classNames_group_comparison[grep(x = classNames_group_comparison, pattern = paste(groups_comparisons$Control[comparison_number], "|",groups_comparisons$Treatment[comparison_number],sep=""),ignore.case = TRUE)] %>% 
    as.factor()

  # Now we know the groups that are NOT in this group comparison!
  # Q Wever, needs to be testen with more than >3 groups
  groups_to_discard <- levels(group_info)[-which(grepl(pattern = paste(levels(classNames_group_comparison),sep = "",collapse = "|"), x = levels(group_info)))]
  
  # select the columns which are needed for THIS group comparison statistics step
  # 14-6-2022 Also do this for the imputated data, for the FC calculations later
  # 22-8-2022 BUG_4 If there are only 2 groups there is no group to discard. 
  
  if(length(groups_to_discard)){
    group_comparison_IS_df <- df[,-which(grepl(pattern = paste(groups_to_discard,sep = "",collapse = "|"),x = colnames(df),ignore.case = TRUE))]
    group_comparison_IS_df_imputated <- df_imputated[,-which(grepl(pattern = paste(groups_to_discard,sep = "",collapse = "|"),x = colnames(df_imputated),ignore.case = TRUE))]
  } else {
    group_comparison_IS_df <- df
    group_comparison_IS_df_imputated <- df_imputated
  }
  
  # Create dataframe for boxplots, needs group column
  
  # BUG_14: Class_totals_normalized is a global variable??? But it seems that this is the primary combilist totals!
  # in the equivalents group comparisons report
  # Gave the function group_comparisons_stats a new variable Totals_dataframe, also because it is unclear where the Class_totals_normalized comes from???
  #Class_totals_normalized or Class_totals_normalized_Equivalents_boxplots_noBatch
  
  #Totals_dataframe, Class_totals_normalized
  groups_summed_data_boxplots <- Totals_dataframe %>% 
    dplyr::ungroup() %>% #v6.4.6 24-2-2023 # error in group comparisons Scenic Biotech dataset, added "adduct" and "column" columns
    dplyr::select(c(class,which(grepl(paste(classNames_group_comparison, collapse="|"),
                                      colnames(Totals_dataframe))))) %>%
    tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(class)) %>%
    dplyr::mutate(Group = sapply(.$Samples, function(x){
      group <- levels(classNames_group_comparison)[sapply(levels(classNames_group_comparison),grepl,x)]}))

  calculate_plotsize <- set_plotsize(df = groups_summed_data_boxplots$class,
                                     groups = classNames_group_comparison)
  
  plotsize <-unlist(calculate_plotsize[1])
  plotsize_long <- unlist(calculate_plotsize[2])
  sz <- unlist(calculate_plotsize[3])
  
  print(paste("Creating group comparison totals boxplots in ",paste(folder_group_all,sep = ""),sep = ""))
  shell(paste0("echo Creating group comparison totals boxplots in ",folder_group_all, " > CON"))


  generate_boxplots_pdf(df = groups_summed_data_boxplots,
              filename = paste(folder_group_all,"/Summary-boxplots-all.pdf",sep = ""),
              X_values = class, # v5.1.3 adjusted groups_summed_data_boxplots$class
              plotsize = plotsize,
              plotsize_long = plotsize/2,
              outlier_size = sz,
              Statistics_level = "NA")
  
  generate_boxplots_pdf(df = groups_summed_data_boxplots,
            filename = paste(folder_group_all,"/Summary-boxplots.pdf",sep = ""),
            X_values = "class",
            plotsize = plotsize,
            plotsize_long = plotsize,
            outlier_size = sz,
            facet_wrap = TRUE,
            Statistics_level = "NA")
  
  # Select only the samples from the current group comparison, REASONING: If there are group comparisons than there are main/MC/AllGroup stats as well.
  # Wever BUG: Main_df_matrix is NOT a function variable but GLOBAL?
  # Wever BUG: df_matrix from secondary combilist has non unique colnames, have to give names from measured column and polarity
  # Use imputated data frame to calculate PCA, PLSDA and RF.
  
  # 14-2-2022 Wever Q:  We have to check for empty species in both groups! But also discard them in the imputated data!
  
  search_empty_species_in_groups <- group_comparison_IS_df$name[which(apply(X = dplyr::select(group_comparison_IS_df,which(grepl(paste(classNames_group_comparison, collapse="|"), colnames(group_comparison_IS_df)))),1,function(x) all(is.na(x))))]
  
  # Get only the samples from the selected group comparisons
  group_matrix_imputated <- df_matrix_imputated[grep(x=rownames(df_matrix_imputated),pattern = paste(groups_comparisons$Control[comparison_number],"|", groups_comparisons$Treatment[comparison_number],sep = ""), ignore.case = TRUE),]
  
  # If there are lipid species found which are all NA in both groups, take them out of matrix with imputated values (PLSDA, PCA) and the regular dataframe without imputation BUT ALSO the imputated dataframe because of FC calculations later
  if(length(search_empty_species_in_groups) != 0){
    print(paste0("Empty species found in both groups, discarding lipid species: ",paste0(search_empty_species_in_groups,collapse=" | ")))
    shell(paste0("echo Empty species found in both groups, discarding lipid species: ",paste0(search_empty_species_in_groups,collapse=" + ")," > CON"))

    group_comparison_IS_df<- group_comparison_IS_df[!(group_comparison_IS_df$name %in% search_empty_species_in_groups),]
    group_matrix_imputated <- group_matrix_imputated[,!colnames(group_matrix_imputated) %in% search_empty_species_in_groups ]
    group_comparison_IS_df_imputated  <- group_comparison_IS_df_imputated[!(group_comparison_IS_df_imputated$name %in% search_empty_species_in_groups),]
    }
  
  
  # Conditional argument for statistics function, TO DO: make conditional! Use ratio?
  # BUGFIX 2-8-2022 D6-phytaan dataset, was wrong df to set crossvalI, should always have at least 4 samples
  #if (nrow(group_matrix_imputated) > 5) { crossvalI_input <- 5 } else { crossvalI_input <- 3}
  
  # Calculate PCA for group comparison, uses imputated data
  data_pca <- generate_pca_pdf(df_pca =group_matrix_imputated,
                   file_name_extension = " Group", #can be discarded?
                   #crossvalI_input =crossvalI_input,
                   group_info_pca =  classNames_group_comparison,
                   #tune_pca_ncomp = 3,
                   figure_col = cols_main,
                   figure_pch = 19, 
                   foldername = folder_group_all)
  
  #Calculate PLSDA for group comparison, uses imputated data
  data_plsda <- generate_plsda_pdf(df_plsda = group_matrix_imputated,
                                   group_info_plsda = classNames_group_comparison,
                                   file_name_extension = " Group",
                                   #crossvalI = crossvalI_input, 
                                   predI=2, #  If you change this number than also adjust the function: generate_vip_scores_Excel 
                                   Statistics_level=Statistics_level,
                                   figure_col =cols_main,
                                   figure_pch = 19,
                                   foldername =folder_group_all)
  
  # Calculate Random Forest statistics
  
  print(paste("Creating Random Forest output in ",foldername_groups,sep = ""))
  shell(paste0("echo Creating Random Forest output in ",foldername_groups," > CON"))
  
  #NOTE: RF cannot handle missing values, these should be omitted, for instance when having missing TIC's. The lipid species omitted should be mentioned in a file
  rf_output <- generate_rf_pdf(df_rf = group_matrix_imputated,
                                 group_info_rf =classNames_group_comparison,
                                 filename = folder_group_all,
                                 no_of_colors=50)
  
  # Create Statistics overview Excel file
  print(paste("Creating Excel statistics file in ",folder_group_all,sep = ""))
  shell(paste0("echo Creating Excel statistics file in ",folder_group_all," > CON"))
  
  ##### Wever 7-2-2022 UNDER CONSTRUCTION #################
  # Here the species which are NA in all samples within a group should be filtered, saved and plotted
  # IMPORTANT to check the merge with the data_plsda!!!
  # 14-6-2022 FC should be calculated from imputated data!
  
  ########## UNDER CONSTRUCTION 14-6-2022 #######################
  # FC from imputated data, and merge with P-values from NON-imputated data!
  
  # This should be saved
  data_excel_groups <- generate_vip_scores_Excel(plsda_results = data_plsda,
                                                  df_tibble_unimputated_data = group_comparison_IS_df, 
                                                  df_tibble_imputated_data = group_comparison_IS_df_imputated,
                                                  classNames_for_vip_Excel = classNames_group_comparison, 
                                                  Statistics_level = "Group",
                                                  foldername = folder_group_all,
                                                  groups_comparisons = groups_comparisons[comparison_number,]) #v6.4.1 adjusted

  
    # Lets erupt some vocanoes
  print(paste("Creating group comparison volcano plots in ",foldername_groups,sep = ""))
  shell(paste0("echo Creating group comparison volcano plots in ",foldername_groups," > CON"))

    # JB proposal to include the lipid species where the P-value could not be calculated but the fold-change could because of the imputated data, the P-value will be imputated by 1 (-log10(1) = 0), only for visualisation
  # NOTE: However these are interesting species and should be highlighted, if they are plotted on the x-axis they are not noticed!
  data_excel_groups_volcano <- data_excel_groups

  data_excel_groups_volcano$p_value[is.na(data_excel_groups_volcano$p_value) & !(is.nan(data_excel_groups_volcano$Log2_fold_change))] <- 1
  
  data_excel_groups_volcano <- data_excel_groups_volcano %>%
    mutate(labels = case_when(Log2_fold_change < -1 & -log10(p_value) < -log10(0.05) | Log2_fold_change > 1 & -log10(p_value) < -log10(0.05) ~ "orange",
                              Log2_fold_change < -1 & -log10(p_value) >= -log10(0.05)| Log2_fold_change > 1 & -log10(p_value) >= -log10(0.05) ~ "green",
                              Log2_fold_change >= -1 & -log10(p_value) >= -log10(0.05)| Log2_fold_change >= 1 & -log10(p_value) >= -log10(0.05) ~ "red",
                              TRUE ~ "black"
                              )) %>%
    mutate(Significance = case_when(Log2_fold_change > 0 & -log10(p_value) >2 ~ "Significantly increased",
                                Log2_fold_change < 0 & -log10(p_value) >2 ~"Significantly decreased",
                                TRUE ~ "Not significant"))
  
  # BUG_1: ALD set Yorrick, if there are no "Green" labels, or p-value <0.01 the volcano's cannot be made
  if(nrow(data_excel_groups_volcano[data_excel_groups_volcano$p_value < 0.01,]) != 0){
     
    #Bauke plot
    # randomcoloR::distinctColorPalette creates more distinctive colours (tip from Aldo). However, if too many classes then it still a bit unclear.
    data_volcano2(df_volcano = data_excel_groups_volcano,
                  colour_parameter ="class",
                  pdf_name =  paste(folder_group_all,"/Volcano plot 3.pdf",sep = ""),
                  text_label_df = data_excel_groups_volcano[data_excel_groups_volcano$p_value < 0.01,],
                  plot_width = 20,
                  plot_height = 10,
                  data_subset_colour = data_excel_groups_volcano[data_excel_groups_volcano$p_value < 0.01,] ,
                  colour_selections = randomcoloR::distinctColorPalette(length(unique(data_excel_groups_volcano$class[data_excel_groups_volcano$p_value < 0.01]))),
  
                  #colour_selections =  colorRampPalette(
                  #  brewer.pal(8, "Set1"))(length(unique(
                  #    data_excel_groups_volcano$class[data_excel_groups_volcano$p_value < 0.01]))),
                  text_label_parameter = "class"
                    )
  
    data_volcano2(df_volcano = data_excel_groups_volcano,
             colour_parameter = "Significance",
             pdf_name = paste(folder_group_all,"/Volcano plot 2.pdf",sep = ""),
             text_label_df =  data_excel_groups_volcano[data_excel_groups_volcano$p_value < 0.01,],
             legend_position = "right",
             plot_width = 20,
             plot_height = 10,
             data_subset_colour=data_excel_groups_volcano,
             text_label_parameter = "name"
             )
  
    data_volcano2(df_volcano = data_excel_groups_volcano,
             colour_parameter = "labels",
             pdf_name = paste(folder_group_all,"/Volcano plot 1.pdf",sep = ""),
             text_label_df = filter(data_excel_groups_volcano,labels == "green"),
             legend_position = "none",
             data_subset_colour=data_excel_groups_volcano,
             text_label_parameter = "name",
             min_text_label_level=-log10(0.05))
    
    } else{
      print(paste("No signficant lipid species found for group comparison:",filesstrings::after_last(string = foldername_groups,pattern = "/"),sep = "" ))
      shell(paste0("echo No signficant lipid species found for group comparison:",filesstrings::after_last(string = foldername_groups,pattern = "/")," > CON" ))
      
      }
  
 
  # creating Heatmaps
  # Heatmap containing 50 highest VIP-scores
  
  print(paste("Creating group comparison heatmaps in ",foldername_groups,sep = ""))
  shell(paste0("echo Creating group comparison heatmaps in ",foldername_groups," > CON"))
  
  # Heatmap containing 50 lowest p-values

  generate_heatmaps(dataframe = data_excel_groups,
                    group_info_heatmap = classNames_group_comparison, 
                    sorting_argument = "p_value",
                    heatmaptitle = "Heatmap sorted on top 50 lowest p-values" ,
                    outputfolder = folder_group_all
                    )
  
  # Heatmap containing 50 lowest FDR values
  # Q: The heatmaps: lowest p-values and lowest FDR should be similar, as FDR is based on the p-values
  
  generate_heatmaps(dataframe = data_excel_groups,
                group_info_heatmap = classNames_group_comparison, 
                sorting_argument = "FDR",
                heatmaptitle = "Heatmap sorted on top 50 lowest FDR score" ,
                outputfolder = folder_group_all
                )
  
  # Heatmap containing top Fold-change (FC >1) and p_value < 0.05

  # data_excel_groups_sorted <- data_excel_groups[data_excel_groups$p_value < 0.05 & 
  #                                                 data_excel_groups$p_value !=0 & 
  #                                                 abs(data_excel_groups$Log2_fold_change)>1 & 
  #                                                 !(is.na(data_excel_groups$Log2_fold_change)),] 
  
  # BUG FIX: 1-7-2025
  # v6.4.10 Originally P-values which are NA are also included in the resulting data frame after sorting. 
  # This means that you will get a dataframe with only NA values if there are no P-values <0.05 and Log2_FC >1.
  # FIx: !(is.na(data_excel_groups$p_value))
  
  data_excel_groups_sorted <- data_excel_groups[data_excel_groups$p_value < 0.05 & 
                                                  !(is.na(data_excel_groups$p_value)) &  
                                                  abs(data_excel_groups$Log2_fold_change)>1 & 
                                                  !(is.na(data_excel_groups$Log2_fold_change)),] 
  
    # 24-6-2022 BUG: equivalents stats group 3, 20P0099 Smoking mouse, dimensions smaller than 2x2
  if(nrow(data_excel_groups_sorted) >= 2 & ncol(data_excel_groups_sorted) >= 9){ #BUG: rhere should be at least 9  columns! (2 x 2 samples + 5 lipid info columns)
    generate_heatmaps(dataframe = data_excel_groups_sorted,
                group_info_heatmap = classNames_group_comparison, 
                sorting_argument = "p_value",
                heatmaptitle = "Heatmap sorted on p-value and FC",
                outputfolder = folder_group_all
                )
  }
  ##################
  
  generate_heatmaps(dataframe = data_excel_groups,
                    group_info_heatmap = classNames_group_comparison,
                    sorting_argument = "VIP_score",
                    heatmaptitle = "Heatmap sorted on top 50 highest VIP score",
                    outputfolder = folder_group_all
                    )
  
  # make Lila plots / lipid landscapes
  # NOTE: This assumes that there is only 1 adduct and column/mode combination in the primary combilist
  generate_lipid_landscape(df_lipid_landscape=data_excel_groups,
                           facet_wrap_on=TRUE,
                           plot_width=20,
                           plot_height=12,
                           filename=paste(folder_group_all,"/FC_distribution_lipid_classes.pdf",sep=""))
  
  generate_lipid_landscape(df_lipid_landscape=data_excel_groups,
                           facet_wrap_on=FALSE,
                           plot_width=10,
                           plot_height=20,
                           filename=paste(folder_group_all,"/FC_distribution_lipid_classes2.pdf",sep=""))
  
  # Correlation matrix, watch out for R STUDIO CRASH
  
  # rcorr (Hmisc) Computes a matrix of Pearson's r or Spearman's rho rank correlation coefficients for all possible pairs of columns of a matrix. Missing values are deleted in pairs rather than deleting all rows of x having any missing variables. Ranks are computed using efficient algorithms (see reference 2), using midranks for ties.
  
  # Need at least >4 observations
  # Error in Hmisc::rcorr(data_corplot) : must have >4 observations
  
  if(length(classNames_group_comparison) >4){
    generate_corplot(data_excel_groups = data_excel_groups,
                     classNames_group_comparison=classNames_group_comparison,
                     folder_group_all = folder_group_all,
                     imputated_data_matrix = group_matrix_imputated)
  }

  
  # DEBUGGING WORKSPACE
  #save.image(file = paste(folder_group_all,"/Group_comparisons_statistics.RData",sep = ""))
  save(foldername_groups,data_excel_groups,file = paste(foldername_groups,"/latex_data.RData",sep = "") )
  
  # IMPORTANT NOTE: Latex files will be created after species stats because of parallelization problems (i.e. allocation of global variables in function)
  

  ############### CALCULATING SPECIES STATS ######################
  
  # Species: Boxplots_all, Boxplots, Carbon_length_vs_double_bonds, Heatmap, RF, Volcano plot 2
  # We have all the dataframes need to perform species specific statistics
  # Maybe filtering is necessary, when a group has NA values per species?
  
  # NOTE: 21-6-2022 
  
  for(species in unique(data_excel_groups$class)){
    
    print(paste("performing statistics for species",species))
    shell(paste0("echo performing statistics for species ",species," > CON"))
    
    folder_groups_species <- paste(foldername_groups,"/",species," species",sep = "")
    
    dir.create(folder_groups_species)
    
    data_excel_groups_species <- data_excel_groups %>% 
      dplyr::filter(class==species)
    
#########v5.3.1 CODE UNDER CONSTRUCTION ###################    
    # Find samples with only NA values for all peakkgroups and delete that sample

    # First subset the data, by only selecting samples, than check per column if all values are NA, and return the index for the group info (classnames) variable
    #search_empty_samples <- which(apply(X = dplyr::select(data_excel_groups_species,which(grepl(paste(classNames_group_comparison, collapse="|"), colnames(data_excel_groups_species)))),2,function(x) all(is.na(x))))
    

    #search_empty_samples <- which(apply(X = data_excel_groups_species,2,function(x) all(is.na(x))))
    
    #NOTE:  this index corresponds to sample number, NOT the index from the original df data_excel_groups_species!!!!!
    search_empty_samples <- which(apply(X = dplyr::select(data_excel_groups_species,which(grepl(paste(classNames_group_comparison, collapse="|"), colnames(data_excel_groups_species)))),2,function(x) all(is.na(x))))

    # If an index is found, thus no intenstiies found for all subspecies in that sample, adjust the group info variable
    if(length(search_empty_samples)){
      print(paste("Sample found where all species (",species,") are NA values, discarding sample(s): ", paste0(names(search_empty_samples),collapse = " | "),sep=""))
      shell(paste0("echo Sample found where all species (",species,") are NA values, discarding sample(s): ",  paste0(names(search_empty_samples),collapse = " + ")," > CON"))
      
      classNames_group_comparison_species <- classNames_group_comparison %>% 
        as.character()
      
      # NOTE: will this work with multiple missing samples?
      classNames_group_comparison_species <- classNames_group_comparison_species[-search_empty_samples] %>%
        as.factor()
      
      # NOTE: There is a different index for the dataset itself because it contains other columns with info!!!, Use the classNames_group_comparison because classNames_group_comparison_species is already adjusted and you would miss the column index which needs to be discarded.
      data_excel_groups_species <- data_excel_groups_species[,- which(apply(X = data_excel_groups_species,2,function(x) all(is.na(x))))]
      
    } else {
      classNames_group_comparison_species <- classNames_group_comparison
    }
    
#########v5.3.1 CODE UNDER CONSTRUCTION ###################   
    
    # this variable is used for RF calculations in a later step, is imputated data!
    groups_matrix_species <- group_matrix_imputated[which(rownames(group_matrix_imputated) %in% colnames(data_excel_groups_species)) , which(colnames(group_matrix_imputated) %in% data_excel_groups_species$name)]
    
    #######  Creating Boxplots ####### 
    
    # Creating boxplots
    # v5.3.4. introduce pivot_wider because gather is not supported anymore

    data_excel_groups_species_boxplots <- data_excel_groups_species %>%   
      dplyr::select(name,which(grepl(paste(classNames_group_comparison_species, collapse="|"), colnames(.)))) %>%
      #tidyr::gather(Samples,Intensity,-c(name)) %>%
      tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(name)) %>%
      mutate(Group = sapply(.$Samples, function(x){
        group <- levels(classNames_group_comparison_species)[sapply(levels(classNames_group_comparison_species),grepl,x)]})) #NOTE: nice solution! implement in df manipulation functions in previous steps

    calculate_plotsize <- set_plotsize(df = data_excel_groups_species_boxplots$name,
                                   groups = classNames_group_comparison_species)

    plotsize <-unlist(calculate_plotsize[1])
    plotsize_long <- unlist(calculate_plotsize[2])
    sz <- unlist(calculate_plotsize[3])
    
    # v6.4.7 there is only one lipid species per lipid class, the "Boxplot all.pdf" and "Boxplots.pdf" will be similar and therefor redundant.
    if(length(unique(data_excel_groups_species_boxplots$name)) > 1){
      generate_boxplots_pdf(df = data_excel_groups_species_boxplots,
                  filename = paste(folder_groups_species,"/Boxplots all.pdf",sep = ""),
                  X_values = name,  # v5.1.3 to plot KO vs WT effect! PRESS53 Brain dataset test data_excel_groups_species_boxplots$name
                  plotsize = plotsize,
                  plotsize_long = plotsize_long, # v6.4.6 plotsize_long = plotsize/2, in v6.4.7 changed to plotsize_long
                  outlier_size = sz,
                  Statistics_level = "Group_classes")
    }
    
    generate_boxplots_pdf(df = data_excel_groups_species_boxplots,
              filename = paste(folder_groups_species,"/Boxplots.pdf",sep = ""),
              X_values = Group, # v5.1.3 to plot KO vs WT effect! PRESS53 Brain dataset test
              plotsize = plotsize,
              plotsize_long = plotsize,
              outlier_size = sz,
              facet_wrap = TRUE,
              Statistics_level = "Group_classes")
    
    # Creating heatmap
    # Crash, need a minimum amount of lipid species, debateble, what is the bare minimum
    #21-7-2022 v5.3.3 D6-phytanate test set, crash, PC1xD6 species only one sample left, need to adjust conditional, you want at least two sample for each class in your heatmap, and its also a necessity for your RF, but thats imputated data, so that should work.
    # Note: Also need at least 2 values per row (lipid species) otherwise the "scaling" in the heatmap (Z-score calculation) will fail.
    
    if(length(data_excel_groups_species$name) >= 2 & length(levels(classNames_group_comparison_species)) > 1 ){
      check_species_row_min_amount_of_values <- data_excel_groups_species %>%
        dplyr::select(which(grepl(paste(classNames_group_comparison_species, collapse="|"), colnames(.))))
      
      
      if(all(apply(check_species_row_min_amount_of_values, 1, function(x) sum(!(is.na(x))) > 1))){
        
        # unimputated data used for heatmap
        generate_heatmaps(dataframe = data_excel_groups_species,
                          group_info_heatmap = classNames_group_comparison_species,
                          sorting_argument = "name",
                          heatmaptitle = "Heatmap"  ,
                          outputfolder = folder_groups_species,
                          slice_n = 400 # v6.4.6 BUG_13, default n_slice=50, it will cut lipid species!
            )
        }

    
      # Creating RF Variable Importance plot
      # BUG: 13-9-2021 NA's because of empty sample, check beforehand!
      rf_output_species <- generate_rf_pdf(df_rf = groups_matrix_species,
                                   group_info_rf =classNames_group_comparison_species,
                                   filename = folder_groups_species,
                                   no_of_colors=50)
    }
    
    
    ####### Conditional on request Fred, only make plots when subspecies >10 (n samples> 10 per group) ###############
    if(length(data_excel_groups_species$name) > 10){

        # df used for volcano and CL vs DB plots
        # This hasnt been tested with exotic species but seems to be correct for (L)Px(O+P-xx:x) species, and GD(txx:x) etc.
        # gsub(".*?([0-9]+).*", "\\1", "1-acyl LPC(18:1)")
      
        data_volcano_species <- data_excel_groups_volcano %>% 
          dplyr::filter(class==species) %>%
          mutate(carbon_length=as.numeric(gsub(".*?([0-9]+).*", "\\1", filesstrings::after_first(string = name,pattern = "\\(")))) %>%
          mutate(double_bonds=as.numeric(filesstrings::before_first(pattern = "\\)",
                                                          string = filesstrings::after_first(string = name,pattern = "\\:"))))
        
        # JB proposal to include the lipid species where theP-value could not be calculated but the fold-change could, the P-value will be imputated by 1 (-log10(1) = 0), only for visualisation
        data_volcano_species_imputated_P_values <- data_volcano_species
        data_volcano_species_imputated_P_values$p_value[is.na(data_volcano_species_imputated_P_values$p_value) & !(is.nan(data_volcano_species_imputated_P_values$Log2_fold_change))] <- 1
        
        # Make volcano
        data_volcano2(df_volcano = data_volcano_species_imputated_P_values,
             colour_parameter = "Significance",
             pdf_name = paste(folder_groups_species,"/Volcano plot 2.pdf",sep = ""),
             text_label_df =  filter(data_volcano_species_imputated_P_values, p_value < 0.01),
             legend_position = "right",
             plot_width = 20,
             plot_height = 10,
             text_label_parameter = "name",
             data_subset_colour = data_volcano_species_imputated_P_values)


        # make CL vs DB plot, but imputated p-values 
        #pdf(file =paste(folder_groups_species,"/Carbon_length_vs_double_bonds.pdf", sep=""),useDingbats = FALSE, width = 20, height = 12)
        ggplot(data_volcano_species, aes(x=carbon_length, y=double_bonds, color=Log2_fold_change)) +
          geom_point(aes(size = -log10(p_value))) + 
             scale_color_gradientn(colours =  colorRampPalette(c("steelblue4","steelblue","steelblue3","lightgray", "orange2", "orange3","orange4")) (7),
                                na.value = "lightgray", 
                                limits = c(min(-5), max(5)))+
          scale_x_continuous(breaks=seq(0,100,1)) +
          scale_y_continuous(breaks=seq(0,100,1)) +
          labs(x="Carbon chain length",y="Double bonds") +
          theme_bw()+
          ggtitle(paste(filesstrings::after_last(foldername_groups, pattern = "//"),species,"species",sep = " "))
        ggplot2::ggsave(filename=paste(folder_groups_species,"/Carbon_length_vs_double_bonds.pdf", sep=""),width = 20,height=12,limitsize = FALSE)
        
        
        # Make yorrick plots, 
        ggplot(data_volcano_species, aes(x = carbon_length, Log2_fold_change)) +
          geom_hline(color = "black", yintercept = 0, lty = 2) +
          geom_point(size=2, color="black")+
          geom_smooth(aes(color=..y..),alpha = 0.2,size=1.5,method = "loess",formula = y~x) +
          scale_colour_gradient2(low = "blue", mid = "yellow" , high = "red", midpoint=median(data_volcano_species$Log2_fold_change),name="Log2 Fold Change") +
          labs(x = "Total chain length", y = "log2 Fold Change",title = paste(species," :Relation between total chain length and Log2 Fold Change",sep = "")) +
          scale_x_continuous(breaks=seq(min(data_volcano_species$carbon_length), max(data_volcano_species$carbon_length), 1)) +
          theme_bw()+
          geom_label_repel(aes(label=double_bonds),label.size = 0.05,direction = "y",force_pull = 1, nudge_x = -0.5)
        ggplot2::ggsave(filename=paste(folder_groups_species,"/Carbon_length_vs_Log2FC.pdf", sep=""),width = 20,height=12,limitsize = FALSE)
      
        
      } #end conditional: amount of lipid species
    
    }
  } # end group_comparisons_stats function

#Function: change_equivalents_combilist_names
#Goal: Function to alter class and name column in Equivalents combilist to create unique lipid species when multiple mode column combination are present for a single lipid class.
#Arguments: df (data frame in tibble format)
#Improvements:


change_equivalents_combilist_names <- function(df){
  # Make distinction between different measurements per class
  df$class <- with(df, ifelse(grepl(column,pattern = "NP") ,paste(class," [NP",sep=""),paste(class," [RP",sep=""))) #if statement func
  df$class <- with(df, ifelse(grepl(adduct,pattern = "\\+") ,paste(class,"+]",sep=""),paste(class,"-]",sep="")))
  
  df$name <- with(df, ifelse(grepl(column,pattern = "NP") ,paste(name," [NP",sep=""),paste(name," [RP",sep=""))) #if statement func
  df$name <- with(df, ifelse(grepl(adduct,pattern = "\\+") ,paste(name,"+]",sep=""),paste(name,"-]",sep="")))

  
  return(df)
}

#Function: sample_names_check
#Goal: Function to combine sample names and group info variable. This has to be done for alle MS_data.xlsx sheets for consistency reasons and mapping! Special characters are removed, however, these should be caught by samplechecker App, prefferably 
# If df contains label column, the label will be added to the lipid class name, to create an unique lipid class
#Arguments: df (Excel sheet from MS_data.xlsx
#Improvements:

sample_names_check <- function(dataframe_from_Excel){
  colnames(dataframe_from_Excel) <- str_replace_all(colnames(dataframe_from_Excel)," |-|\\.|\\,|\\*","_")
  
  # Create group info variable, only once, and we assume that every Excel sheets has the same order of samples and correct sample names!, will be checked in the if statement below

  dataframe_from_Excel_classnames <- dataframe_from_Excel[1,] %>% 
    unlist() %>% 
    stringi::stri_omit_empty(na_empty = TRUE) %>% 
    str_replace_all(pattern = " |-|\\.|\\,|\\*","_") %>%
    str_replace_all(pattern = "\\#","_Number_") %>%
    str_replace_all(pattern = "\\+","_plus_") %>%
    as.factor()

  # Way back, Fred wanted sample names and group info variable combined
  colnames(dataframe_from_Excel)[min(which(!is.na(dataframe_from_Excel[1,]))):dim(dataframe_from_Excel)[2]] <- paste(colnames(dataframe_from_Excel)[min(which(!is.na(dataframe_from_Excel[1,]))):dim(dataframe_from_Excel)[2]],as.character(dataframe_from_Excel_classnames),sep = "_") 
  
  # delete first row, group info, as this is not required anymore
  dataframe_from_Excel <- dataframe_from_Excel[2:nrow(dataframe_from_Excel),] 
  
  # make all the intensities numeric
  
  dataframe_from_Excel[which(grepl(paste(dataframe_from_Excel_classnames, collapse="|"), colnames(dataframe_from_Excel)))] <-  sapply(dataframe_from_Excel[which(grepl(paste(dataframe_from_Excel_classnames, collapse="|"), colnames(dataframe_from_Excel)))],as.numeric)

   # Save group info 
  if(!(file.exists("Primary_list_normalized_classnames.rds"))){
    saveRDS(dataframe_from_Excel_classnames,file="Primary_list_normalized_classnames.rds")
    print("Group info variable saved in: Primary_list_normalized_classnames.rds")
    shell("echo Group info variable saved in: Primary_list_normalized_classnames.rds > CON")
    
  } else{
     dataframe_from_Excel_classnames_check <- readRDS("Primary_list_normalized_classnames.rds")
     
     if(identical(dataframe_from_Excel_classnames,dataframe_from_Excel_classnames_check)){
       print("Group info variable sequence is equal to the one saved in group info rds object: Primary_list_normalized_classnames.rds")
       shell("echo Group info variable sequence is equal to the one saved in group info rds object: Primary_list_normalized_classnames.rds > CON")
       
     } else{
       shell("echo There seems to be an inconsistency in group info order, please compare Excel sheets in the MS_data.xlsx file > CON")
       stop("There seems to be an inconsistency in group info order, please compare Excel sheets in the MS_data.xlsx file")
     }
    } 
  
  # If there are labels in the dataset than we have to make new lipid species classes!
  if("label" %in% colnames(dataframe_from_Excel)){
    dataframe_from_Excel$name[!(is.na(dataframe_from_Excel$label))] <- paste(dataframe_from_Excel$name[!(is.na(dataframe_from_Excel$label))] , dataframe_from_Excel$label[!(is.na(dataframe_from_Excel$label))]) 
    dataframe_from_Excel$class[!(is.na(dataframe_from_Excel$label))] <- paste(dataframe_from_Excel$class[!(is.na(dataframe_from_Excel$label))] , dataframe_from_Excel$label[!(is.na(dataframe_from_Excel$label))])
  }
  
  return(dataframe_from_Excel)
}

# v6.4.12 AD replaced WriteXLS by openxlsx2 -> write_excel_styled()

#' Write Styled Excel File Using openxlsx2
#'
#' Writes one or more data frames to an Excel file with basic formatting,
#' similar to WriteXLS(): bold header row (openxlsx2 default),
#' frozen top-left cell, auto filters, and auto-adjusted column widths.
#'
#' Compatible with openxlsx2 >= 1.20.
#'
#' @param x A data frame or a list of data frames to write.
#' @param file Output .xlsx file name.
#' @param sheet_names Optional vector of sheet names (must match length of `x` if provided).
#' @param row_names Logical. If TRUE, include row names as the first column. Default is FALSE.
#'
#' @return Invisibly returns the openxlsx2 workbook object.
#' @export
#' @examples
#' \dontrun{
#' write_excel_styled(iris, "iris.xlsx")
#' write_excel_styled(list(Stats = mtcars, Data = iris), "report.xlsx")
#' }
write_excel_styled <- function(x, file, sheet_names = NULL, row_names = FALSE) {
  stopifnot(requireNamespace("openxlsx2"))
  
  # Normalize input
  if (is.data.frame(x)) {
    xlist <- list(Sheet1 = x)
  } else if (is.list(x) && all(vapply(x, is.data.frame, logical(1)))) {
    xlist <- x
    if (is.null(names(xlist))) names(xlist) <- paste0("Sheet", seq_along(xlist))
  } else {
    stop("`x` must be a data frame or a list of data frames.")
  }
  
  # Validate/assign sheet names
  if (!is.null(sheet_names)) {
    if (length(sheet_names) != length(xlist)) stop("`sheet_names` must match number of data frames.")
    if (any(is.na(sheet_names) | sheet_names == "")) stop("All sheet names must be non-empty strings and not NA.")
    names(xlist) <- sheet_names
  } else {
    if (is.null(names(xlist)) || any(is.na(names(xlist)) | names(xlist) == "")) {
      names(xlist) <- paste0("Sheet", seq_along(xlist))
    }
  }
  
  # Helper: factors to character. NA values are kept: assigning "" to them
  # would turn every numeric column into text (also when it has no NA);
  # wb_add_data(na.strings = NULL) leaves them as empty cells
  factors_to_character <- function(df) {
    df[] <- lapply(df, function(col) {
      if (is.factor(col)) col <- as.character(col)
      col
    })
    as.data.frame(df, stringsAsFactors = FALSE)
  }
  
  wb <- openxlsx2::wb_workbook()
  
  for (sheet in names(xlist)) {
    if (!nzchar(sheet)) stop("Sheet name cannot be empty.")
    df <- xlist[[sheet]]
    if (row_names) df <- tibble::rownames_to_column(as.data.frame(df), var = "RowNames")
    df <- factors_to_character(as.data.frame(df, stringsAsFactors = FALSE))
    
    # Add worksheet — must reassign workbook in openxlsx2 >= 1.20
    wb <- openxlsx2::wb_add_worksheet(wb, sheet)
    
    # Add data to worksheet
    wb <- openxlsx2::wb_add_data(wb, sheet = sheet, x = df, with_filter = TRUE, header = TRUE,
                                 na.strings = NULL)
    
    # Freeze top-left cell
    wb <- openxlsx2::wb_freeze_pane(wb, sheet = sheet, firstActiveRow = 2, firstActiveCol = 2)
    
    # Auto column widths
    if (ncol(df) > 0) {
      wb <- openxlsx2::wb_set_col_widths(wb, sheet = sheet, cols = 1:ncol(df), widths = "auto")
    }
  }
  
  openxlsx2::wb_save(wb, file = file)
  invisible(wb)
}


## ----Load_packages_variables-------------------------------------------------------------------------------------------------------

#v5.3.2. Create log file with all print statements

# Start time
start_time <- proc.time()

shell("echo Loading packages... > CON")

# Install packages
if("devtools"%in% rownames(installed.packages()) & "pacman" %in%  rownames(installed.packages())){
  library(devtools)
}else{
  install.packages("devtools", dependencies = TRUE)
  install.packages("pacman", dependencies = TRUE)
  library(devtools)
}

# NOTE: When performing stat parallelization, packages need to be specified again! 
# DONT LOOK PACKAGES BECAUSE OF MASKING BUT ONLY LOAD ESSENTIAL PACKAGES
# pacman::p_load(gplots,ggplot2,ggrepel,ropls,data.table,calibrate,corrplot,Hmisc,randomForest,
#                WriteXLS,mixOmics,grid,gridBase,rgl,HybridMTest,reshape2,dplyr,RColorBrewer,xtable,ROCR,filesstrings,foreach,doParallel, viridis,stringi)

# v6.3.0 Added version control packages, suitable for R 4.2.1
# v6.4.12 AD replaced WriteXLS by openxlsx2

# Do installation outside statistics pipeline 21-20-2025
#pacman::p_install_version(c("gplots","ggplot2","ggrepel","ropls","data.table","calibrate","corrplot","Hmisc","randomForest",
#                "openxlsx2","mixOmics","grid","gridBase","rgl","HybridMTest","reshape2","dplyr","RColorBrewer","xtable","ROCR","filesstrings","foreach","doParallel", "viridis","stringi"),
#                c("3.1.3","3.3.6","0.9.1","1.28.2","1.14.2","1.7.7","0.92","4.7-0","4.7-1.1","6.4.0","6.20.0","4.2.1","0.4-7","0.109.6","1.40.0","1.4.4","1.0.9","1.1-3","1.8-4","1.0-11","3.2.2","1.5.2","1.0.17","0.6.2","1.7.8"))

pacman::p_load(char = c("gplots","ggplot2","ggrepel","ropls","data.table","calibrate","corrplot","Hmisc","randomForest",
                "openxlsx2","mixOmics","grid","gridBase","rgl","HybridMTest","reshape2","dplyr","RColorBrewer","xtable",
                "ROCR","filesstrings","foreach","doParallel", "viridis","stringi","ggridges"),install = FALSE,update = FALSE)

# Make start directories
#project_dir <- dirname(rstudioapi::getActiveDocumentContext()$path )
#project_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
if(exists("pth")) {
  project_dir <- pth$statistics$data
} else if (rstudioapi::isAvailable()) {
  project_dir <- dirname(rstudioapi::getActiveDocumentContext()$path)
  # this prevents error messages in rstudio when source("Current_version_v6_4_9.R") is used instead of source button
  # Current_version_v6_4_9.R must be in the working directory
  if(project_dir == "") { 
    project_dir <- getwd()
  }
}else{
  project_dir <- getwd()
}

print(paste("The initial dataset directory: ", project_dir,sep="" ))
shell(paste0("echo The initial dataset directory: ", project_dir," > CON"))

if(exists("pth")) {
  Statistics_dir <<- paste0(pth$statistics$results,"/")
} else {
  Statistics_dir <<- paste(project_dir, "/Statistics/", sep="")
  dir.create(Statistics_dir)
}

#### SET GLOBAL VARIABLES ####
# This has to be a new folder for Latex files on Biolab directory
input_stats_dir <<- "G:/divg/GMZ Tandem ms biochemie/_BioLab/Shiny/BETA_version_statistics_LATEX/"

#QC_archive_folder <<- "G:/divg/GMZ Tandem ms biochemie/Lipidomics/_Statistics_Archive/"

if(!(exists(paste(Statistics_dir,"/Workspaces/",sep = "")))){
  dir.create(paste(Statistics_dir,"/Workspaces/",sep = ""))
}

# Global variable for date stamp: BUGFIX:BUG_2,  D6_phytaan testset, 18-8-2022

date_stamp_workspaces <<- Sys.Date()

# 2020 v2: create the project R workspace directory, where R objects will be stored, 
if(!(exists(paste(Statistics_dir,"/Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep = "")))){
  dir.create(paste(paste(Statistics_dir,"/Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep = "")))
}


# Set project name
if(exists("pth")) {
  analysisName <<- pth$projectname
} else {
  analysisName <<- gsub(pattern = "_",replacement = "-",x = strsplit(project_dir, "/")[[1]][length(strsplit(project_dir, "/")[[1]])])
}
# Set global Colour schemes
# col2 <<- colorRampPalette(c("#67001F", "#B2182B", "#D6604D", "#F4A582",
#                          "#FDDBC7", "#FFFFFF", "#D1E5F0", "#92C5DE",
#                          "#4393C3", "#2166AC", "#053061"))

col2 <<- colorRampPalette(c("#053061","#2166AC","#4393C3","#92C5DE",
                            "#D1E5F0","#FFFFFF","#FDDBC7",
                            "#F4A582","#D6604D","#B2182B","#67001F"))

cols_main <<- c("navy","darkred",  "gold", "darkgreen", "purple",  "blue", "slateblue3", "rosybrown", "firebrick4","black", "red3", 
                               "springgreen3",  "sienna2","tomato1", "pink", "orange", "brown", 
                               "grey", "cyan", "burlywood", "azure","cadetblue1","chartreuse3","darkgoldenrod","darkorchid2",
                               "greenyellow","honeydew3","hotpink3","indianred2","lightgoldenrodyellow","magenta",
                               "mediumaquamarine","springgreen","steelblue3","yellow1","skyblue2","salmon4","olivedrab",
                               "maroon2","lightseagreen","green3" )
#sink(type="message")



## ----Import_data-------------------------------------------------------------------------------------------------------------------
# Read all the necessary data sheets from the MS_data.tsv file
setwd(project_dir)

shell("echo Importing MS_data.xls file > CON")
# Search for Ms_data.tsv file, only one hit allowed!
MS_data_file_path <- list.files(pattern = "^[^~$]*(MS_data)(.*?)(.xlsx)")

if(length(MS_data_file_path) > 1){
  print("There are more then 1 MS_data.xlsx files in the root directory, or the MS_data.tsv file is open in another program")
  shell("echo There are more then 1 MS_data.xlsx files in the root directory, or the MS_data.tsv file is open in another program > CON")
  
  stop()
} else{
  print(paste("MS_data.xlsx file found:",MS_data_file_path))
  shell(paste0("echo MS_data.xlsx file found: ",MS_data_file_path," > CON"))
  
}

# Copy MS_data.xlsx file to the Statistics folder as it is also send to the customer
shell("echo copying MS_data.xls file to root directory > CON")
file.copy(from = MS_data_file_path,to = Statistics_dir)

# Read almost all the Excel sheets from the MS_data.xlsx file
#The variable Lipid_classes is used for the Mainreport! 

# v5.3.4 if the group info variable "Primary_list_normalized_classnames.rds" already exists, the statistics have been done before. There might haven been manual alterations in the classnames, like new group assignments, therefore its better to delete it and generate it again, as it will be evaluated in every Excel sheet in the MS_data.xlsx file

if(file.exists("Primary_list_normalized_classnames.rds")){
  print("Group info variable saved in: Primary_list_normalized_classnames.rds")
  shell("echo Group info variable saved in: Primary_list_normalized_classnames.rds > CON")
  
  file.remove("Primary_list_normalized_classnames.rds")
}

Internal_standards <- readxl::read_excel(path = MS_data_file_path,sheet = "Internal standards",col_names = TRUE)

# Delete the "/r" and "/n" lines
Internal_standards$`Normalized species` <- gsub("[\r\n]{1,2}", " ", Internal_standards$`Normalized species` )

Primary_list_normalized <- readxl::read_excel(path = MS_data_file_path,sheet = "Primary list (normalized)",col_names = TRUE) %>% 
  sample_names_check() %>% 
  dplyr::mutate(ExcelSheet ="Primary_list_normalized")

#The variable Lipid_classes is used for the Mainreport! 

Lipid_classes <<- readxl::read_excel(path = MS_data_file_path,sheet = "Classes",col_names = TRUE)

# The sample_names_check() creates a "name" column when there is labelled species present, this is unnecessary for later processing
Class_totals_normalized <- readxl::read_excel(path =MS_data_file_path,sheet = "Class totals (normalized)",col_names = TRUE) %>% 
  sample_names_check() %>% 
  { if("label" %in% colnames(.)) dplyr::select(.,-c(name)) else . }

#{if(sorting_argument == "VIP_score") dplyr::arrange(.,desc(!! sym(sorting_argument))) else .} 

Equivalents_list_normalized <- readxl::read_excel(path = MS_data_file_path,sheet = "Equivalents (normalized)",col_names = TRUE) %>% 
  sample_names_check() %>% 
  dplyr::mutate(ExcelSheet ="Equivalents_list_normalized")

Primary_list_raw <- readxl::read_excel(path = MS_data_file_path,sheet = "Primary list (raw)",col_names = TRUE) %>% 
  sample_names_check() %>%
  dplyr::mutate(ExcelSheet ="Primary_list_raw")

# v5.3.5 new format MS_data.xlsx, RT and m/z columns where added but are not needed for stats
if("RT" %in% colnames(Primary_list_raw) | "m/z" %in% colnames(Primary_list_raw)){
  Primary_list_raw <- Primary_list_raw %>%
    dplyr::select(-c("RT","m/z"))
}

# Currently unused in stats 
# Class_totals_raw <- readxl::read_excel(path = MS_data_file_path,sheet = "Class totals (raw)",col_names = TRUE) %>% 
#   sample_names_check()

Equivalents_list_raw <- readxl::read_excel(path =MS_data_file_path,sheet = "Equivalents (raw)",col_names = TRUE) %>% 
  sample_names_check() %>% 
  dplyr::mutate(ExcelSheet ="Equivalents_list_raw")

# v5.3.5 new format MS_data.xlsx, RT and m/z columns where added but are not needed for stats
if("RT" %in% colnames(Equivalents_list_raw) | "m/z" %in% colnames(Equivalents_list_raw)){
  Equivalents_list_raw <- Equivalents_list_raw %>% 
    dplyr::select(-c("RT","m/z"))
}

Primary_list_normalized_classnames <- readRDS("Primary_list_normalized_classnames.rds")

# Primary combilist has no adduct column, so cannot rowbind, match with raw intensities Excelsheet
#Primary list (raw) still has IS samples and the Primary list (normalized) doesn't therefore adjust, otherwise, matching not possible
Primary_list_raw_min_IS <-  Primary_list_raw[ -grep(pattern = "(IS)",x = Primary_list_raw$name),]

#v5.3.4 Evaluate  the length of the UNC path in Windows, otherwise in the Secondary stats the path names will be too long! 
# NOTE: One sample groups will still be evaluated here. Pool and Batch samples will be discarded

ordered_group_info <- levels(Primary_list_normalized_classnames)[order(nchar(levels(Primary_list_normalized_classnames)),decreasing = T)]
ordered_group_info <- ordered_group_info[-grep(pattern = "Batch|Pool",x = ordered_group_info,ignore.case = T)]

if(nchar(paste(getwd(),"/Statistics/Equivalents/xx",ordered_group_info[1], " vs ",ordered_group_info[1],"/_All statistical plots and data/Heatmap sorted on top 50 highest VIP score.pdf",sep = "" ))> 254){
  shell(paste("echo WARNING: UNC PATHS TOO LONG FOR CERTAIN FILES i.e.",getwd(),"/Statistics/Equivalents/xx",ordered_group_info[1], " vs ",ordered_group_info[1],"/_All statistical plots and data/Heatmap sorted on top 50 highest VIP score.pdf > CON",sep = "" ))

  stop(paste("WARNING: UNC PATHS TOO LONG FOR CERTAIN FILES i.e.",getwd(),"/Statistics/Equivalents/xx",ordered_group_info[1], " vs ",ordered_group_info[1],"/_All statistical plots and data/Heatmap sorted on top 50 highest VIP score.pdf",sep = "" ))
} else{
  print("UNC PATH seem to be smaller than 256 characters")
  shell("echo UNC PATH seem to be smaller than 256 characters > CON")

}


Primary_list_normalized <- Primary_list_normalized %>%
  dplyr::mutate(adduct= Primary_list_raw_min_IS$adduct[Primary_list_raw_min_IS$name == Primary_list_normalized$name],.after=name) %>% 
  #dplyr::relocate(adduct,.after = name) %>%
  dplyr::mutate(column= Primary_list_raw_min_IS$column[Primary_list_raw_min_IS$name == Primary_list_normalized$name],.after=class) %>%
  #dplyr::relocate(column,.after = class) %>%
  dplyr::mutate(IS= Primary_list_raw_min_IS$IS[Primary_list_raw_min_IS$name == Primary_list_normalized$name],.after=column) %>% 
  #dplyr::relocate(IS,.after = column) %>%
  dplyr::select(-c(chem_formula))
  

#Safety
if(identical(Primary_list_raw_min_IS$adduct, Primary_list_normalized$adduct) &
   identical(Primary_list_raw_min_IS$IS, Primary_list_normalized$IS) &
   identical(Primary_list_raw_min_IS$column, Primary_list_normalized$column)
   ){
  shell("echo Adduct,IS and column column are added to primary_list_normalized variable, and identical to Primary_list_raw_min_IS columns > CON")
  print("Adduct,IS and column column are added to primary_list_normalized variable, and identical to Primary_list_raw_min_IS columns ")
} else{
  shell("echo Primary list normalized is incompatible with primary list raw intensities, please revise! > CON")
  stop("Primary list normalized is incompatible with primary list raw intensities, please revise!")
}

# combine primary and Equivalents raw intensity lists
raw_intensities_combined_list <- rbind(Primary_list_raw,Equivalents_list_raw)

# Take 1% quantile from the whole dataset, so everything included, implement JB method

# take only the sample columns, also Batch/Pool, and merge all the data into one vector and sort them on value
cutoff_value_1_quantile <- sort(as.vector(t(dplyr::select(raw_intensities_combined_list,which(grepl(paste(Primary_list_normalized_classnames, collapse="|"), colnames(raw_intensities_combined_list)))))),decreasing = FALSE)

# Future proof, missing samples might be implemented as 0 in the future
cutoff_value_1_quantile <- cutoff_value_1_quantile[cutoff_value_1_quantile!=0]

# Get the index of the 1% percentile of the data and round it to a complete number, for comparison purposes later
cutoff_value_1_quantile <- cutoff_value_1_quantile[ceiling(length(cutoff_value_1_quantile)/100)]


# BUG: v6.4.8: Data is noramlized on lipid count instead of protein. Therefore the cutoff value is very small, if you round with 0 decimals, it becomes 0

# cutoff_value_1_quantile <- round(cutoff_value_1_quantile,0) # PRESS BRAIN: 23930




## ----Quality_control---------------------------------------------------------------------------------------------------------------

shell("echo Executing QC calculations... > CON")
##Quality control on QC_sample data

# NOTE: folder location might change
QC_archive_folder <<- Statistics_dir

# Search for Batch and Pool sample names
Batch <- grep('Batch', colnames(Primary_list_normalized), value=TRUE, ignore.case = TRUE)
Pool <- grep('Pool', colnames(Primary_list_normalized), value=TRUE, ignore.case = TRUE)

# Only calculate statistics when there are more than 2 Batch and/or Pool samples (e.g. average, SD, CV). 
# This if statement is also suitable if there are no Batch or Pool samples present in the dataset

if(identical(x = Batch,y = Pool)){
  print("There are sample names containing the words Batch and Pool in the same name! Creating only Batch report")
  shell("echo There are sample names containing the words Batch and Pool in the same name! Creating only Batch report >CON")
  
  # Only make QC Batch report if there are more than 2 samples present
  if (length(Batch)>2){
      #Create Batch folder
    make_quality_report(QC_sample = "Batch",
                        QC_sample_index=Batch,
                        quality_df=Primary_list_normalized,
                        myfoldername=Statistics_dir)
    
  } else {
    print("There are no, or less than 3, Batch samples detected")
    shell("echo There are no, or less than 3, Batch samples detected > CON")
    
    }
} else{
  
  # Evaluate amount of Pool samples
  if(length(Pool)>2){
    make_quality_report(QC_sample = "Pool",
                        QC_sample_index=Pool,
                        quality_df = Primary_list_normalized,
                        myfoldername = Statistics_dir)
  } else {
    print("There are no, or less than 3, Pool samples detected")
    shell("echo There are no, or less than 3, Pool samples detected > CON")
    
  }
  
  # Evaluate amount of Batch samples
  if (length(Batch)>2){
    make_quality_report(QC_sample = "Batch",
                        QC_sample_index=Batch,
                        quality_df=Primary_list_normalized,
                        myfoldername=Statistics_dir)
  } else {
    print("There are no, or less than 3, Batch samples detected")
    shell("echo There are no, or less than 3, Batch samples detected > CON")
    
    }
}

# Save workspace for debugging
#save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Quality_control.RData",sep = ""))



## ----Main_statistics preprocessing-------------------------------------------------------------------------------------------------

### Main statistics ####
# create directories and set workdir, and create general use variables
shell("echo Executing Main Statistics preprocessing... > CON")

setwd(Statistics_dir) 
dir.create(paste(getwd(),"/Statistics_allgroups",sep = ""))             # function argument
main_folder_name <- paste(getwd(),"/Statistics_allgroups/_Data",sep="")         # function argument
dir.create(main_folder_name)

setwd(main_folder_name)
print(main_folder_name)

# create directory to save violin boxplots for pathway implementation
#dir.create("Pathway_plots")
Statistics_level <- "Main"


############################################################################################

# Check for single sample groups, although this should officially not be allowed and mentioned in the project file or flagged in the Sample_checker App
check_single_sample_groups <- Primary_list_normalized_classnames %>% 
  as.character() %>%
  dplyr::as_tibble() %>% 
  dplyr::mutate(Groups=value) %>%
  dplyr::select(-c(value)) %>% 
  dplyr::group_by(Groups) %>%
  dplyr::summarize(samplesize=n()) %>%
  dplyr::filter(samplesize==1)


#######  Creating Summed Totals csv ####### 
# Batch and Pool samples are included as well as single sample groups because totals can be still interesting, although statistically irrelevant, and CV and SV Batch/Pool values for QC purposes

# 5-5-2022 Q: The ExcelSheet Class totals (normalized) contains all lipid classes which are annotated but have different confident scores? It seems that it contains all primary list lipid species

# primary_normalized_list_class_identifier <- unique(paste(Primary_list_raw$class,Primary_list_raw$column,Primary_list_raw$adduct,sep = " "))
# Class_totals_normalized$class_identifier <- paste(Class_totals_normalized$class,Class_totals_normalized$column,Class_totals_normalized$adduct,sep = " ")
# 
# Class_totals_normalized_primary <- Class_totals_normalized[Class_totals_normalized$class_identifier %in% primary_normalized_list_class_identifier,] %>%
#   dplyr::select(-c(class_identifier))
  

calculate_summed_data_CV(df_summed_data =Class_totals_normalized,
                         classNames_summed_data = Primary_list_normalized_classnames,
                         check_single_sample_totals = check_single_sample_groups$Groups,
                         output_folder = main_folder_name)

#######  Creating totals Boxplots ####### 

main_comparison_summed_data_boxplots <- Class_totals_normalized %>% 
  dplyr::select(c(class,which(grepl(paste(Primary_list_normalized_classnames, collapse="|"), colnames(Class_totals_normalized))))) %>%
  tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols = -c(class)) %>% 
  dplyr::mutate(Group = sapply(.$Samples, function(x){
    group <- levels(Primary_list_normalized_classnames)[sapply(levels(Primary_list_normalized_classnames),grepl,x)]}))

calculate_plotsize <- set_plotsize(df = main_comparison_summed_data_boxplots$class,groups = Primary_list_normalized_classnames)
plotsize <-unlist(calculate_plotsize[1])
plotsize_long <- unlist(calculate_plotsize[2])
sz <- unlist(calculate_plotsize[3])

# delete Batch and Pool samples from the df and generate boxplots again. We do not want Pool samples in the mainreport!
# 2-5-2022 Can we use remove Batch Pool function here?
main_comparison_summed_data_boxplots_noBatch <- main_comparison_summed_data_boxplots[grep(main_comparison_summed_data_boxplots$Group, pattern = 'Batch|Pool|_IS_|Quality_Control',ignore.case = TRUE,invert=TRUE),]
  
generate_boxplots_pdf(df = main_comparison_summed_data_boxplots_noBatch,
            filename = paste(main_folder_name,"/Summary-boxplots-all-noBatch.pdf",sep = ""),
            X_values = class, # v5.1.3 adjusted  main_comparison_summed_data_boxplots_noBatch$class
            plotsize = plotsize,
            plotsize_long = plotsize/2,
            outlier_size = sz,
            Statistics_level = "NA")

generate_boxplots_pdf(df = main_comparison_summed_data_boxplots_noBatch,
          filename = paste(main_folder_name,"/Summary-boxplots-noBatch.pdf",sep = ""),
          X_values = "class",
          plotsize = plotsize,
          plotsize_long = plotsize,
          outlier_size = sz,
          facet_wrap = TRUE,
          Statistics_level = "NA")


if(!(identical(check_single_sample_groups$Groups,character(0)))){
  print(paste("A single sample group has been detected:",check_single_sample_groups$Groups," ,it will be discarded as group of 1 samples are not allowed in this version of the statistics pipeline"))
  shell(paste("echo A single sample group has been detected:",paste0(check_single_sample_groups$Groups,collapse = " + ")," ,it will be discarded as group of 1 samples are not allowed in this version of the statistics pipeline > CON"))
  
  Primary_list_normalized_checked_min_single_sample_group <- Primary_list_normalized %>%
     dplyr::select(-which(grepl(paste(check_single_sample_groups$Groups, collapse="|"), colnames(Primary_list_normalized)))) #delete groups with n=1  BUG FIX: indexing was not correct in v3.4
  
  # Also adjust Equivalents list (normalized) as they have the same samples and it needs to be joined with the primary list at the imputation stage
  Equivalents_list_normalized_checked_min_single_sample_group <- Equivalents_list_normalized %>%
     dplyr::select(-which(grepl(paste(check_single_sample_groups$Groups, collapse="|"), colnames(Equivalents_list_normalized)))) #delete groups with n=1  BUG FIX: indexing was not correct in v3.4
  
  raw_intensities_combined_list_checked_min_single_sample_group <- raw_intensities_combined_list %>%
     dplyr::select(-which(grepl(paste(check_single_sample_groups$Groups, collapse="|"), colnames(raw_intensities_combined_list))))
  
  # adjust classnames when one sample group is 
  Primary_list_normalized_classnames_checked_min_single_sample_group <- as.character(Primary_list_normalized_classnames)
  Primary_list_normalized_classnames_checked_min_single_sample_group <- Primary_list_normalized_classnames_checked_min_single_sample_group[-which(grepl(paste(check_single_sample_groups$Groups, collapse="|"),Primary_list_normalized_classnames_checked_min_single_sample_group))] %>%
    as.factor()
} else{
  print("No single samples groups where detected")
  shell("echo No single samples groups where detected > CON")
  
  Primary_list_normalized_checked_min_single_sample_group <- Primary_list_normalized
  Equivalents_list_normalized_checked_min_single_sample_group <- Equivalents_list_normalized
  raw_intensities_combined_list_checked_min_single_sample_group <- raw_intensities_combined_list
  Primary_list_normalized_classnames_checked_min_single_sample_group <- Primary_list_normalized_classnames
  
}

# remove samples containing the name Batch, Pool, _IS_ or Quality_Control from, group info variable, anddataframes
# Filter out species which only contain NA values. Ths is done here beause that means that there are only peak intensities in the QC samples and you maybe still want to know the intensity and CV levels from these species.

Primary_list_normalized_checked_min_Batch <- remove_batch_pool(df = Primary_list_normalized_checked_min_single_sample_group,
                                                               classnames = Primary_list_normalized_classnames_checked_min_single_sample_group)[[1]]  #data frame

# Adjust Equivalents (normalized) list, by discarding Batch, Pool, _IS_ or Quality_Control samples from the datatframe
Equivalents_normalized_checked_min_Batch <- remove_batch_pool(df = Equivalents_list_normalized_checked_min_single_sample_group,
                                                               classnames = Primary_list_normalized_classnames_checked_min_single_sample_group)[[1]]

# Filter out Batch/Pool/Qualtiy_COntrol samples because they are non informative, and don't need to be imputated

raw_intensities_combined_list_min_Batch <-  remove_batch_pool(df = raw_intensities_combined_list_checked_min_single_sample_group,
                                                                classnames = Primary_list_normalized_classnames_checked_min_single_sample_group)[[1]] 

Primary_list_normalized_classnames_checked_min_Batch <- remove_batch_pool(df = Primary_list_normalized_checked_min_single_sample_group,
                                                                          classnames = Primary_list_normalized_classnames_checked_min_single_sample_group)[[2]]    #group names variable

########################## IMPUTATION WITH 1% quantile ############################## 

##########################################################################################################################################################
##### ##########################################################################TESTING###################################################################
#backup_raw_intensities_testing <-raw_intensities_combined_list_min_Batch
#raw_intensities_combined_list_min_Batch$`2_BL_2_wt_CO_Group_01_WT_CO`[raw_intensities_combined_list_min_Batch$column=="NP"] <- NA
# raw_intensities_combined_list_min_Batch <- backup_raw_intensities_testing
##########################################################################################################################################################
##########################################################################################################################################################
                     
# search empty TIC, will find also empty Samples, which is a better search utility
search_empty_TIC <- raw_intensities_combined_list_min_Batch %>% 
  tidyr::pivot_longer(names_to = "samples",values_to = "intensity" ,cols =which(grepl(paste(Primary_list_normalized_classnames_checked_min_Batch, collapse="|"), colnames(raw_intensities_combined_list_min_Batch)))) %>%
  dplyr::mutate(mode=ifelse(grepl('\\[M+\\-',adduct), "negative", "positive")) %>%
  dplyr::group_by(samples,column,mode) %>%
  dplyr::summarise(total=sum(intensity,na.rm = TRUE)) %>%
  dplyr::filter(total==0)

#v4.6.2 BUG_8: updated regular expression pattern, the plus sign is seen as a regular expression function but not as a character plus sign.! 

if(nrow(search_empty_TIC) !=0){
  print("Empty TIC(s) found, imputating 0 values in combined primary and Equivalents raw intensity data frame (df= raw_intensities_combined_list_min_Batch)")
  shell("echo Empty TIC(s) found, imputating 0 values in combined primary and Equivalents raw intensity data frame (df= raw_intensities_combined_list_min_Batch) > CON")
  for(empty_TIC_number in 1:dim(search_empty_TIC)[1]){
    if(search_empty_TIC$mode[empty_TIC_number] == "negative"){
      raw_intensities_combined_list_min_Batch[which(grepl(pattern =search_empty_TIC$column[empty_TIC_number],x = raw_intensities_combined_list_min_Batch$column) & grepl(pattern = '\\[M+\\-',x = raw_intensities_combined_list_min_Batch$adduct)), grep(pattern =search_empty_TIC$samples[empty_TIC_number],x = colnames(raw_intensities_combined_list_min_Batch))] <- 0
    }else{
      raw_intensities_combined_list_min_Batch[which(grepl(pattern =search_empty_TIC$column[empty_TIC_number],x = raw_intensities_combined_list_min_Batch$column) & grepl(pattern = '\\[M+\\+',x = raw_intensities_combined_list_min_Batch$adduct)), grep(pattern =search_empty_TIC$samples[empty_TIC_number],x = colnames(raw_intensities_combined_list_min_Batch))] <- 0
    }
  }
}

# NOT ONLY IMPUTATE NA VALUES BUT ALSO THE VALUES LOWER THEN 1% QUANTILE!

# Imputated all the values equal or less then the 1% quantile of all intensities in the dataset, but ignore intensities that are 0 because they are empty TICS
raw_intensities_combined_list_min_Batch_imputated <- raw_intensities_combined_list_min_Batch %>% 
  mutate_if(is.numeric, ~(if_else(. <= cutoff_value_1_quantile & .>0 | is.na(.), cutoff_value_1_quantile, .)))


# Search for empty species (BRAIN PRESS DATASET: Cer(d35:2), 1-acyl LPE(24:3))
### IMPORTANT FOR DISCUSSION. DELETE LIPID SPECIES WHICH ARE ALL LOWER THAN 1% QUANTILE VALUES IN ALL SAMPLES
samplecolumns <- grep(paste(Primary_list_normalized_classnames_checked_min_Batch, collapse="|"), colnames(raw_intensities_combined_list_min_Batch_imputated))
IS_list <- raw_intensities_combined_list_min_Batch_imputated[grep(x = raw_intensities_combined_list_min_Batch_imputated$name,pattern = "(IS)"),]

# IMPORTANT: now it's time to merge the primary and Equivalents(normalized) lists
normalized_lists_checked_min_Batch <- rbind(Primary_list_normalized_checked_min_Batch,Equivalents_normalized_checked_min_Batch)

# Search for species which have all values lower than 1% Quantile levels and discard them, as variance will be 0, and non informative statistics will be done
# This means that these species should also be discarded from the combined normalized lists!

search_empty_species_imputation_raw_intensities <- which(apply(X = raw_intensities_combined_list_min_Batch_imputated[,samplecolumns],1,function(x) all((x==0 | x==cutoff_value_1_quantile)))) # 1-acyl LPE(24:3))

if(length(search_empty_species_imputation_raw_intensities) != 0){
  print("Lipid species found in the raw intensities and normalized combined lists where all samples have missing intensity values or all are below the 1% quantile threshold!:")
  shell("echo Lipid species found in the raw intensities and normalized combined lists where all samples have missing intensity values or all are below the 1% quantile threshold! > CON")
  
  print(raw_intensities_combined_list_min_Batch_imputated$name[search_empty_species_imputation_raw_intensities])
  
  #raw_intensities_combined_list_min_Batch_imputated<- raw_intensities_combined_list_min_Batch_imputated[-search_empty_species_imputation_raw_intensities,]
  
  # The raw intensities raw combined list lipid species names order is different then the normalized combined lists, so we have to search for the name
  # But what if there are multiple species to be discarded? it gives warning message
  for(empty_species in 1:length(search_empty_species_imputation_raw_intensities)){

    # We have to get the right index for the lipid species in the combined normalized lists but names is not enough to distinguish as they are not unique in the combined lists, thus use adduct and column info as well.
    empty_sample_normalized_list_index <- which(normalized_lists_checked_min_Batch$name ==raw_intensities_combined_list_min_Batch_imputated$name[search_empty_species_imputation_raw_intensities[empty_species]] &
                                                  normalized_lists_checked_min_Batch$column ==raw_intensities_combined_list_min_Batch_imputated$column[search_empty_species_imputation_raw_intensities[empty_species]] &
                                                  normalized_lists_checked_min_Batch$adduct ==raw_intensities_combined_list_min_Batch_imputated$adduct[search_empty_species_imputation_raw_intensities[empty_species]]
                                                  )
    if(length(empty_sample_normalized_list_index) > 1 | !(identical(normalized_lists_checked_min_Batch$name[empty_sample_normalized_list_index],raw_intensities_combined_list_min_Batch_imputated$name[search_empty_species_imputation_raw_intensities[empty_species]]))){
      shell("echo STEP: SEARCH EMPTY SPECIES IN RAW INTENSITIES: multiple indexes in the combined normalized lists found, or lipid species name doesnt match between combined normalized and raw intensities lists! > CON")
      stop("STEP: SEARCH EMPTY SPECIES IN RAW INTENSITIES: multiple indexes in the combined normalized lists found, or lipid species name doesnt match between combined normalized and raw intensities lists!")
      
    } else{
      # Delete the lipid species containing 
      normalized_lists_checked_min_Batch <- normalized_lists_checked_min_Batch[-empty_sample_normalized_list_index,]
      }
  }
  # 3-5-2022 TEST THIS FOR MULTIPLE EMPTY SPECIES!
  raw_intensities_combined_list_min_Batch_imputated<- raw_intensities_combined_list_min_Batch_imputated[-search_empty_species_imputation_raw_intensities,]
  
}


# ASSUMPTION: All the IS used for normalization are in the RAW_intensities file and have "(IS)" in the name


normalized_lists_checked_min_Batch_imputated <- normalized_lists_checked_min_Batch

#normalized_lists_checked_min_Batch_imputated_BACKUP <- normalized_lists_checked_min_Batch_imputated

for(sample_number in min(samplecolumns):max(samplecolumns)){
  for(lipid_species in 1:nrow(raw_intensities_combined_list_min_Batch_imputated)){
    if(raw_intensities_combined_list_min_Batch_imputated[lipid_species,sample_number] == cutoff_value_1_quantile ){
      #lipid_species <- 3666
      #sample_number <- 49  #1-acyl LPE(14:0) (IS)
      #cutoff_value_1_quantile 14937 #Knotje
      
      # BUG KNOTNERUS DATASET: what if an intensity of an internal standard is lower than cut_off_value? Take average of all samples? 
      # TO DO: if lipid species has (IS) in it, than imputate NA, if other lipid species, which need this IS value, have NA, also skip these.
      
      lipid_species_name <- raw_intensities_combined_list_min_Batch_imputated$name[lipid_species]
      
      # NOTE: ASSUMPTION THAT AN EMPTY IS COMES FIRST, POSSIBLY EMPTY LIPID SPECIES WHICH ARE NORMALIZED ON THIS IS COME LATER...
      # THe IS is absent in the normalized lists, thus dont need to be adjusted
      if(grepl(pattern = "(IS)",x = lipid_species_name)){
        print(paste("There is an IS detected lower or equal to the 1 percentile threshold:",lipid_species_name,"for sample",colnames(raw_intensities_combined_list_min_Batch_imputated[,sample_number]),"imputating NA value"))
        shell(paste("echo There is an IS detected lower or equal to the 1 percentile threshold:",lipid_species_name,"for sample",colnames(raw_intensities_combined_list_min_Batch_imputated[,sample_number]),"imputating NA value > CON"))
        
        raw_intensities_combined_list_min_Batch_imputated[lipid_species,sample_number] <- NA
        #next()
      } else{
          
        lipid_species_IS <- raw_intensities_combined_list_min_Batch_imputated$IS[lipid_species]
        lipid_class_input <- raw_intensities_combined_list_min_Batch_imputated$class[lipid_species]
        lipid_species_column <-  raw_intensities_combined_list_min_Batch_imputated$column[lipid_species]
        lipid_species_adduct <- raw_intensities_combined_list_min_Batch_imputated$adduct[lipid_species]
        
        IS_list_rownumber <- which(IS_list$IS ==  lipid_species_IS & IS_list$column ==lipid_species_column )
        
        # NOTE: The IS_list is made at an earlier phase, meaning that empty IS have cutoff_value_1_quantile and not NA as the If statement executes!
        IS_value_species <- IS_list[IS_list_rownumber,sample_number]
        
        IS_Concentration <- Internal_standards$Concentration[Internal_standards$Name == filesstrings::before_first(string = lipid_species_IS,pattern = " \\[M")]
        
        # SAFETY: This should be checked, is this distinctive enough?
        if(length(IS_Concentration) ==2 & !(var(IS_Concentration))){
          IS_Concentration <- IS_Concentration[1]
        } else if(length(IS_Concentration) >2){
          shell(paste0("echo There are 2 possible IS candidates, please revise! Check IS samples, lipd species: ",lipid_species_IS,"lipid class: ",lipid_class_input," > CON"))
          stop(paste0("There are 2 possible IS candidates, please revise! Check IS samples, lipd species: ",lipid_species_IS,"lipid class: ",lipid_class_input))
        }
        
        sample_species_intensity <- (cutoff_value_1_quantile / IS_value_species) *IS_Concentration
        
        # If the corresponding IS form a lipid species is lower than 1 percentile or absent, the IS_concentration will be equal to sample_species_intensity, as the ratio is 1
        if(sample_species_intensity == IS_Concentration){
          print("Lipid species found which corresponding IS is empty or below 1% quantile, imputating NA value")
          shell("echo Lipid species found which corresponding IS is empty or below 1% quantile, imputating NA value > CON")
          
          sample_species_intensity[[1]] <- NA
        }
        #BUG_07: critical error, (new Matlab format exaple 12-2022) cause: "569_Group_01_Patients" and "2569_Group_01_Patients" gave 2 indeces back 
        # solution: which(colnames(normalized_lists_checked_min_Batch_imputated) ==names(sample_species_intensity))
        
        if(length(normalized_lists_checked_min_Batch_imputated[normalized_lists_checked_min_Batch_imputated$name == lipid_species_name & normalized_lists_checked_min_Batch_imputated$adduct == lipid_species_adduct & normalized_lists_checked_min_Batch_imputated$column == lipid_species_column   ,
                                                        which(colnames(normalized_lists_checked_min_Batch_imputated) ==names(sample_species_intensity)) ] ) >1){

          shell("echo critical error, multiple lipid species candidates found, need single index location! >CON")
          stop("critical error, multiple lipid species candidates found, need single index location!")
          } 
  

        
        if(identical(normalized_lists_checked_min_Batch_imputated$name[normalized_lists_checked_min_Batch_imputated$name == lipid_species_name & normalized_lists_checked_min_Batch_imputated$adduct == lipid_species_adduct & normalized_lists_checked_min_Batch_imputated$column == lipid_species_column] , raw_intensities_combined_list_min_Batch_imputated$name[lipid_species])){
          #print("check good")
          ##### INSERT VALUE in NORMALIZED LIST! ####
          normalized_lists_checked_min_Batch_imputated[normalized_lists_checked_min_Batch_imputated$name == lipid_species_name & normalized_lists_checked_min_Batch_imputated$adduct == lipid_species_adduct & normalized_lists_checked_min_Batch_imputated$column == lipid_species_column   ,
                                                        which(colnames(normalized_lists_checked_min_Batch_imputated) ==names(sample_species_intensity)) ] <- sample_species_intensity
          }else{
            shell(paste0("echo species name from Raw intensities Excel sheet, does not match the species name from the Normalized Excel sheet; species:",lipid_species_name, "sample:",colnames(raw_intensities_combined_list_min_Batch_imputated)[sample_number])," > CON")
            stop(paste("species name from Raw intensities Excel sheet, does not match the species name from the Normalized Excel sheet; species:",lipid_species_name, "sample:",colnames(raw_intensities_combined_list_min_Batch_imputated)[sample_number]))
            }
      
        } # end check if the NA value is an empty IS
        ############
  
    } else if(raw_intensities_combined_list_min_Batch_imputated[lipid_species,sample_number][[1]] == 0 ){ # Set 0 back to NA, but these indicate missing Samples per mode/column combination (missing TIC)
      raw_intensities_combined_list_min_Batch_imputated[lipid_species,sample_number] <- NA
      
      }
  }# end for loop species
} # end for loop samples


#normalized_lists_checked_min_Batch_imputated # imputated values combined lists
#normalized_lists_checked_min_Batch # non-imputated values combined lists
#Primary_list_normalized_classnames_checked_min_Batch # Group info

# Split into separate data frames and save as csv
primary_normalized_list <- normalized_lists_checked_min_Batch %>% 
  dplyr::filter(ExcelSheet == "Primary_list_normalized") %>% 
  dplyr::select(-c(ExcelSheet))

primary_normalized_list_imputated <- normalized_lists_checked_min_Batch_imputated %>% 
  dplyr::filter(ExcelSheet == "Primary_list_normalized") %>% 
  dplyr::select(-c(ExcelSheet))

Equivalents_normalized_list <- normalized_lists_checked_min_Batch %>% 
  dplyr::filter(ExcelSheet == "Equivalents_list_normalized") %>% 
  dplyr::select(-c(ExcelSheet))

Equivalents_normalized_list_imputated <- normalized_lists_checked_min_Batch_imputated %>% 
  dplyr::filter(ExcelSheet == "Equivalents_list_normalized") %>% 
  dplyr::select(-c(ExcelSheet))
  
write.csv(primary_normalized_list_imputated, file = "Primary list (normalized) imputated values.csv",row.names = FALSE)
write.csv(Equivalents_normalized_list_imputated, file = "Equivalents list (normalized) imputated values.csv",row.names = FALSE)



## ----Main_statistics primary list(normalized)--------------------------------------------------------------------------------------

# All groups / Multiple comparisons statistics on primary list (normalized) data
shell("echo Executing Primary list (normalized) all groups statistics... > CON")


if(length(levels(Primary_list_normalized_classnames_checked_min_Batch)) >= 2){
  
  print("Executing statistics on all groups from primary list (normalized)")
  shell("echo Executing statistics on all groups from primary list (normalized) > CON")

  # select the samples and species information (column 1), this df can be reused
  Main_df <- primary_normalized_list %>%
    dplyr::select(c(1,which(grepl(paste(Primary_list_normalized_classnames_checked_min_Batch, collapse="|"), colnames(primary_normalized_list))))) 
  
  
  Main_df_imputated <-  primary_normalized_list_imputated %>%
    dplyr::select(c(1,which(grepl(paste(Primary_list_normalized_classnames_checked_min_Batch, collapse="|"), colnames(primary_normalized_list_imputated))))) 
  

  ######  ######  ######  ######  ######  ######  
  # NOTE: This Main_df_tibble dataframe can be used for future calculations on subsets
  # is used for non-parametric testing!!!!! SO NO IMPUTATION!!!
  
  Main_df_tibble <- Main_df
  ######  ######  ######  ######  ######  ######
  
  Main_df <- as.matrix(Main_df)
  rownames(Main_df) <- Main_df[,1]
  Main_df <- Main_df[,-1]
  
  Main_df_imputated <- as.matrix(Main_df_imputated)
  rownames(Main_df_imputated) <- Main_df_imputated[,1]
  Main_df_imputated <- Main_df_imputated[,-1]
  
  # transpose matrix for PCA calculations, make numeric and set rownames
  Main_df <-as.matrix(cbind(nms = names(Main_df), t(Main_df))) #Q: Wever: Why overwrite?
  Main_df_matrix <- apply(Main_df, 2, as.numeric)
  rownames(Main_df_matrix) <- rownames (Main_df)
  
  Main_df_imputated <-as.matrix(cbind(nms = names(Main_df_imputated), t(Main_df_imputated))) #Q: Wever: Why overwrite?
  Main_df_matrix_imputated <- apply(Main_df_imputated, 2, as.numeric)
  rownames(Main_df_matrix_imputated) <- rownames (Main_df_imputated)
  
  ######### START statistics on all groups #########
  
  #Question:  Is cross validation here necessary? (Adrie also mentioned), and shouldn't it be a ratio of amount of samples or lipid species?
  data_pca <- generate_pca_pdf(df_pca =Main_df_matrix_imputated,
                   file_name_extension = " Main", #can be discarded?
                   #crossvalI_input =5, # Q: Ratio?
                   group_info_pca = Primary_list_normalized_classnames_checked_min_Batch,
                   #tune_pca_ncomp = 3,
                   figure_col = cols_main,
                   figure_pch = 19, 
                   foldername = main_folder_name)

  data_plsda <- generate_plsda_pdf(df_plsda = Main_df_matrix_imputated,
                                   group_info_plsda = Primary_list_normalized_classnames_checked_min_Batch,
                                   file_name_extension = " Main",
                                   #crossvalI = 3, #Q: Ratio?
                                   predI=2, # Note: If you change this number than also adjust the function: generate_vip_scores_Excel 
                                   Statistics_level=Statistics_level,
                                   figure_col =cols_main,
                                   figure_pch = 19,
                                   foldername = main_folder_name)
  
  # Output Variable needs to be in memory otherwise Latex cannot find it.
  # NOTE: the plsda results are generated including imputated values and the p-values without imputating values!
  
  Main_df_Excel <<- generate_vip_scores_Excel(plsda_results =data_plsda,
                                              df_tibble_unimputated_data=Main_df_tibble,
                                              classNames_for_vip_Excel=Primary_list_normalized_classnames_checked_min_Batch,
                                              Statistics_level = Statistics_level,
                                              foldername = main_folder_name)
  
  # heatmap displayed in Mainreport, 
  generate_heatmaps(dataframe = Main_df_Excel,
                        group_info_heatmap= Primary_list_normalized_classnames_checked_min_Batch, 
                        sorting_argument = "VIP_score", 
                        heatmaptitle = "Heatmap sorted on VIP-score Main",
                        outputfolder = main_folder_name)


  
  # Create Random Forrest pdf's
  # RF will be calculated using imputated values
  rf_output <- generate_rf_pdf(df_rf = Main_df_matrix_imputated,
                               group_info_rf = Primary_list_normalized_classnames_checked_min_Batch,
                               filename =main_folder_name)

  
  # all variables needed for mainreport are now ready
  print("Creating mainreport...")
  shell("echo Creating mainreport > CON")
  
  #########################

  print(main_folder_name)
  print(Sweave(paste(input_stats_dir,"MainReport.Rnw",sep = "")))
  print(tools::texi2pdf(paste(main_folder_name ,"/MainReport.tex", sep="")))
  
  file.remove(paste(main_folder_name,"/MainReport.aux",sep = ""),
              paste(main_folder_name,"/MainReport.log",sep = ""),
              paste(main_folder_name,"/MainReport.tex",sep = ""),
              paste(main_folder_name,"/MainReport-concordance.tex",sep = "")
              )
  
  file.copy(paste(main_folder_name,"/MainReport.pdf",sep=""), paste(Statistics_dir,"Statistics_allgroups/MainReport.pdf",sep="") ,overwrite = TRUE)
  #########################
  
  
  
} else{
  print("There is only one group defined, no multiple comparison statistics can be performed")
  shell("echo There is only one group defined, no multiple comparison statistics can be performed > CON")
  stop("Statistics on one group is not informative and not suitable for this pipeline, please check the input files")
}

# Save workspace for debugging
save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Main_statistics.RData",sep = ""))




## ----Species_info_Main-------------------------------------------------------------------------------------------------------------
shell("echo Executing Primary list (normalized) lipid classes statistics... > CON")

print("Executing main Species statistics in folder Statistics_allgroups")
shell("echo Executing main Species statistics in folder Statistics_allgroups > CON")

# Sum all subspecies per unique idclasses and Observed_in combination (just to be sure we dont have more than 1 combination of phase mode) otherwise we would sum NP + RP in the totals and have other problems like non-unique identifiers! This should not be a problem in the future when the combilist selections are clearer.
double_check <- primary_normalized_list %>%
  dplyr::group_by(class,column) %>%
  summarize()

# which are still Equivalents, mode +phase combos
double_check <- double_check$class[which(duplicated(double_check$class))]
print(double_check)

if(identical(double_check,character(0))){
  print("Double check was succesfull,there are no double classes in the dataframe (e.g. AC NP and RP) Which might be combined in the species stats")
  shell("echo Double check was succesfull,there are no double classes in the dataframe (e.g. AC NP and RP) Which might be combined in the species stats > CON")
} else{
  shell("echo WARNING:There are lipid classes from multiple measurements present which will be combined in the stats, this is not allowed! Please revise! > CON")
  stop("WARNING:There are lipid classes from multiple measurements present which will be combined in the stats, this is not allowed! Please revise!")
}

###################
 
#setup parallel backend to use all processors (profit: 4x faster)
cluster.env <- parallel::makeCluster(detectCores())
doParallel::registerDoParallel(cluster.env)

foreach::foreach(species= sort(unique(primary_normalized_list$class)),.packages = c("ggplot2","dplyr","tidyr","gplots","tibble","randomForest","ropls","mixOmics","openxlsx2")) %dopar% {
  species_main_function(species = species,
                        df = primary_normalized_list,
                        df_imputated = primary_normalized_list_imputated,
                        classNames = Primary_list_normalized_classnames_checked_min_Batch,
                        foldername = paste(Statistics_dir,"Statistics_allgroups",sep = "")
                        )
  }

parallel::stopCluster(cluster.env)
base::closeAllConnections()
#stop cluster
###################

# Manual testing
# 
# for( species in sort(unique(primary_normalized_list$class))){
#  species_main_function(species = species,
#                         df = primary_normalized_list,
#                         df_imputated = primary_normalized_list_imputated,
#                         classNames = Primary_list_normalized_classnames_checked_min_Batch,
#                         foldername = paste(Statistics_dir,"Statistics_allgroups",sep = ""))
#                         #missing_TIC = search_empty_TIC)
# }
# Save workspace for debugging
save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Main_species_statistics.RData",sep = ""))





## ----Groups_comparison-------------------------------------------------------------------------------------------------------------

shell("echo Executing Primary list (normalized) group comparisons statistics... > CON")

# Create the_matrix for group comparisons, second option is read the csv file (Shiny)
# Check if there are no IS/BATCH/POOL samples included
the_matrix_groups <-levels(Primary_list_normalized_classnames_checked_min_Batch)

groups_comparisons <- matrix(0, nrow=length(the_matrix_groups), ncol=length(the_matrix_groups))

# fill with 1 for desired comparisons, we assume all pairwise combinations here
for (i in 1:(length(the_matrix_groups)-1)) {
  for (j in (i+1):(length(the_matrix_groups))) {
    groups_comparisons[i,j] <- 1
  }
}
colnames(groups_comparisons) <- rownames(groups_comparisons) <- the_matrix_groups

# The structure of variable group_comparisons is similar to the_matrix variable from the old statistical pipeline.
# manual alterations should be made here, in future versions, the Excel project file should be loaded. HOWEVER! this should have the exact same group names!!!

#######################
# ADJUST GROUP COMPARISONS HERE



#######################

groups_comparisons <- dplyr::as_tibble(reshape2::melt(apply(groups_comparisons, 1, 
    function(u) paste( names(which(u == 1))) 
)))

colnames(groups_comparisons) <- c("Treatment", "Control")

# Execute all the group comparisons!

#setup parallel backend to use all processors (profit: ~4x faster)
cluster.env <- parallel::makeCluster(detectCores())
doParallel::registerDoParallel(cluster.env)

foreach::foreach(comparison_number= 1:dim(groups_comparisons)[1],.packages = c("ggplot2","dplyr","tidyr","gplots","tibble","randomForest","ropls","mixOmics","openxlsx2","ggrepel","ggridges","viridis","Hmisc","corrplot","xtable","RColorBrewer")) %dopar% {
  group_comparisons_stats(comparison_number = comparison_number,
                          Statistics_dir=Statistics_dir,
                          groups_comparisons=groups_comparisons,
                          df=primary_normalized_list,
                          df_imputated= primary_normalized_list_imputated,
                          group_info= Primary_list_normalized_classnames_checked_min_Batch,
                          df_matrix_imputated = Main_df_matrix_imputated,
                          Totals_dataframe= Class_totals_normalized
                          )
}

parallel::stopCluster(cluster.env)
base::closeAllConnections()
# 
# for(comparison_number in 1:dim(groups_comparisons)[1]){
#     group_comparisons_stats(comparison_number = comparison_number,
#                           Statistics_dir=Statistics_dir,
#                           groups_comparisons=groups_comparisons,
#                           df=primary_normalized_list,
#                           df_imputated= primary_normalized_list_imputated,
#                           group_info= Primary_list_normalized_classnames_checked_min_Batch,
#                           df_matrix_imputated = Main_df_matrix_imputated,
#                           Totals_dataframe = Class_totals_normalized
#                           )
# }


# Make Latex PDF reports afterwards because Latex couldn't find global variables which are needed to make some figures
for(comparison_number_latex in 1: dim(groups_comparisons)[1]){
   foldername_groups_latex <- paste(Statistics_dir, "/0",comparison_number_latex," ", groups_comparisons$Control[comparison_number_latex], " vs ", groups_comparisons$Treatment[comparison_number_latex], sep="") #2020 changed to put folders on top of the foodchain
  setwd(foldername_groups_latex)
  #Make latex report
  # all variables needed for mainreport are now ready
  print(paste("Creating report for groupscomparison:", filesstrings::after_last(string = foldername_groups_latex,pattern = "//")))
  shell(paste("echo Creating report for groupscomparison:", filesstrings::after_last(string = foldername_groups_latex,pattern = "//")," > CON"))
  
  print(Sweave(paste(input_stats_dir,"Lipidomics_analysis_group_comparison.Rnw",sep = "")))
  print(tools::texi2pdf(paste(foldername_groups_latex ,"/Lipidomics_analysis_group_comparison.tex", sep="")))
  # 
  file.remove(paste(foldername_groups_latex,"/Lipidomics_analysis_group_comparison.aux",sep = ""),
              paste(foldername_groups_latex,"/Lipidomics_analysis_group_comparison.log",sep = ""),
              paste(foldername_groups_latex,"/Lipidomics_analysis_group_comparison.tex",sep = ""),
              paste(foldername_groups_latex,"/Lipidomics_analysis_group_comparison-concordance.tex",sep = ""),
              paste(foldername_groups_latex,"/latex_data.RData",sep = "")
              )
  }

# Save workspace for debugging (edit: probably won't work with parallelization)

# save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Group_comparisons_statistics.RData",sep = ""))




## ----Statistics_secondary_Main-----------------------------------------------------------------------------------------------------
shell("echo Executing Equivalents list (normalized) all groups statistics... > CON")

##### IMPORTANT: STORE HERE THE IMPUTATED AND ORIGINAL DF's!! THESE SHOULD BE USED in FURTHER STEPS! #####
#Equivalents_normalized_list_imputated
#Equivalents_normalized_list
#Primary_list_normalized_classnames_checked_min_Batch
###########################################################################################################


# Set directory and variable settings
Statistics_dir_secondary <- paste(Statistics_dir,"Equivalents/",sep="")
main_folder_name_sec <-paste(Statistics_dir_secondary,"_All statistical plots and data",sep = "") #variable

dir.create(Statistics_dir_secondary)
dir.create(main_folder_name_sec)  

# v6.4.3 6-2-2023 move the Equivalents list (normalized) imputated values.csv file to the secundary list location, that makes more sense  
file.rename(from = paste(main_folder_name,"/Equivalents list (normalized) imputated values.csv",sep = ""),to = paste(main_folder_name_sec,"/Equivalents list (normalized) imputated values.csv",sep = "") )

Statistics_level <- "Main"

# @JB are the lipid classes in the classes tab in the Excel file a combination of primary and Equivalents classes? i.e. Can I use the same table or should I filter?
# It seems that it's based on the primary

Lipid_classes_Equivalents <<- Lipid_classes[which(Lipid_classes$class %in% unique(Equivalents_list_normalized$class)),]

#### UNDER CONSTRUCTION ####### 4-5-2022

# To create unique species when multiple mode column combinations are present in the secundary combilist
Equivalents_normalized_list_unique_classes <- change_equivalents_combilist_names(df=Equivalents_normalized_list)
Equivalents_normalized_list_unique_classes_imputated <- change_equivalents_combilist_names(df=Equivalents_normalized_list_imputated) 

# We need the original input data, thus with single group samples and QC samples, But we don't need the ExcelSheet info column, as we know this is Equivalents list
Equivalents_list_normalized_unique_classes_boxplots <- change_equivalents_combilist_names(df=dplyr::select(Equivalents_list_normalized,-c(ExcelSheet))) 

# Check for unique classes
# bla <- Equivalents_normalized_list_boxplots %>%
#   dplyr::group_by(class,column,adduct) %>% dplyr::summarize(count=n())

# The totals need to be calculated separately because they are not given in the Excelsheet, you want QC samples also in the boxplots?
# Variable Primary_list_normalized_classnames contains all original samples
# NOTE: pivot_wider sorts on

Class_totals_normalized_Equivalents <- Equivalents_list_normalized_unique_classes_boxplots %>% 
  tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols =grep(paste(levels(Primary_list_normalized_classnames), collapse="|"), colnames(Equivalents_list_normalized_unique_classes_boxplots))) %>%
  dplyr::mutate(Group = sapply(.$Samples, function(x){
    group <- levels(Primary_list_normalized_classnames)[sapply(levels(Primary_list_normalized_classnames),grepl,x)]})) %>%
  dplyr::group_by(Samples,class,adduct,column,IS) %>% 
  dplyr::summarise(total=sum(Intensity,na.rm = TRUE)) %>% 
  tidyr::pivot_wider(names_from = Samples, values_from = total)


calculate_summed_data_CV(df_summed_data =Class_totals_normalized_Equivalents,
                         classNames_summed_data = Primary_list_normalized_classnames,
                         check_single_sample_totals = check_single_sample_groups$Groups,
                         output_folder = main_folder_name_sec)

#######  Creating totals Boxplots ####### 
Class_totals_normalized_Equivalents_boxplots <- Class_totals_normalized_Equivalents %>%
  ungroup() %>%
  tidyr::pivot_longer(names_to = "Samples",values_to = "Intensity" ,cols =grep(paste(levels(Primary_list_normalized_classnames), collapse="|"), colnames(Class_totals_normalized_Equivalents))) %>%
  dplyr::mutate(Group = sapply(.$Samples, function(x){
    group <- levels(Primary_list_normalized_classnames)[sapply(levels(Primary_list_normalized_classnames),grepl,x)]}))

calculate_plotsize <- set_plotsize(df = Class_totals_normalized_Equivalents$class,groups = Primary_list_normalized_classnames)
plotsize <-unlist(calculate_plotsize[1])
plotsize_long <- unlist(calculate_plotsize[2])
sz <- unlist(calculate_plotsize[3])

# delete Batch and Pool samples from the df and generate boxplots again. We do not want Pool samples in the mainreport!
Class_totals_normalized_Equivalents_boxplots_noBatch <- Class_totals_normalized_Equivalents_boxplots[grep(Class_totals_normalized_Equivalents_boxplots$Group, pattern = 'Batch|Pool|_IS_|Quality_Control',ignore.case = TRUE,invert=TRUE),]
  
generate_boxplots_pdf(df = Class_totals_normalized_Equivalents_boxplots_noBatch,
            filename = paste(main_folder_name_sec,"/Summary-boxplots-all-noBatch.pdf",sep = ""),
            X_values = class,# v5.1.3 adjusted  Class_totals_normalized_Equivalents_boxplots_noBatch$class
            plotsize = plotsize,
            plotsize_long = plotsize/2,
            outlier_size = sz,
            Statistics_level = "NA")

generate_boxplots_pdf(df = Class_totals_normalized_Equivalents_boxplots_noBatch,
          filename = paste(main_folder_name_sec,"/Summary-boxplots-noBatch.pdf",sep = ""),
          X_values = "class",
          plotsize = plotsize,
          plotsize_long = plotsize,
          outlier_size = sz,
          facet_wrap = TRUE,
          Statistics_level = "NA")


#################################################################################################################

if(length(levels(Primary_list_normalized_classnames_checked_min_Batch)) >= 2){
  
  print("Executing statistics for all groups in the Equivalents (normalized) lists")
  shell("echo Executing statistics for all groups in the Equivalents (normalized) lists > CON")

  # select the samples (column 1) and species information, this df can be reused
  Main_df_sec <- Equivalents_normalized_list_unique_classes %>%
    dplyr::select(c(1,grep(paste(levels(Primary_list_normalized_classnames_checked_min_Batch), collapse="|"), colnames(Equivalents_normalized_list_unique_classes)))) 
  
  Main_df_imputated_sec <-  Equivalents_normalized_list_unique_classes_imputated %>%
    dplyr::select(c(1,grep(paste(levels(Primary_list_normalized_classnames_checked_min_Batch), collapse="|"), colnames(Equivalents_normalized_list_unique_classes_imputated))))
  

  ######  ######  ######  ######  ######  ######  
  # NOTE: This Main_df_tibble_sec dataframe can be used for future calculations on subsets
  Main_df_tibble_sec <- Main_df_sec
  ######  ######  ######  ######  ######  ######
  
  Main_df_sec <- as.matrix(Main_df_sec)
  rownames(Main_df_sec) <- Main_df_sec[,1]
  Main_df_sec <- Main_df_sec[,-1]
  
  Main_df_imputated_sec <- as.matrix(Main_df_imputated_sec)
  rownames(Main_df_imputated_sec) <- Main_df_imputated_sec[,1]
  Main_df_imputated_sec <- Main_df_imputated_sec[,-1]
  
  
  # transpose matrix for PCA calculations, make numeric and set rownames
  Main_df_sec <-as.matrix(cbind(nms = names(Main_df_sec), t(Main_df_sec))) #Q: Wever: Why overwrite?
  Main_df_matrix_sec <- apply(Main_df_sec, 2, as.numeric)
  rownames(Main_df_matrix_sec) <- rownames(Main_df_sec)
  
  Main_df_imputated_sec <-as.matrix(cbind(nms = names(Main_df_imputated_sec), t(Main_df_imputated_sec))) #Q: Wever: Why overwrite?
  Main_df_matrix_imputated_sec <- apply(Main_df_imputated_sec, 2, as.numeric)
  rownames(Main_df_matrix_imputated_sec) <- rownames(Main_df_imputated_sec)
  
  
  
  ######### START statistics on all groups #########
  
  # PCA on imputated data
  data_pca_sec <- generate_pca_pdf(df_pca =Main_df_matrix_imputated_sec,
                   file_name_extension = " Main", #can be discarded?
                   #crossvalI_input =5,
                   group_info_pca = Primary_list_normalized_classnames_checked_min_Batch,
                   #tune_pca_ncomp = 3,
                   figure_col = cols_main,
                   figure_pch = 19, 
                   foldername = main_folder_name_sec)
  
  # PCA on imputated data
  data_plsda_sec <- generate_plsda_pdf(df_plsda = Main_df_matrix_imputated_sec,
                                   group_info_plsda = Primary_list_normalized_classnames_checked_min_Batch,
                                   file_name_extension = " Main",
                                   #crossvalI = 3, 
                                   predI=2, # If you change this number than also adjust the function: generate_vip_scores_Excel 
                                   Statistics_level=Statistics_level,
                                   figure_col =cols_main,
                                   figure_pch = 19,
                                   foldername = main_folder_name_sec)
  
  # Output Variable needs to be in memory otherwise Latex cannot find it.
  Main_df_Excel_sec <<- generate_vip_scores_Excel(plsda_results =data_plsda_sec,
                                              df_tibble_unimputated_data=Main_df_tibble_sec,
                                              classNames_for_vip_Excel=Primary_list_normalized_classnames_checked_min_Batch,
                                              Statistics_level = Statistics_level,
                                              foldername = main_folder_name_sec)
  
  # heatmap displayed in Mainreport
  generate_heatmaps(dataframe = Main_df_Excel_sec,
                    group_info_heatmap = Primary_list_normalized_classnames_checked_min_Batch, 
                    sorting_argument = "VIP_score", 
                    heatmaptitle = "Heatmap sorted on VIP-score Main",
                    outputfolder = main_folder_name_sec)

  # Create Random Forrest pdf's
  rf_output_sec <- generate_rf_pdf(df_rf = Main_df_matrix_imputated_sec,
                               group_info_rf = Primary_list_normalized_classnames_checked_min_Batch,
                               filename =main_folder_name_sec)

  
  # all variables needed for mainreport are now ready
  shell("echo Creating mainreport secundary combilist... > CON")
  print("Creating mainreport secundary combilist...")
  #########################
  # input_stats_dir is a global variable, 
  # ERROR: my_folder_name is still Multiple comparison?? Why?
  print("Check if this is _Data folder, for main stats")
  print(main_folder_name_sec)
  setwd(main_folder_name_sec)
  
  print(Sweave(paste(input_stats_dir,"EquivalentsReport.Rnw",sep ="")))
  print(tools::texi2pdf(paste(main_folder_name_sec ,"/EquivalentsReport.tex", sep="")))
  
  file.remove(paste(main_folder_name_sec,"/EquivalentsReport.aux",sep = ""),
              paste(main_folder_name_sec,"/EquivalentsReport.log",sep = ""),
              paste(main_folder_name_sec,"/EquivalentsReport.tex",sep = ""),
              paste(main_folder_name_sec,"/EquivalentsReport-concordance.tex",sep = "")
              )
  
  file.copy(paste(main_folder_name_sec,"/EquivalentsReport.pdf",sep=""), paste(Statistics_dir_secondary,"EquivalentsReport.pdf",sep="") ,overwrite = TRUE)
  #########################

} else{
  print("There is only one group defined, no multiple comparison statistics can be performed")
  shell("echo There is only one group defined, no multiple comparison statistics can be performed > CON")
  stop("Statistics on one group is not informative and not suitable for this pipeline, please check the input files")
}

# Save workspace for debugging


save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Main_statistics_sec.RData",sep = "")) #if statmement func




## ----Species_info_Main_sec---------------------------------------------------------------------------------------------------------
shell("echo Executing Equivalents list (normalized) lipid classes statistics... > CON")

#setup parallel backend to use all processors (profit: 4x faster)
cluster.env <- makeCluster(detectCores())

registerDoParallel(cluster.env)
 
foreach(species= sort(unique(Equivalents_normalized_list_unique_classes$class)),.packages = c("ggplot2","dplyr","tidyr","gplots","tibble","randomForest","ropls","mixOmics","openxlsx2")) %dopar% {
  species_main_function(species = species,
                        df = Equivalents_normalized_list_unique_classes, 
                        df_imputated = Equivalents_normalized_list_unique_classes_imputated,
                        classNames = Primary_list_normalized_classnames_checked_min_Batch,
                        foldername = Statistics_dir_secondary
                        #missing_TIC = search_empty_TIC
                        )
}

stopCluster(cluster.env)
closeAllConnections()

# for (i in sort(unique(Equivalents_normalized_list_unique_classes$class))){
#     species_main_function(species = i,
#                         df = Equivalents_normalized_list_unique_classes, 
#                         df_imputated = Equivalents_normalized_list_unique_classes_imputated,
#                         classNames = Primary_list_normalized_classnames_checked_min_Batch,
#                         foldername = Statistics_dir_secondary,
#                         missing_TIC = search_empty_TIC
#                         )
# }
  

#stop cluster
###################


# Save workspace for debugging
save.image(file = paste(paste(QC_archive_folder,"Workspaces/",paste(date_stamp_workspaces,filesstrings::str_after_last(project_dir,"/"),sep = "_"),sep=""),"/","Main_species_statistics.RData",sep = ""))



## ----group_comparison_sec----------------------------------------------------------------------------------------------------------
shell("echo Executing Equivalents list (normalized) group comparisons statistics... > CON")

#setup parallel backend to use all processors (profit: 4x faster) 
cluster.env <- makeCluster(detectCores()) 

registerDoParallel(cluster.env)

foreach(comparison_number= 1:dim(groups_comparisons)[1],.packages = c("ggplot2","dplyr","tidyr","gplots","tibble","randomForest","ropls","mixOmics","openxlsx2","ggrepel","ggridges","viridis","Hmisc","corrplot","xtable","RColorBrewer")) %dopar% { 
  group_comparisons_stats(comparison_number = comparison_number,
                          Statistics_dir=Statistics_dir_secondary,
                          groups_comparisons=groups_comparisons,
                          df=Equivalents_normalized_list_unique_classes,
                          df_imputated=Equivalents_normalized_list_unique_classes_imputated,
                          group_info= Primary_list_normalized_classnames_checked_min_Batch,
                          df_matrix_imputated =  Main_df_matrix_imputated_sec,
                          Totals_dataframe= Class_totals_normalized_Equivalents)
}

stopCluster(cluster.env)
closeAllConnections()
#stop cluster

for(comparison_number_latex in 1: dim(groups_comparisons)[1]){
   foldername_groups_latex_sec <- paste(Statistics_dir_secondary, "/0",comparison_number_latex," ", groups_comparisons$Control[comparison_number_latex], " vs ", groups_comparisons$Treatment[comparison_number_latex], sep="") #2020 changed to put folders on top of the foodchain
  setwd(foldername_groups_latex_sec)
  #Make latex report
  # all variables needed for mainreport are now ready
  print(paste("Creating report for groupscomparison:", filesstrings::after_last(string = foldername_groups_latex_sec,pattern = "//")))
  shell(paste0("echo Creating report for groupscomparison: ", filesstrings::after_last(string = foldername_groups_latex_sec,pattern = "//")," > CON"))
  
  print(Sweave(paste(input_stats_dir,"Lipidomics_analysis_group_comparison.Rnw",sep = "")))
  print(tools::texi2pdf(paste(foldername_groups_latex_sec ,"/Lipidomics_analysis_group_comparison.tex", sep="")))
  # 
  file.remove(paste(foldername_groups_latex_sec,"/Lipidomics_analysis_group_comparison.aux",sep = ""),
              paste(foldername_groups_latex_sec,"/Lipidomics_analysis_group_comparison.log",sep = ""),
              paste(foldername_groups_latex_sec,"/Lipidomics_analysis_group_comparison.tex",sep = ""),
              paste(foldername_groups_latex_sec,"/Lipidomics_analysis_group_comparison-concordance.tex",sep = ""),
              paste(foldername_groups_latex_sec,"/latex_data.RData",sep = "")
              )
  }



## ----------------------------------------------------------------------------------------------------------------------------------
time_elapsed <- proc.time() - start_time
 
print(paste("time elapsed: ",str_split(string = as.character(time_elapsed[[3]]/60),pattern = "\\.")[[1]][1]," minutes and ",as.numeric(paste("0.",str_split(string = as.character(time_elapsed),pattern = "\\.")[[1]][2],sep = "")) * 60," seconds", sep = ""))

shell(paste("echo time elapsed: ",str_split(string = as.character(time_elapsed[[3]]/60),pattern = "\\.")[[1]][1]," minutes and ",as.numeric(paste("0.",str_split(string = as.character(time_elapsed),pattern = "\\.")[[1]][2],sep = "")) * 60," seconds > CON", sep = ""))


# Reproducible research, save session info
writeLines(capture.output(session_info()), paste(Statistics_dir,"session_Info.txt",sep = ""))

# Not sure. But palette function could open a device, therefor an emptyy Rplots.pdf is created. Delete it, if present
if(file.exists(paste0(main_folder_name,"/Rplots.pdf"))){
  file.remove(paste0(main_folder_name,"/Rplots.pdf"))
}

# v5.3.2. close log file
#sink() 
#sink(type="message")

# Delete previous workspaces when no errors occured? Reproducibility is increased if we keep the intermediate workspaces, but will use up diskspace and chance of sharing more data than wanted/ needed.
shell("echo Statistics done. > CON")

#v6.4.5 delete Workspaces directory, as the
shell("echo deleting Workspace directory. > CON")
unlink(paste(Statistics_dir,"/Workspaces/",sep = ""),recursive = TRUE)


