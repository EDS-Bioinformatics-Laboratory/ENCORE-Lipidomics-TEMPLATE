fillreadme <- function(htmlfile, pth, comparison, comparisons) {
  # the EIC plots after statistics are next to this page (not in Sharing)
  compdir <- paste(pth$statistics$pages,comparison,sep="/")
  eicfile <- paste(compdir, "/EICs_",comparison,".Rdata",sep="")
  if(file.exists(eicfile)) {
    load(eicfile)
    
    EICs$df$df$url <-  paste("EICs/",gsub("\\W+","", EICs$df$df$name),".png",sep = "")
    EICs$df$df$nurl <-  paste("NEICs/",gsub("\\W+","", EICs$df$df$name),".png",sep = "")
    instruction <- "click Lipid in table below to show Left: normalised extracted ion chromatogram, Right: extracted ion chromatogram"
    EICs$df$df$Lipid <-
      paste("<span onclick='showEIC(\"",EICs$df$df$nurl,
            "\",\"",instruction,
            "\",\"eicplot\")' ",
            "oncontextmenu='showEIC(\"",EICs$df$df$url,
            "\",\"",instruction,
            "\",\"eicplot\");return false;'>",
            EICs$df$df$name,
            "</span>",sep='')
    
    df <- EICs$df$df[,c("Lipid","mode","p_value","Log2_fold_change","VIP_score","FDR")]
    
    df$mode <- modeformat(df$mode,0)
    
    replacetag(htmlfile,"TOP10",as.htmltable(df),
               rmtags = TRUE, fromfile = TRUE)
    
    myfunctioncall <- paste("showEIC(\"",EICs$df$df$nurl[1],
                            "\",\"",instruction,
                            "\",\"eicplot\")",sep='')
    replacetag(htmlfile,"MYFUNCTIONCALL",myfunctioncall,
               rmtags = TRUE, fromfile = TRUE)
  }
  return()
}
