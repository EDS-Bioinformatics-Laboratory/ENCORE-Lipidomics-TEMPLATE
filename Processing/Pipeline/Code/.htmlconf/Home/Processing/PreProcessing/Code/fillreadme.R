fillreadme <- function(datafile, pth) {
  load(pth$logging)

  files <- c("xcms_interface.R", "modifiedRcode_XCMS318")
  descriptions <- c(
    paste("<code>runmodifiedxcms()</code>: preprocessing of one measurement mode, i.e. peak",
          "finding, retention time correction (only when <code>rtcorr</code> is TRUE in",
          "<code>xcms.tsv</code>), peak grouping, peak filling and the final peak list. Each",
          "step is saved as an intermediate result in",
          "<code>Processing/PreProcessing/Results/&lt;mode&gt;/</code>."),
    paste("XCMS 3.18 functions with in-house modifications (among others noise estimation,",
          "removal of duplicate peaks, peak grouping in fixed m/z bins of 3 or 4 ppm",
          "(<code>binSize</code> in <code>xcms.tsv</code>) and peak filling), sourced on top",
          "of the installed xcms package. Entry point:",
          "<code>modified_xcmsfunctions_318.R</code>."))
  present <- file.exists(file.path(pth$preprocessing$code, files))

  replacetag(datafile, "CODEFILES",
             liformat(files[present], link = files[present],
                      description = descriptions[present],
                      listtype = "ul", dash = "&mdash;"), TRUE)

  replacetag(datafile, "PROJECTNAME", pth$projectname, TRUE)
}
