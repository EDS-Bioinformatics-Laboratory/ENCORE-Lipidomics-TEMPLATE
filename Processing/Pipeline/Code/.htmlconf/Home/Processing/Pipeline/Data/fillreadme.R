fillreadme <- function(datafile, pth) {
  msdir <- file.path(pth$pipeline$data, "MS_database")
  if(dir.exists(msdir)) {
    str <- liformat("MS_database",
                    link = "MS_database",
                    description = paste("Lipid database: lipid classes (<code>lipids.tsv</code>, <code>lipids_info.tsv</code>)",
                                        "and internal standards with mass, retention times and adducts per mode",
                                        "(<code>internal_standards_*.tsv</code>)"),
                    dash = "&mdash;")
    str <- liformat(str, li = NULL, listtype = "ul")
  } else {
    str <- "<br>Directory is empty<br>\n"
  }
  replacetag(datafile, "MSDATABASE", str, TRUE)

  replacetag(datafile, "PROJECTNAME", pth$projectname, TRUE)
}
