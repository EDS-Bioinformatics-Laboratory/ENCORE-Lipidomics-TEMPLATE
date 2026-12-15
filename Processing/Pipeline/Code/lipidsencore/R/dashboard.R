## Dashboard: interactive (plotly) TICs, retention time correction and internal
## standard EICs. A pure export: it reads what the pipeline already saved
## (TICs_<mode>.Rdata, xsetfinal_only_<mode>.Rdata, EICs_<mode>.Rdata) and writes
## only JavaScript data files and html pages to Processing/Dashboard.

#' Dashboard Pages
#'
#' The pages of the dashboard: file name and menu label.
#'
#' @return A data frame with columns `page` (key), `file` and `label`.
#' @noRd
dashboard_pagedefs <- function() {
  data.frame(page = c("tics", "rtcorrection", "iss"),
             file = c("TICs.html", "RT_correction.html", "Internal_standards.html"),
             label = c("TICs", "RT correction", "Internal standards"),
             stringsAsFactors = FALSE)
}

#' Dashboard Directory
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @return Path of `Processing/Dashboard`.
#' @noRd
dashboard_dir <- function(pth) {
  file.path(pth$Processing, "Dashboard")
}

#' Dashboard Pages Present
#'
#' Reads `Processing/Dashboard/Data/pages.txt`, written by `dashboard_export()`.
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @return The rows of `dashboard_pagedefs()` that are present (zero rows if none).
#' @export
dashboard_pages <- function(pth) {
  defs <- dashboard_pagedefs()
  pagesfile <- file.path(dashboard_dir(pth), "Data", "pages.txt")
  if (!file.exists(pagesfile)) return(defs[0, ])
  present <- trimws(readLines(pagesfile, warn = FALSE))
  defs[defs$page %in% present, ]
}

#' Dashboard Menu
#'
#' The "Dashboard" dropdown of the navigation bar, one item per page present.
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @param activate Which menu items to activate (first element "Dashboard" on a dashboard page).
#' @param rootpath Relative path from the current html file to the root.
#'
#' @return HTML string; empty when there are no dashboard pages.
#' @export
filldashboardnav <- function(pth, activate = NULL, rootpath = NULL) {
  pages <- dashboard_pages(pth)
  if (nrow(pages) == 0) return("")
  isactive <- !is.null(activate) && activate[1] == "Dashboard"
  hdr <- paste0("<a href='#' role='button' data-bs-toggle='dropdown' aria-expanded='false' ",
                "class='nav-link dropdown-toggle", if (isactive) " active" else "", "'>Dashboard</a>")
  links <- paste(rootpath, "Processing/Dashboard", pages$file, sep = "/")
  attributes <- rep(" class='dropdown-item'", nrow(pages))
  if (isactive && length(activate) > 1) {
    attributes[pages$label == activate[length(activate)]] <- " class='dropdown-item active'"
  }
  menu <- liformat(pages$label, link = links, attr = attributes, hdr = hdr, boldhdr = FALSE,
                   listtype = "ul", listattr = "class='dropdown-menu'")
  paste("\n<li class='nav-item dropdown'>", menu, "</li>\n", sep = "\n")
}

#' Modes with Preprocessing Results
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @return Modes (e.g. "NP_Neg") that have a directory in `Processing/PreProcessing/Results`.
#' @noRd
dashboard_modes <- function(pth) {
  modes <- c("NP_Neg", "NP_Pos", "RP_Neg", "RP_Pos")
  modes[dir.exists(file.path(pth$preprocessing$results, modes))]
}

#' Load the First Object of an Rdata File
#' @noRd
dashboard_load <- function(file) {
  if (!file.exists(file)) return(NULL)
  env <- new.env()
  objname <- load(file, envir = env)
  get(objname[1], envir = env)
}

#' Start Time of an mzML/mzXML File
#'
#' Reads only the first lines of the file (`startTimeStamp` of the run, or `startTime` in mzXML).
#'
#' @param file Path of the file.
#' @return POSIXct, NA when not found.
#' @noRd
dashboard_starttime <- function(file) {
  if (is.na(file) || !file.exists(file)) return(as.POSIXct(NA))
  lines <- tryCatch(readLines(file, n = 400, warn = FALSE), error = function(e) character(0))
  hit <- regmatches(lines, regexpr("startTimeStamp=\"[^\"]+\"", lines))
  if (length(hit) == 0) return(as.POSIXct(NA))
  ts <- sub("startTimeStamp=\"([^\"]+)\"", "\\1", hit[1])
  as.POSIXct(ts, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

#' Column of a Data Frame: per row the first of the candidate columns that has a value
#' @noRd
dashboard_col <- function(df, candidates, default = NA) {
  out <- rep(NA_character_, nrow(df))
  for (cn in intersect(candidates, names(df))) {
    v <- as.character(df[[cn]])
    fill <- is.na(out) & !is.na(v) & v != ""
    out[fill] <- v[fill]
  }
  out[is.na(out)] <- default
  out
}

#' Sample Information of One Mode
#'
#' One row per data file, in the order of the TICs (or, without TICs, of the xcmsSet).
#'
#' @param files File names without extension.
#' @param pd Sample information with a column of file names (`File.Name`) or file names as
#'   row names (phenoData of an xcmsSet).
#' @param paths Paths of the data files (for the run order), same order as `files`, or NULL.
#' @return Data frame with File, Sample name, Group name, Sample type, Group number, timestamp, runorder.
#' @noRd
dashboard_measurements <- function(files, pd, paths = NULL) {
  pdfiles <- if ("File.Name" %in% names(pd)) {
    sub("\\.(mzML|mzXML|raw)$", "", basename(as.character(pd$File.Name)), ignore.case = TRUE)
  } else {
    rownames(pd)
  }
  pd <- pd[match(files, pdfiles), , drop = FALSE]
  meas <- data.frame(
    File = files,
    `Sample name` = dashboard_col(pd, c("Sample.Name", "Sample.ID"), NA),
    `Group name` = dashboard_col(pd, c("Group.Label", "Comment", "class", "Group.Name"), "unknown"),
    `Sample type` = dashboard_col(pd, c("Sample.Type"), ""),
    `Group number` = suppressWarnings(as.numeric(dashboard_col(pd, c("Group.Number"), NA))),
    check.names = FALSE, stringsAsFactors = FALSE)
  meas$`Sample name`[is.na(meas$`Sample name`)] <- files[is.na(meas$`Sample name`)]
  meas$`Group name`[is.na(meas$`Group name`)] <- "unknown"

  starts <- if (is.null(paths)) rep(as.POSIXct(NA), length(files)) else
    do.call(c, lapply(paths, dashboard_starttime))
  meas$timestamp <- ifelse(is.na(starts), "", format(starts, "%Y-%m-%d %H:%M:%S"))
  # run order: injection time; without it the order of the file names
  key <- if (all(!is.na(starts))) as.numeric(starts) else rank(files)
  meas$runorder <- rank(key, ties.method = "first")
  meas
}

#' Local Paths of the Data Files of One Mode
#' @noRd
dashboard_filepaths <- function(pth, files, xset = NULL) {
  if (!is.null(xset)) {
    xfiles <- sub("\\.(mzML|mzXML)$", "", basename(xset@filepaths), ignore.case = TRUE)
    return(xset@filepaths[match(files, xfiles)])
  }
  all <- list.files(pth$data$processed, recursive = TRUE, full.names = TRUE,
                    pattern = "\\.(mzML|mzXML)$", ignore.case = TRUE)
  all[match(files, sub("\\.(mzML|mzXML)$", "", basename(all), ignore.case = TRUE))]
}

#' Write a JavaScript Data File
#' @noRd
dashboard_writejs <- function(objects, file) {
  txt <- vapply(names(objects), function(nm) {
    paste0("window.", nm, " = ",
           jsonlite::toJSON(objects[[nm]], auto_unbox = TRUE, digits = NA, na = "null",
                            null = "null", dataframe = "rows"), ";")
  }, character(1))
  writeLines(c("(function () {", txt, "})();"), con = file)
}

#' Export the Dashboard Data
#'
#' Writes the data of the dashboard as JavaScript files to `Processing/Dashboard/Data`
#' (`sampledata.js`, `rtseries.js`, `eics.js`, and `pages.txt` with the pages that have data).
#' Reads only what the pipeline already saved, per mode in `Processing/PreProcessing/Results`:
#' \itemize{
#'   \item `TICs_<mode>.Rdata` (step `tics`): the total ion currents;
#'   \item `xsetfinal_only_<mode>.Rdata` (step `xcms`): raw and corrected retention times and the
#'     sample information;
#'   \item `EICs_<mode>.Rdata` (step `eicspreprocessing`): the EICs of the internal standards,
#'     cut to `rtwindow` seconds around their retention time in the database.
#' }
#' The run order is the start time in the header of each mzML file (only the first lines are
#' read), otherwise the order of the file names.
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @param modes Modes to export (default: all modes with preprocessing results).
#' @param rtwindow Half width [s] of the EICs around the database retention time.
#' @param force If FALSE (default) nothing is done when the data files are newer than all source files.
#' @param verbose Print progress.
#'
#' @return The pages that have data (invisibly).
#' @export
dashboard_export <- function(pth, modes = NULL, rtwindow = 90, force = FALSE, verbose = TRUE) {
  if (is.null(modes)) modes <- dashboard_modes(pth)
  datadir <- file.path(dashboard_dir(pth), "Data")
  pagesfile <- file.path(datadir, "pages.txt")
  # nothing preprocessed yet: no Processing/Dashboard in a new project
  if (length(modes) == 0) {
    if (file.exists(pagesfile)) writeLines(character(0), pagesfile)
    return(invisible(character(0)))
  }
  if (!dir.exists(datadir)) dir.create(datadir, recursive = TRUE)

  resfile <- function(mode, prefix) {
    file.path(pth$preprocessing$results, mode, paste0(prefix, mode, ".Rdata"))
  }
  sources <- unlist(lapply(modes, function(m) {
    c(resfile(m, "TICs_"), xsetfile(pth, m, "fill"), resfile(m, "EICs_"))
  }))
  sources <- sources[file.exists(sources)]
  if (!force && file.exists(pagesfile) && length(sources) > 0 &&
      all(file.mtime(sources) < file.mtime(pagesfile))) {
    if (verbose) message("dashboard_export: data up to date")
    return(invisible(dashboard_pages(pth)$page))
  }

  measurements <- list()
  rtseries <- list()
  eics <- list()
  lipids <- list()
  hasrtcorr <- FALSE

  for (mode in modes) {
    md <- modeformat(mode, 0)
    TICs <- dashboard_load(resfile(mode, "TICs_"))
    xset <- loadxset(pth, mode)
    EICs <- dashboard_load(resfile(mode, "EICs_"))
    if (is.null(TICs) && is.null(xset)) next
    if (verbose) message("dashboard_export: ", mode)

    # data files of this mode: those of the TICs, otherwise those of the xcmsSet
    if (!is.null(TICs)) {
      files <- sub("\\.(mzML|mzXML|raw)$", "",
                   basename(as.character(TICs$phenoData$File.Name)), ignore.case = TRUE)
      pd <- TICs$phenoData
    } else {
      files <- rownames(xset@phenoData)
      pd <- xset@phenoData
    }
    if (!is.null(xset) && !is.null(TICs)) {
      # add the sample information of the preprocessing to that of the TICs; files left out
      # by samplefilters keep only the latter
      xpd <- xset@phenoData
      idx <- match(files, rownames(xpd))
      for (cn in setdiff(names(xpd), names(pd))) {
        pd[[cn]] <- NA_character_
        pd[[cn]][!is.na(idx)] <- as.character(xpd[[cn]][idx[!is.na(idx)]])
      }
    }
    paths <- dashboard_filepaths(pth, files, xset)
    meas <- dashboard_measurements(files, pd, paths)
    meas$index <- seq_len(nrow(meas)) - 1

    # retention times of the xcmsSet per file
    rtcorr_on <- !is.null(xset) && rtcorr_applied(pth, mode)
    xidx <- if (is.null(xset)) rep(NA_integer_, length(files)) else
      match(files, sub("\\.(mzML|mzXML)$", "", basename(xset@filepaths), ignore.case = TRUE))

    # TICs
    if (!is.null(TICs)) {
      rtseries[[md]] <- lapply(seq_along(files), function(i) {
        tic <- TICs$TICs[[i]]
        elt <- as.list(meas[i, , drop = FALSE])
        elt$rt <- round(tic[, 1], 3)
        elt$tic <- round(tic[, 2])
        if (rtcorr_on && !is.na(xidx[i])) {
          raw <- xset@rt$raw[[xidx[i]]]
          cor <- xset@rt$corrected[[xidx[i]]]
          if (length(raw) == nrow(tic)) {
            elt$rtcorr <- round(cor, 3)
            elt$rtdev <- round(raw - cor, 3)
          }
        }
        elt
      })
      if (any(vapply(rtseries[[md]], function(e) !is.null(e$rtcorr), logical(1)))) hasrtcorr <- TRUE
    }

    # EICs of the internal standards
    if (!is.null(EICs) && length(EICs$eics) > 0) {
      eicfiles <- rownames(EICs$phenoData)
      ecorr <- isTRUE(EICs$corrected)
      lipids[[md]] <- list()
      for (j in seq_along(EICs$name)) {
        lipids[[md]][[EICs$name[j]]] <- list(mz = EICs$mz[j], rt = EICs$RT[j])
      }
      eics[[md]] <- lapply(seq_along(files), function(i) {
        elt <- as.list(meas[i, , drop = FALSE])
        k <- match(files[i], eicfiles)
        elt$lipids <- list()
        if (is.na(k)) return(elt)
        for (j in seq_along(EICs$name)) {
          m <- EICs$eics[[j]][[k]]
          if (is.null(m) || nrow(m) == 0) next
          keep <- if (is.na(EICs$RT[j])) rep(TRUE, nrow(m)) else
            m[, 1] >= EICs$RT[j] - rtwindow & m[, 1] <= EICs$RT[j] + rtwindow
          m <- m[keep, , drop = FALSE]
          sig <- list(y = round(m[, 2]))
          if (ecorr && !is.na(xidx[i])) {
            # the EIC is on the corrected retention times; the raw ones from the xcmsSet
            s <- match(m[, 1], xset@rt$corrected[[xidx[i]]])
            sig$rt <- round(xset@rt$raw[[xidx[i]]][s], 3)
            sig$rtcorr <- round(m[, 1], 3)
          } else {
            sig$rt <- round(m[, 1], 3)
          }
          elt$lipids[[EICs$name[j]]] <- sig
        }
        elt
      })
    }
    measurements[[md]] <- meas
  }

  # groups and samples over all modes
  allmeas <- do.call(rbind, lapply(measurements, function(m) m[, c("Sample name", "Group name",
                                                                   "Sample type", "Group number")]))
  pages <- character(0)
  if (!is.null(allmeas) && nrow(allmeas) > 0) {
    grp <- unique(allmeas[, c("Group name", "Sample type", "Group number")])
    grp <- grp[!duplicated(grp$`Group name`), , drop = FALSE]
    grp <- grp[order(grp$`Group number`, grp$`Group name`, na.last = TRUE), , drop = FALSE]
    groups <- lapply(seq_len(nrow(grp)), function(i) as.list(grp[i, , drop = FALSE]))
    names(groups) <- grp$`Group name`
    smp <- unique(allmeas[, c("Sample name", "Group name")])
    smp <- smp[!duplicated(smp$`Sample name`), , drop = FALSE]
    smp <- smp[order(match(smp$`Group name`, grp$`Group name`), smp$`Sample name`), , drop = FALSE]
    samples <- lapply(seq_len(nrow(smp)), function(i) as.list(smp[i, , drop = FALSE]))
    names(samples) <- smp$`Sample name`

    signals <- list(
      rt = list(id = "rt", label = "Retention time [s]"),
      tic = list(id = "tic", label = "Total Ion Current"),
      rtcorr = list(id = "rtcorr", label = "Retention time (corrected) [s]"),
      rtdev = list(id = "rtdev", label = "Retention time deviation [s]"))
    if (!hasrtcorr) signals <- signals[c("rt", "tic")]

    dashboard_writejs(list(groups = groups, samples = samples,
                           project = gsub("_", " ", pth$projectname)),
                      file.path(datadir, "sampledata.js"))
    if (length(rtseries) > 0) {
      dashboard_writejs(list(rtseries = rtseries, signals = signals),
                        file.path(datadir, "rtseries.js"))
      pages <- c(pages, "tics", if (hasrtcorr) "rtcorrection")
    }
    if (length(eics) > 0) {
      eicsignals <- signals[intersect(c("rt", "rtcorr"), names(signals))]
      dashboard_writejs(list(eics = eics, lipids = lipids, eicsignals = eicsignals),
                        file.path(datadir, "eics.js"))
      pages <- c(pages, "iss")
    }
  }
  writeLines(pages, pagesfile)
  if (verbose) message("dashboard_export: pages ", paste(pages, collapse = ", "))
  invisible(pages)
}

#' Write the Dashboard
#'
#' Exports the data (`dashboard_export()`) and writes one html page per plot to
#' `Processing/Dashboard`, with the navigation bar of the other pages. The plots
#' (plotly) and their controls are in `.htmlconf/dashboard`.
#'
#' @param pth A list of paths inside the ENCORE sFSS.
#' @param force Passed to `dashboard_export()`.
#' @param verbose Print progress.
#'
#' @return The html files written (invisibly).
#' @export
writedashboard <- function(pth, force = FALSE, verbose = TRUE) {
  dashboard_export(pth, force = force, verbose = verbose)
  pages <- dashboard_pages(pth)
  outdir <- dashboard_dir(pth)
  # pages of an earlier run without data now
  old <- setdiff(dashboard_pagedefs()$file, pages$file)
  unlink(file.path(outdir, old))
  if (nrow(pages) == 0) return(invisible(character(0)))

  tpl <- read_file(file.path(pth$htmlconf, "dashboard", "page.html"))
  configs <- list(
    tics = list(title = "Total ion current", data = c("sampledata.js", "rtseries.js"),
                plot = list(id = "ticplot", dataset = "rtseries", signalinfo = "signals",
                            controls = c("mode", "groups", "colorby", "rt", "signals"),
                            signaloptions = c("tic", "rtdev"), signals = list("tic"),
                            rts = list("rt"), colorby = "grouped")),
    rtcorrection = list(title = "Retention time correction", data = c("sampledata.js", "rtseries.js"),
                        plot = list(id = "rtcplot", dataset = "rtseries", signalinfo = "signals",
                                    controls = c("mode", "groups", "colorby", "rt", "signals"),
                                    signaloptions = c("tic", "rtdev"), signals = list("tic", "rtdev"),
                                    rts = list("rt", "rtcorr"), colorby = "runorder")),
    iss = list(title = "Internal standards", data = c("sampledata.js", "eics.js"),
               plot = list(id = "isplot", dataset = "eics", signalinfo = "eicsignals",
                           lipidinfo = "lipids",
                           controls = c("mode", "groups", "colorby", "rt", "iss"),
                           rts = list("rt"), colorby = "grouped")))

  files <- character(0)
  for (i in seq_len(nrow(pages))) {
    cfg <- configs[[pages$page[i]]]
    htmlfile <- file.path(outdir, pages$file[i])
    relpth <- relativepaths(pth, htmlfile)
    header <- fillheaderblock(htmlfile, pth = pth, activate = c("Dashboard", pages$label[i]),
                              subject = paste("Dashboard", pages$label[i]))
    footer <- read_file(file.path(pth$htmlconf, "footer.html"))
    curyear <- format(Sys.Date(), "%Y")
    curyear <- if (curyear != "2024") paste0("-", curyear) else ""
    footer <- replacetag(footer, "YEAR", curyear, rmtags = TRUE, fromfile = FALSE)
    footer <- replacetag(footer, "THISFILE", file.path(pth$projectname, "Processing/Dashboard",
                                                       pages$file[i]),
                         rmtags = TRUE, fromfile = FALSE)
    datascripts <- paste0("<script src=\"Data/", cfg$data, "?v=",
                          format(Sys.time(), "%Y%m%d%H%M%S"), "\"></script>", collapse = "\n")
    body <- tpl
    body <- replacetag(body, "PLOTTITLE", cfg$title, rmtags = TRUE, fromfile = FALSE)
    body <- replacetag(body, "HTMLCONF", relpth$htmlconf, rmtags = TRUE, fromfile = FALSE)
    body <- replacetag(body, "DATASCRIPTS", datascripts, rmtags = TRUE, fromfile = FALSE)
    body <- replacetag(body, "PLOTCONFIG",
                       jsonlite::toJSON(c(cfg$plot, list(title = cfg$title)), auto_unbox = TRUE),
                       rmtags = TRUE, fromfile = FALSE)
    write_file(paste(header, body, footer, sep = "\n"), file = htmlfile)
    files <- c(files, htmlfile)
  }
  if (verbose) message("writedashboard: ", paste(basename(files), collapse = ", "))
  invisible(files)
}
