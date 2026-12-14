#' Plot Extracted Ion Chromatogram (EIC)
#'
#' This function plots the Extracted Ion Chromatogram (EIC) for a specified lipid index.
#'
#' @param EICs A list of Extracted Ion Chromatograms obtained with `getEICs()`.
#' @param idx An integer representing the index of the lipid for which to plot the EIC.
#' @param RT_delta A numeric value indicating the range around the maximum retention time to plot. Default is 50.
#' @param ttl A character string for the plot title. If NULL, a default title will be used. Default is NULL.
#' @param normalised A logical value indicating whether to normalize the intensities. Default is FALSE.
#' @param filters A list containing two sublists: `include` and `exclude`. 
#'   - `include`: Named elements specifying inclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the allowed values for that column. 
#'   Only samples matching these conditions will be included.
#'   - `exclude`: Named elements specifying exclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the excluded values for that column.
#'   Samples matching these conditions will be excluded.
#'
#' @return A plot of the Extracted Ion Chromatogram.
#' @export
#'
#' @examples
#' # Assuming EICs is a list obtained from getEICs()
#' # Draw the EIC for the first lipid without normalization
#' draw.eic(EICs, idx = 1)
#'
#' filters <- list(
#'   include = list(Group.Number = c(1, 2, 4), Scanmode = "RP_Neg"),
#'   exclude = list(Sample.Type = c("blank", "technical"), Sample.Name = "sample1")
#' )
#' # Draw the EIC for the second lipid, filtering certain samples
#' draw.eic(EICs, idx = 2, normalised = TRUE, filters = filters)

draw.eic <- function(EICs, idx, RT_delta = 50, ttl = NULL,
                     normalised = FALSE, filters = list()) {
  
  # Apply the filters to include only specified samples
  if (!is.null(filters$include)) {
    keep <- rep(TRUE, nrow(EICs$phenoData))
    for (filter_name in names(filters$include)) {
      keep <- keep & EICs$phenoData[[filter_name]] %in% filters$include[[filter_name]]
    }
    EICs$phenoData <- EICs$phenoData[keep, ]
    EICs$eics <- lapply(EICs$eics, function(eic) eic[keep])
    EICs$nsamples <- sum(keep)
  }
  
  # Apply the exclude filters to remove specified samples
  if (!is.null(filters$exclude)) {
    remove <- rep(FALSE, nrow(EICs$phenoData))
    for (exclude_name in names(filters$exclude)) {
      remove <- remove | EICs$phenoData[[exclude_name]] %in% filters$exclude[[exclude_name]]
    }
    EICs$phenoData <- EICs$phenoData[!remove, ]
    EICs$eics <- lapply(EICs$eics, function(eic) eic[!remove])
    EICs$nsamples <- sum(!remove)
  }
  
  # Determine the x-axis label based on whether retention time is corrected
  xlabel <- if (EICs$corrected) {
    "RT corrected [seconds]"
  } else {
    "Retention Time [seconds]"
  }
  
  # Determine the y-axis label and statistics type
  ylabel <- "Intensity"
  stat <- "RSD"
  if (EICs$processing == "statistics") {
    if (normalised && "ISintensities" %in% names(EICs)) {
      ylabel <- "Normalised Intensity"
      stat <- EICs$df$srt
    } else {
      stat <- ""
    }
  }
  
  # Define the classes and unique groups for coloring
  classes <- as.character(EICs$phenoData$class)
  unigroups <- unique(classes)
  
  # Assign colors to groups
  group_colors <- palette()[1:length(unigroups)]
  names(group_colors) <- unigroups
  
  # Set the plot title
  ttl <- if ("ttl" %in% names(EICs)) {
    EICs$ttl[idx]
  } else if (is.null(ttl)) {
    paste("EIC m/z =", EICs$mz[idx])
  } else {
    ttl[idx]
  }
  
  # Extract EIC data
  eic <- EICs$eics
  nsamples <- EICs$nsamples
  
  maxint <- 0
  # Determine the maximum retention time and intensity
  if (EICs$processing == "preprocessing") {
    maxrt <- 0
    for (sampidx in 1:nsamples) {
      testint <- max(eic[[idx]][[sampidx]][, 2], na.rm = TRUE)
      if (testint > maxint) {
        maxint <- testint
        maxrt <- eic[[idx]][[sampidx]][eic[[idx]][[sampidx]][, 2] == testint, 1]
      }
    }
  } else {
    maxrt <- EICs$RT[idx]
  }
  
  # Set the retention time range
  rtr <- if (is.null(RT_delta)) {
    EICs$rtr[idx, ]
  } else {
    c(max(maxrt - RT_delta, EICs$rtr[idx, 1]), min(maxrt + RT_delta, EICs$rtr[idx, 2]))
  }
  
  # Extract sample labels and normalization factors
  samplabs <- EICs$phenoData[,"Sample.Name"]
  
  # Calculate maximum intensity for normalization
  if (normalised) {
    # ISintensities <- if ("ISintensities" %in% names(EICs)) EICs$ISintensities[idx, samplabs] else NULL
    
    for (sampidx in 1:nsamples) {
      rtidx <- eic[[idx]][[sampidx]][, 1] > (maxrt - 5) &
        eic[[idx]][[sampidx]][, 1] < (maxrt + 5)
      ISintensity <- as.numeric(EICs$ISintensities[idx, sampidx])
      
      intensities <- eic[[idx]][[sampidx]][rtidx, 2] / ISintensity
      
      if (all(is.na(intensities))) {
        testint <- NA  # or set to another value such as 0
      } else {
        testint <- max(intensities, na.rm = TRUE)
      }
      
      # testint <- max(eic[[idx]][[sampidx]][rtidx, 2] / ISintensity, na.rm = TRUE)
      maxint <- max(testint, maxint, na.rm = TRUE)
    }
  } else {
    for (sampidx in 1:nsamples) {
      rtidx <- eic[[idx]][[sampidx]][, 1] > (maxrt - 5) & eic[[idx]][[sampidx]][, 1] < (maxrt + 5)
      testint <- max(eic[[idx]][[sampidx]][rtidx, 2], na.rm = TRUE)
      maxint <- max(testint, maxint, na.rm = TRUE)
    }
  }
  
  # Set plotting parameters
  par(fig = c(0, 0.7, 0, 1), mar = c(5, 4, 1, 1), xpd = TRUE, cex = 0.8)
  
  # Plot the EIC
  plot(0, 0, type = "n", xlim = rtr, ylim = c(0, maxint), lwd = 2,
       xlab = xlabel, ylab = ylabel, main = ttl)
  
  abline(v=EICs$RT[idx],col="gray", lwd = 2, lty=3, xpd = FALSE)
  
  # Add points to the plot
  for (sampidx in 1:nsamples) {
    #    rtidx <- eic[[idx]][[sampidx]][, 1] > rtr[1] & eic[[idx]][[sampidx]][, 1] < rtr[2]
    #    xdata <- eic[[idx]][[sampidx]][rtidx, 1]
    xdata <- eic[[idx]][[sampidx]][, 1]
    ydata <- if (normalised) {
      eic[[idx]][[sampidx]][, 2] / as.numeric(EICs$ISintensities[idx, sampidx])
      #      eic[[idx]][[sampidx]][rtidx, 2] / as.numeric(EICs$ISintensities[idx, sampidx])
    } else {
      eic[[idx]][[sampidx]][, 2]
      #      eic[[idx]][[sampidx]][rtidx, 2]
    }
    # scans without a centroid in the m/z range are 0 and drawn as 0 (not as a gap)
    # ydata[ydata > maxint] <- NA
    points(xdata, ydata, type = "l", col = group_colors[[classes[sampidx]]], lwd = 2, xpd = FALSE)
  }
  
  # Add bar plot of intensities if available
  if ("intensities" %in% names(EICs)) {
    cols <- group_colors[classes]
    par(fig = c(0.7, 1, 0, 0.5), mar = c(5, 4, 1, 3), xpd = TRUE, cex = 0.8, new = TRUE)
    plot.new()
    intensities <- if(normalised) {
      as.numeric(EICs$normalised[idx, samplabs])
    } else {
      as.numeric(EICs$intensities[idx, samplabs])
    }
    barttl <- if (EICs$processing != "statistics" &&
                  grepl("(IS)", EICs$name[idx])) {
      intensities_ok <- intensities[!is.na(intensities) & intensities > 0]
      sprintf("RSD = %0.1f%%", sd(intensities_ok) / mean(intensities_ok) * 100)
    } else if (normalised) {
      sprintf("%s = %0.5f", stat, EICs$df$df[idx, stat])
    } else {
      ""
    }
    barplot(intensities, col = cols, main = barttl, xlab = "Sample", ylab = ylabel)
  }
  
  # Add legend
  # mar: bottom, left, top, right
  par(fig = c(0.7, 1, 0, 1), mar = c(0, 0, 1, 1), xpd = TRUE, cex = 0.8, new = TRUE)
  plot.new()
  #legend("topleft", legend = gsub("_", " ", unigroups), col = group_colors[unigroups],
  #       lty = 1, cex = 0.8, bg = "transparent", lwd = 2)
  RTlabel <- if(EICs$processing == "preprocessing") "RT(db)" else "median(RT)"
  legend("topleft", 
         legend = c(gsub("_", " ", unigroups), RTlabel), 
         col = c(group_colors[unigroups], "gray"), 
         lty = c(rep(1, length(unigroups)), 3), 
         lwd = c(rep(2, length(unigroups)), 2), 
         cex = 0.8, 
         bg = "transparent")
  
}

#' Get Extracted Ion Chromatograms as a List
#'
#' This function retrieves and processes Extracted Ion Chromatograms (EICs) based on the provided parameters.
#' The filters argument allows inclusion and exclusion criteria to be specified for sample selection.
#' The chromatograms are extracted with `rawEICs()`: the intensities within the exact m/z range,
#' read from the data files.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param mode Measurement mode: "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param processing Processing stage: "preprocessing", "annotation", or "statistics".
#' @param corrected Boolean indicating whether to use corrected retention times.
#' @param mz_delta Tolerance for m/z extraction (m/z - mz_delta to m/z + mz_delta). Not used
#'   when `mz_ppm` is given.
#' @param mz_widen If not NULL: extract each lipid over the m/z range of the detected peaks of
#'   its xcms peak group, widened by this factor around its centre and at least the m/z of
#'   every detected peak +- `mz_ppm` ppm (`xcms_mzranges()`); needs `mz_ppm`.
#'   Default NULL: the same m/z range for every lipid (`mz_ppm` or `mz_delta`).
#' @param mz_ppm Tolerance for m/z extraction in ppm (m/z +- mz_ppm ppm), instead of `mz_delta`.
#'   With `mz_widen` the smallest margin and the range of lipids without a matching xcms peak
#'   group. Default NULL.
#' @param RT_deltacalc Tolerance for retention time extraction. If this range is larger than the scan range, the complete range is returned.
#' @param grouplabels Labels to select sample groups
#' @param filters A list containing two sublists: `include` and `exclude`. 
#'   - `include`: Named elements specifying inclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the allowed values for that column. 
#'   Only samples matching these conditions will be included.
#'   - `exclude`: Named elements specifying exclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the excluded values for that column.
#'   Samples matching these conditions will be excluded.
#' @param srt Statistic to use for the league table if processing is "statistics".
#' @param nlipids Number of top lipids to retrieve from the league table.
#' @param other Additional parameters for specific processing modes.
#' @param testmode if TRUE no ion chromatograms are extracted. Defaults to FALSE
#'
#' @return A list containing Extracted Ion Chromatograms.
#' @export
#'
#' @examples
#' filters <- list(
#'   include = list(Group.Number = c(1, 2, 4), Scanmode = "RP_Neg"),
#'   exclude = list(Sample.Type = c("blank", "technical"), Sample.Name = "sample1")
#' )
#' EICs <- getEICs(pth = your_pth, mode = "RP_Neg", processing = "preprocessing",
#'                 corrected = TRUE, mz_delta = 0.05, RT_deltacalc = NULL, filters = filters)
#' print(EICs)
getEICs <- function(pth, mode = NULL, processing = "preprocessing",
                    corrected = TRUE, mz_delta = 0.05, mz_widen = NULL, mz_ppm = NULL,
                    RT_deltacalc = NULL,
                    grouplabels = NULL,
                    filters = list(include = list(), exclude = list()),
                    srt = "p_value", nlipids = 10, other = NULL,
                    testmode = FALSE) {
  
  if(is.null(filters)) {
    filters = list(include = list(), exclude = list())
  }
  
  # Initialize the EICs list
  EICs <- list()
  EICs$processing <- processing
  
  # Retrieve list of components based on processing stage
  if (processing %in% c("statistics", "preprocessing", "annotation")) {
    if (processing == "statistics") {
      print(grouplabels)
      lipids <- read_comparison(grouplabels = grouplabels, top = nlipids, srt = srt)
      EICs$nlipids <- lipids$nlipids
      EICs$grouplabels <- unique(lipids$grouplabs)
      EICs$name <- lipids$df$name
      EICs$mz <- lipids$df$m.z
      EICs$RT <- lipids$df$RT
      EICs$mode <- lipids$df$mode
      print("read_comparison done")
    } else {
      lipids <- read_ISs(mode, pth, processing, other = other)
      if (processing == "preprocessing") {
        EICs$nlipids <- length(lipids$trait)
        EICs$grouplabels <- NULL
        EICs$name <- paste(lipids$trait, "(IS)")
        EICs$mz <- lipids$mz
        EICs$RT <- lipids$RT
      }
      if (processing == "annotation") {
        EICs$nISs <- lipids$nISs
        EICs$nlipids <- length(lipids$ISs$name)
        EICs$grouplabels <- unique(lipids$grouplabs)
        EICs$name <- lipids$ISs$name
        EICs$mz <- lipids$ISs$m.z
        EICs$RT <- lipids$ISs$RT
      }
      EICs$mode <- rep(mode, EICs$nlipids)
    }
    EICs$label <- EICs$name
  } else {
    lipids <- read_exportedpeaks(processing)
    EICs$nlipids <- lipids$nrow
    EICs$grouplabels <- unique(lipids$grouplabs)
    EICs$mz <- lipids$df$m.z
    EICs$RT <- lipids$df$RT
    EICs$label <- lipids$df$label
    EICs$name <- sprintf("mz%0.2fRT%s",EICs$mz, EICs$RT)
    EICs$mode <- lipids$df$mode
  }
  
  # Set up mz and RT ranges
  EICs$df <- lipids
  # m/z +- mz_ppm ppm (or +- mz_delta); with mz_widen replaced per mode by the m/z ranges of
  # the xcms peak groups
  if (!is.null(mz_widen) && is.null(mz_ppm)) stop("getEICs: mz_widen needs mz_ppm")
  if (!is.null(mz_ppm)) {
    EICs$mzr <- cbind(EICs$mz * (1 - mz_ppm / 1e6), EICs$mz * (1 + mz_ppm / 1e6))
  } else {
    EICs$mzr <- cbind(EICs$mz - mz_delta, EICs$mz + mz_delta)
  }
  if (!is.null(RT_deltacalc)) {
    EICs$rtr <- cbind(EICs$RT - RT_deltacalc, EICs$RT + RT_deltacalc)
  } else {
    # the full retention time range of each mode, filled in below
    EICs$rtr <- matrix(NA_real_, nrow = length(EICs$mz), ncol = 2)
  }
  
  # Extract the ion chromatograms
  EICs$eics <- NULL
  all_eics <- list()
  unique_modes <- unique(EICs$mode)
  
  for (mode in unique_modes) {
    xset <- loadxset(pth, mode, corrected)
    if (is.null(xset)) {
      stop(sprintf("getEICs: no preprocessing results for mode %s (lipids: %s); check the adduct and column of these lipids",
                   mode, paste(EICs$name[EICs$mode %in% mode], collapse = ", ")))
    }

    if (is.null(EICs$grouplabels)) {
      EICs$grouplabels <- unique(xset@phenoData$class)
    } else {
      filters$include$class <- if(!"class" %in% names(filters$include)) {
        EICs$grouplabels
      } else {
        intersect(filters$include$class,EICs$grouplabels)
      }
    }
    
    # Apply the include and exclude filters
    sample_indices <- 1:nrow(xset@phenoData)
    
    if (!is.null(filters$include)) {
      keep <- rep(TRUE, nrow(xset@phenoData))
      for (filter_name in names(filters$include)) {
        keep <- keep & xset@phenoData[[filter_name]] %in% filters$include[[filter_name]]
      }
      sample_indices <- which(keep)
    }
    
    if (!is.null(filters$exclude)) {
      remove <- rep(FALSE, nrow(xset@phenoData))
      for (exclude_name in names(filters$exclude)) {
        remove <- remove | xset@phenoData[[exclude_name]] %in% filters$exclude[[exclude_name]]
      }
      sample_indices <- setdiff(sample_indices, which(remove))
    }
    
    if (length(sample_indices) < length(EICs$grouplabels)) {
      sample_indices <- 1:length(xset@phenoData$class)
    }
    
    if (is.null(EICs$eics)) {
      EICs$nsamples <- length(sample_indices)
      EICs$eics <- rep(list(NULL), EICs$nlipids)
      EICs$group <- xset@phenoData$class[sample_indices]
      xset@phenoData$sampgroup <- paste(xset@phenoData$Sample.Name, xset@phenoData$class, sep = "_")
      EICs$phenoData <- xset@phenoData[sample_indices, ]
    }
    if ("Protein" %in% names(EICs$phenoData)) {
      EICs$protein <- EICs$phenoData$Protein
      names(EICs$protein) <- EICs$phenoData$Sample.Name
    }

    mode_indices <- which(mode == EICs$mode)
    if (!is.null(mz_widen)) {
      # peak groups exist only after grouping: without them (corrected = FALSE) use the final xcmsSet
      xg <- if (length(xset@groupidx) > 0) xset else loadxset(pth, mode, step = "fill")
      win <- xcms_mzranges(xg, EICs$mz[mode_indices], EICs$RT[mode_indices],
                           widen = mz_widen, mz_ppm = mz_ppm)
      EICs$mzr[mode_indices, ] <- as.matrix(win[, c("mzmin", "mzmax")])
      EICs$mzwindow <- rbind(EICs$mzwindow, cbind(name = EICs$name[mode_indices], win))
    }
    if(testmode == FALSE) {
      if (is.null(RT_deltacalc)) {
        EICs$rtr[mode_indices, ] <- rep(range(unlist(xset@rt$corrected[sample_indices])),
                                        each = length(mode_indices))
      }
      all_eics[[mode]] <- rawEICs(xset, mzrange = matrix(EICs$mzr[mode_indices, ], ncol = 2),
                                  rtrange = matrix(EICs$rtr[mode_indices, ], ncol = 2),
                                  sampleidx = sample_indices)

      # Reshape so first index is lipid and second index is sample
      j <- 1
      for (i in mode_indices) {
        for (k in 1:EICs$nsamples) {
          EICs$eics[[i]][[k]] <- all_eics[[mode]][[k]][[j]]
        }
        j <- j + 1
      }
    }
  }
  # Set plot titles
  if (EICs$processing == "preprocessing") {
    suffix <- "(db)"
  } else {
    suffix <- ""
  }
  
  EICs$ttl <- sprintf("%s m/z = %0.2f RT%s = %0.0f seconds %s",
                      EICs$label, EICs$mz, suffix, EICs$RT, modeformat(EICs$mode, 0))
  
  if (!is.null(EICs$mzwindow)) {
    message("getEICs: m/z ranges of the chromatograms")
    print(EICs$mzwindow, row.names = FALSE, digits = 8)
  }

  EICs <- EICs_addintensities(EICs)
  # "corrected" retention times only when the correction ran for every mode
  EICs$corrected <- corrected &&
    all(vapply(unique(EICs$mode), function(m) rtcorr_applied(pth, m), logical(1)))
  
  return(EICs)
}


#' Extract Ion Chromatograms from the Data Files of an xcmsSet
#'
#' For every sample the data file is read once (MS1 scans, without a profile matrix), and for
#' every m/z range the centroid intensities within that exact range are summed per scan
#' (`xcms::rawEIC()`). `xcms::getEIC()` takes them from the profile matrix instead: bins of
#' `profinfo(xset)$step` m/z (0.1 by default), so every range within one bin gives the same
#' chromatogram, and building the profile matrix makes it much slower.
#' The retention times are those of `xset@rt$corrected`, as in `xcms::getEIC()`: after retention
#' time correction if that was applied, otherwise the raw retention times.
#'
#' @param xset An `xcmsSet` with local file paths (see `loadxset()`).
#' @param mzrange Two-column matrix, one row per chromatogram: minimum and maximum m/z.
#' @param rtrange Two-column matrix with the retention time range [s] per chromatogram, or NULL
#'   for the full range.
#' @param sampleidx Indices of the samples in `xset`.
#'
#' @return A list with one element per sample (in the order of `sampleidx`), each a list with
#'   one two-column matrix (`rt`, `intensity`) per row of `mzrange`.
#' @export
#'
rawEICs <- function(xset, mzrange, rtrange = NULL,
                    sampleidx = seq_along(xset@filepaths)) {
  mzrange <- matrix(mzrange, ncol = 2)
  if (!is.null(rtrange)) rtrange <- matrix(rtrange, ncol = 2)
  lapply(sampleidx, function(i) {
    xr <- xcms::xcmsRaw(xset@filepaths[i], profstep = 0)
    rt <- xset@rt$corrected[[i]]
    if (length(rt) != length(xr@scantime)) {
      warning(sprintf("rawEICs: %s has %d MS1 scans and %d retention times in the xcmsSet; using the retention times of the file",
                      basename(xset@filepaths[i]), length(xr@scantime), length(rt)))
      rt <- xr@scantime
    }
    lapply(seq_len(nrow(mzrange)), function(j) {
      e <- xcms::rawEIC(xr, mzrange = mzrange[j, ])
      m <- cbind(rt = rt[e$scan], intensity = e$intensity)
      if (!is.null(rtrange)) {
        m <- m[m[, "rt"] >= rtrange[j, 1] & m[, "rt"] <= rtrange[j, 2], , drop = FALSE]
      }
      m
    })
  })
}

#' m/z Ranges of xcms Peak Groups for Extracted Ion Chromatograms
#'
#' For every m/z and retention time (as in MS_data: the median m/z and retention time of an
#' xcms peak group) the matching peak group of `xset` is looked up: the nearest group within
#' `mz_tol` and `rt_tol`. Its m/z range is that of its detected peaks (filled peaks have no m/z
#' range of their own): from the smallest `mzmin` to the largest `mzmax`, the m/z values of the
#' centroids the peaks were built from, over all samples. This range is widened by the factor
#' `widen` around its centre, and extended where needed to cover the m/z of every detected peak
#' +- `mz_ppm` ppm, so that a narrow range never becomes narrower than the mass accuracy.
#' Without a matching group, or with fewer than `min_peaks` detected peaks, the range is
#' m/z +- `mz_ppm` ppm.
#'
#' @param xset An `xcmsSet` with peak groups, or NULL (then every range is m/z +- `mz_ppm` ppm).
#' @param mz Numeric vector with the m/z values.
#' @param rt Numeric vector with the retention times [s].
#' @param widen Factor by which the m/z range of the detected peaks is widened. Default 1.5.
#' @param mz_ppm Half width in ppm: the smallest margin around the m/z of every detected peak,
#'   and the range m/z +- `mz_ppm` ppm when there is no matching group. Default 2.
#' @param mz_tol,rt_tol Largest difference in m/z and retention time [s] with the median of a
#'   peak group. Defaults 0.001 and 2.
#' @param min_peaks Fewest detected peaks for using the range of the group. Default 3.
#'
#' @return A data frame with one row per m/z: `mz`, `RT`, `mzmin`, `mzmax`, `ppm` (full width of
#'   the range), `group` (index in `xset@groups`, NA without a match), `peaks` (detected peaks of
#'   the group) and `source` ("xcms" or "mz_ppm").
#' @export
#'
xcms_mzranges <- function(xset, mz, rt, widen = 1.5, mz_ppm = 2,
                          mz_tol = 0.001, rt_tol = 2, min_peaks = 3) {
  grp <- if (!is.null(xset) && length(xset@groupidx) > 0) xset@groups else NULL
  out <- data.frame(mz = mz, RT = rt, mzmin = mz * (1 - mz_ppm / 1e6),
                    mzmax = mz * (1 + mz_ppm / 1e6),
                    ppm = NA_real_, group = NA_integer_, peaks = 0L, source = "mz_ppm")
  for (i in seq_along(mz)) {
    if (is.null(grp) || is.na(mz[i]) || is.na(rt[i])) next
    dmz <- abs(grp[, "mzmed"] - mz[i])
    drt <- abs(grp[, "rtmed"] - rt[i])
    ok <- which(dmz <= mz_tol & drt <= rt_tol)
    if (length(ok) == 0) next
    g <- ok[which.min(dmz[ok] / mz_tol + drt[ok] / rt_tol)]
    p <- setdiff(xset@groupidx[[g]], xset@filled)
    out$group[i] <- g
    out$peaks[i] <- length(p)
    if (length(p) < min_peaks) next
    lo <- min(xset@peaks[p, "mzmin"])
    hi <- max(xset@peaks[p, "mzmax"])
    centre <- (lo + hi) / 2
    half <- (hi - lo) / 2 * widen
    out$mzmin[i] <- min(centre - half, min(xset@peaks[p, "mz"]) * (1 - mz_ppm / 1e6))
    out$mzmax[i] <- max(centre + half, max(xset@peaks[p, "mz"]) * (1 + mz_ppm / 1e6))
    out$source[i] <- "xcms"
  }
  out$ppm <- (out$mzmax - out$mzmin) / out$mz * 1e6
  out
}

#' Add intensities from EICs$df to EICs
#'
#' @param EICs Extracted Ion Chromatograms as a list
#'
#' @return EICs with intensities added to the list
#' @export
#'
EICs_addintensities <- function(EICs) {
  # Define the list of intensity fields to check
  intensity_fields <- c("normalised", "intensities","ISintensities")
  
  tryCatch(
    {
      # Iterate over each intensity field and add it to EICs if present in EICs$df
      for (intensity in intensity_fields) {
        if (intensity %in% names(EICs$df)) {
          EICs[[intensity]] <- EICs$df[[intensity]][, EICs$phenoData$Sample.Name]
        }
      }
      if(length(intersect(intensity_fields,names(EICs))) == 2) {
        if("Protein" %in% names(EICs)) {
          # Ensure the column names match the names in the EICs$Protein vector
          common_cols <- intersect(names(EICs$ISintensities), names(EICs$Protein))
          # Both raw and normalised intensities in MS_data.xlsx are already 
          # divided by Protein. The mzXML (or mzML intensities are not 
          # therefore ISintensities must be adapted)
          # Divide the columns of EICs$ISintensities by the corresponding EICs$Protein
          for (col in common_cols) {
            EICs$ISintensities[[col]] <- EICs$ISintensities[[col]] * EICs$Protein[[col]]
          }
        }
      }
      return(EICs)
    },
    error = function(e) {
      # Handle errors gracefully by displaying a warning message
      message('WARNING: Could not add intensity fields to EICs')
      message('Intensities may not be present in EICs$df')
      return(EICs)
    }
  )
}
#' Create a peak group list from preprocessing results
#'
#' @param xsetfinal An `xcmsSet` object containing preprocessing results.
#' @param mode The measurement mode: "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#'
#' @return A data frame (`reporttab`) containing the peak list.
#' @export
#'
xsetreporttable <- function(xsetfinal, mode, pth) {
  
  R_reportfile <- file.path(pth$preprocessing$mode, paste0("reporttab_only_", mode, ".RData"))
  
  # Load the report file if it already exists
  if (file.exists(R_reportfile)) {
    load(R_reportfile)
  } else {
    
    options(digits = 15)
    options(max.print = 40000)
    xmlfiles <- xsetfinal@filepaths
    
    load(pth$logging)
    if (!("xcms" %in% names(logging))) {
      logging$xcms <- list()
    }
    logging <- startlogging3(pth, "xcms", mode, child = "s5_reporttab")
    
    options(stringsAsFactors = FALSE)
    
    # Read xsetfinal into a table
    reporttab <- peakTable(xsetfinal)
    metlincolnumber <- length(reporttab[1, ]) - length(xmlfiles)
    valuecols <- c((1:length(xmlfiles) + metlincolnumber))
    
    # Calculate neutral mass and Metlin URL
    Hydrogen <- 1.007825
    polarity <- strsplit(mode, "_")[[1]][2]
    if (polarity == "Pos") {
      neutralmass <- reporttab[,"mz"] - Hydrogen + 0.00055
    } else {
      neutralmass <- reporttab[,"mz"] + Hydrogen - 0.00055
    }
    ppm <- 3
    metlindiff <- ppm * reporttab[,"mz"] / 1000000
    metlinurl <- paste0("http://metlin.scripps.edu/metabo_list.php?mass_min=",
                        round(neutralmass - metlindiff, digits = 5),
                        "&mass_max=", round(neutralmass + metlindiff, digits = 5))
    
    colnames(reporttab)[1] <- "mzmed"
    colnames(reporttab)[4] <- "rtmed"
    
    if (length(xmlfiles) > 1) {
      reporttab <- cbind(name = 1:nrow(reporttab), reporttab[, 1:metlincolnumber],
                         metlin = metlinurl, reporttab[, valuecols])
    } else {
      reporttab <- cbind(name = 1:nrow(reporttab), reporttab[, 1:6], npeaks = 1,
                         metlin = metlinurl, reporttab[,"into"])
      colnames(reporttab)[ncol(reporttab)] <- rownames(xsetfinal@phenoData)[1]
      reporttab <- as.data.frame(reporttab)
      numcols <- c(2:7, ncol(reporttab))
      for (c in numcols) {
        reporttab[, c] <- as.numeric(reporttab[, c])
      }
    }
    
    # Convert RT to minutes and round values
    reporttab$rtmed <- round(reporttab$rtmed / 60, digits = 4)
    reporttab$rtmin <- round(reporttab$rtmin / 60, digits = 4)
    reporttab$rtmax <- round(reporttab$rtmax / 60, digits = 4)
    reporttab$mzmed <- round(reporttab$mzmed, digits = 5)
    reporttab$mzmin <- round(reporttab$mzmin, digits = 5)
    reporttab$mzmax <- round(reporttab$mzmax, digits = 5)
    
    cat("Report table completed; number of peak groups:", nrow(reporttab), "\n")
    
    # Save peak group list before identification
    file.beforeident <- file.path(pth$preprocessing$mode, paste0("peakgrouplist_", mode, ".txt"))
    write.table(reporttab, file = file.beforeident, quote = FALSE, row.names = FALSE, col.names = TRUE, sep = "\t")
    
    file.formatlab <- file.path(pth$Annotation, paste0("peakgrouplist_", mode, ".txt"))
    write.table(reporttab, file = file.formatlab, quote = FALSE, row.names = FALSE, col.names = TRUE, sep = "\t")
    
    cat("Processing done\n")
    
    logging$xcms[[mode]]$npeaks <- nrow(reporttab)
    
    if (!("npeaks" %in% names(logging$xcms))) {
      logging$xcms$npeaks <- 0
    }
    logging$xcms$npeaks <- logging$xcms$npeaks + logging$xcms[[mode]]$npeaks
    
    stoplogging3(pth, "xcms", mode, child = "s5_reporttab", logging = logging)
    
    save(reporttab, file = R_reportfile)
  }
  
  return(reporttab)
}




#' Draw Retention Time Correction Plot
#'
#' This function plots the deviation of retention times before and after correction for each sample.
#'
#' @param xset `xcmsSet` object containing data before RT correction.
#' @param xset2 `xcmsSet` object containing data after RT correction.
#'
#' @return None. This function produces a plot as a side effect.
#' @export
#'
draw.retcorplot <- function(xset, xset2) {
  # Extract sample classes and unique groups
  sample_classes <- xset@phenoData$class
  unique_groups <- unique(sample_classes)
  
  # Define colors for each group
  group_colors <- palette()[1:length(unique_groups)]
  names(group_colors) <- unique_groups
  
  # Extract retention times before and after correction
  rt_before <- xset@rt$corrected
  rt_after <- xset2@rt$corrected
  rt_range <- range(unlist(rt_after))
  
  # Calculate retention time deviations
  rt_deviations <- lapply(seq_along(rt_before), function(i) {
    round(rt_before[[i]] - rt_after[[i]], 2)
  })
  deviation_range <- range(unlist(rt_deviations))
  
  # Plot settings
  par(fig = c(0, 0.7, 0, 1), mar = c(5, 4, 1, 1), xpd = TRUE, cex = 0.8)
  
  # Plot the retention time deviations
  plot(0, 0, type = "n", xlim = rt_range, ylim = deviation_range, lwd = 2,
       xlab = "Retention Time [seconds]", ylab = "Retention Time Deviation [seconds]")
  
  for (i in seq_along(sample_classes)) {
    points(rt_after[[i]], rt_deviations[[i]], type = "l", col = group_colors[sample_classes[i]])
  }
  
  # Add legend
  par(fig = c(0.7, 1, 0, 1), mar = c(0, 0, 1, 1), xpd = TRUE, cex = 0.8, new = TRUE)
  plot.new()
  legend("topleft", legend = unique_groups, col = group_colors, lty = 1, cex = 0.8, bg = "transparent", lwd = 2)
}

#' Read Phenodata
#'
#' This function reads all sample lists from a specified directory into one big data frame and matches it to the provided data.
#'
#' @param metadir Directory containing the sample lists in CSV format.
#' @param data A vector of basenames, an `xcmsSet` object, or a list of XML files.
#' @param mode Measurement mode ("NP_Neg", "NP_Pos", "RP_Neg", "RP_Pos").
#' @param type Type of data provided: "basenames" (default), "xset" (for `xcmsSet` object), or "xmlfiles" (list of XML files).
#'
#' @return A data frame containing the phenodata.
#' @export
#'
readphenodata <- function(metadir, data, mode, type = "basenames") {
  # Determine basenames based on the type of input data
  if (type == "xmlfiles") {
    basenames <- sub("\\.(mzML|mzXML)$", "", basename(data), ignore.case = TRUE)
  } else if (type == "xset") {
    basenames <- rownames(data@phenoData)
  } else {
    basenames <- data
  }
  
  # Read all sample lists into one big data frame
  sample_lists <- list.files(metadir, full.names = TRUE, pattern = "*.csv")
  df <- do.call(rbind, lapply(sample_lists, read.csv, header = TRUE, sep = ","))
  
  # Match to basenames (filenames without path or extension)
  pd <- df[df$Mode == mode & df$File.Name %in% basenames, ]
  
  # Add sample name and sample group columns
  pd$sample_name <- pd$File.Name
  pd$sample_group <- pd$Comment
  
  # Check if all match
  all_match <- all(pd$File.Name == basenames)
  
  if (!all_match) {
    warning("Not all file names in the phenodata match the provided basenames.")
  }
  
  return(pd)
}
#' Make EIC Plot PNG Images
#'
#' This function generates EIC (Extracted Ion Chromatograms) plot PNG images in an output directory.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param mode Measurement mode: "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param processing Processing step: "preprocessing", "annotation", or "statistics". Default is "preprocessing".
#' @param outdir Directory name for storing the EIC PNG images. Default is "EICs".
#' @param force Logical. If TRUE, recalculate EICs and overwrite images if they already exist. Default is FALSE.
#' @param forceimg Logical. If TRUE, overwrite images if they already exist. Default is FALSE.
#' @param srt Statistic to use for the league table if processing is "statistics". Default is "p_value".
#' @param grouplabels Selected sample groups. Default is NULL.
#' @param nlipids Number of top lipids to get EICs for from the league table. Default is 10.
#' @param stat Statistic to use. Default is "p_value".
#' @param mz_delta Extract between mz - mz_delta and mz + mz_delta. Default is 0.05. Not used when mz_ppm is given.
#' @param mz_widen If not NULL: extract over the m/z range of the detected peaks of the lipid's xcms peak group, widened by this factor and at least every peak's m/z +- mz_ppm ppm (see `xcms_mzranges()`); needs mz_ppm. Default is NULL.
#' @param mz_ppm Extract between m/z +- mz_ppm ppm instead of mz_delta; with mz_widen the smallest margin and the range of lipids without a matching xcms peak group. Default is NULL.
#' @param RT_delta Plot between RT - RT_delta and RT + RT_delta. Default is 25.
#' @param RT_deltacalc Calculate between RT - RT_delta and RT + RT_delta. Default is NULL (full RT range).
#' @param corrected Logical. Use corrected retention times if TRUE. Default is TRUE.
#' @param normalised Logical. Normalise the intensities if TRUE. Default is FALSE.
#' @param other Additional parameters. Default is NULL.
#' @param filters A list containing two sublists: `include` and `exclude`. 
#'   - `include`: Named elements specifying inclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the allowed values for that column. 
#'   Only samples matching these conditions will be included.
#'   - `exclude`: Named elements specifying exclusion criteria.
#'   The list should contain named elements corresponding to column names in `phenoData`, where the values are the excluded values for that column.
#'   Samples matching these conditions will be excluded.
#'
#' @return Extracted Ion Chromatograms as a list.
#' @export
#'
makeEICplots <- function(pth, mode, processing = "preprocessing",
                         outdir = "EICs", force = FALSE, forceimg = FALSE,
                         srt = "p_value", grouplabels = NULL,
                         nlipids = 10, stat = "p_value", mz_delta = 0.05, mz_widen = NULL, mz_ppm = NULL,
                         RT_delta = 25, RT_deltacalc =NULL,
                         corrected = TRUE, normalised = FALSE,
                         filters = list(include = list(), exclude = list()),
                         other = NULL, exported_peaks = NULL) {
  
  # Load logging data
  load(pth$logging)
  
  # adapt calculation interval to plotting interval if it is smaller thean plotting interval
  if(!is.null(RT_deltacalc) && RT_deltacalc<max(25,RT_delta)) {
    RT_deltacalc <- max(25,RT_delta)
  }
  
  resultsdir <- pth[[processing]]$results
  if (processing == "statistics") {
    # not in Sharing/Statistics with the statistics output, but next to the pages
    resultsdir <- pth$statistics$pages
  }
  if(is.null(mode)) {
    print("****#")
    print(exported_peaks)
    tbl <- read_exportedpeaks(exported_peaks)
    print(tbl)
    mode <- unique(tbl$df$mode)
    outfile <- paste(setdir(resultsdir, mode), "/EICs_", outdir, ".Rdata", sep = "")
    #outfile <- paste(setdir(resultsdir, mode), "/EICs_",
    #                 sub(pattern = "(.*)\\..*$", replacement = "\\1",
    #                     basename(exported_peaks)), ".Rdata", sep = "")
  } else {
    outfile <- paste(setdir(resultsdir, mode), "/EICs_", mode, ".Rdata", sep = "")
  }
  outpth <- tolower(outdir)
  
  
  # Load or create EICs
  if (file.exists(outfile) && !force) {
    print("*****")
    print(outfile)
    load(outfile)
  } else {
    logging <- startlogging3(pth, processing, outpth, mode)
    # calculate EICs
    if(is.null(exported_peaks)) {
      if (processing == "statistics") {
        print(grouplabels)
        EICs <- getEICs(pth, processing = processing, corrected = corrected,
                        grouplabels = grouplabels, 
                        srt = srt, mz_delta = mz_delta, mz_widen = mz_widen, mz_ppm = mz_ppm, RT_delta = RT_deltacalc, nlipids = nlipids,
                        filters = filters)
      } else if (processing %in% c("preprocessing","annotation")) {
        EICs <- getEICs(pth, mode = mode, processing = processing, corrected = corrected,
                        mz_delta = mz_delta, mz_widen = mz_widen, mz_ppm = mz_ppm, 
                        RT_delta = RT_deltacalc, other = other,
                        filters = filters)
      }
    } else {
      EICs <- getEICs(pth, processing = exported_peaks, corrected = corrected,
                      mz_delta = mz_delta, mz_widen = mz_widen, mz_ppm = mz_ppm, 
                      RT_delta = RT_deltacalc,
                      filters = filters)
    }
    
    if (is.null(EICs)) {
      warning("No EICs found. Returning NULL.")
      return(NULL)
    }
    save(EICs, file = outfile)
  }
  
  modedir <- setdir(setdir(resultsdir, mode), outdir)
  
  # Prepare filenames for EICs
  EICs$file <- paste(gsub("\\W+", "", EICs$name), ".png", sep = "")
  if ("nISs" %in% names(EICs) && EICs$nISs < EICs$nlipids) {
    setdir(setdir(resultsdir, mode), "EICs")
    filenames <- paste(resultsdir, mode, c(rep("ISs", EICs$nISs), rep("EICs", EICs$nlipids - EICs$nISs)), EICs$file, sep = "/")
  } else {
    filenames <- paste(modedir, EICs$file, sep = "/")
  }
  
  nEICs <- length(EICs$name)
  print(filters)
  # Create and save EIC plots
  for (i in 1:nEICs) {
    
    if (!file.exists(filenames[i]) || force || forceimg) {
      print(sprintf("%s - %d",filenames[i],as.numeric(!file.exists(filenames[i]) || force || forceimg)))
      png(file = filenames[i], width = 29.21, height = 12.09, units = "cm", res = 200)
      # plot EIC
      draw.eic(EICs, i, RT_delta = RT_delta, normalised = normalised,
               filters = filters)
      dev.off()
    }
  }
  
  if(!is.null(EICs$df$png)) {
    if(file.exists(EICs$df$png)) {
      slidedir <- setdir(modedir,"slides")
      file.copy(EICs$df$png, slidedir, overwrite = TRUE )
    }
  }
  # Finalize logging if necessary
  if (!("duration" %in% names(logging[[processing]][[outpth]][[mode]]))) {
    stoplogging3(pth, processing, outpth, mode, logging = logging)
  }
  
  return(EICs)
}


#' Whether Retention Time Correction Ran for a Mode
#'
#' Read from the logging (`logging$xcms[[mode]]$rtcorr`, written by
#' `runmodifiedxcms()`); TRUE when it was not recorded.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param mode Measurement mode: "NP_Neg", "NP_Pos", "RP_Neg" or "RP_Pos".
#'
#' @return TRUE or FALSE.
#' @noRd
rtcorr_applied <- function(pth, mode) {
  if (is.null(pth$logging) || !file.exists(pth$logging)) return(TRUE)
  load(pth$logging)
  !isFALSE(logging$xcms[[mode]]$rtcorr)
}

#' Make Retention Time Correction PNG Image
#'
#' This function creates a retention time correction plot and saves it as a PNG image in the preprocessing results mode directory.
#' If a PowerPoint file handle is provided, it also adds this plot to a new slide in the presentation.
#'
#' @param mode Measurement mode: "NP_Neg", "NP_Pos", "RP_Neg" or "RP_Pos".
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param pptx Open PowerPoint file handle. If not NULL, a new slide with this plot will be added to the corresponding presentation.
#'
#' @return Nothing.
#' @export
#'
makeretcorplot <- function(mode, pth, pptx = NULL) {
  retcorfile <- paste0(pth$preprocessing$mode, "/RTplot", mode, ".png")

  # no plot (and no slide) when retention time correction was switched off
  if (!file.exists(retcorfile) && rtcorr_applied(pth, mode)) {
    xset <- loadxset(pth, mode = mode, corrected = FALSE)
    xset2 <- loadxset(pth, mode = mode, corrected = TRUE)
    
    if (!is.null(xset) && !is.null(xset2)) {
      # Create Retention Time Correction Plot
      png(file = retcorfile, width = 29.21, height = 12.09, units = "cm", res = 600)
      draw.retcorplot(xset, xset2)
      dev.off()
    }
  }
  
  if (!is.null(pptx) && file.exists(retcorfile)) {
    # Adjust mode for slide title
    mode_title <- gsub("_Neg", "-", mode)
    mode_title <- gsub("_Pos", "+", mode)
    
    pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
    pptx <- ph_with(x = pptx, value = paste("Retention Time Deviation", mode_title, sep = " "), location = ph_location_type(type = "title"))
    pptx <- ph_with(x = pptx, external_img(retcorfile), location = ph_location_type(type = "body"), use_loc_size = TRUE)
  }
}

#' Draw LCMS Peak
#'
#' This function draws the LCMS peak and saves it as a PNG image. Optionally, it adds the image to a PowerPoint slide.
#'
#' @param peak_label A label for the peak.
#' @param peak_mz The mass/charge ratio of the peak.
#' @param mode The measurement mode: "NP_Pos", "NP_Neg", "RP_Pos", or "RP_Neg".
#' @param peak_RT Retention time(s) of the peak. Can be a single value or a range.
#' @param mz_delta The m/z delta for plotting.
#' @param RT_delta The RT delta for plotting.
#' @param groupcolors Logical, whether to color by group.
#' @param neutral Logical, whether to neutralize the peak.
#' @param pptx An open PowerPoint file handle. If provided, a new slide with this plot will be added.
#' @param ignore A vector of sample groups to ignore.
#' @param adduct The adduct type: "H" or "NH4".
#'
#' @return The extracted chromatogram as a list.
#' @export
#'
draw.lcmspeak <- function(peak_label = "", peak_mz = NULL, mode = "NP_Pos", peak_RT = c(-Inf, Inf),
                          mz_delta = 0.01, RT_delta = 25, groupcolors = TRUE, neutral = TRUE,
                          pptx = NULL, ignore = NULL, adduct = 'H') {
  
  # Determine the adduct mass
  Hydrogen <- if (adduct == 'NH4') 18.034374 else 1.007825
  
  # Adjust peak_mz for neutral peaks
  polarity <- strsplit(mode, "_")[[1]][2]
  if (neutral) {
    peak_mz <- if (polarity == "Pos") peak_mz + Hydrogen - 0.00055 else peak_mz - Hydrogen + 0.00055
  }
  
  pth <- setpaths(mode)
  rawname <- paste0(pth$preprocessing$mode, "/raw_data", mode, ".Rdata")
  load(rawname)
  
  load(paste0(pth$preprocessing$mode, "/xsetfinal_only_", mode, ".Rdata"))
  
  mzr <- c(-mz_delta, mz_delta) + peak_mz
  rtr <- if (length(peak_RT) == 1) c(-RT_delta, RT_delta) + peak_RT else peak_RT
  
  peak_label <- if (nchar(peak_label) > 0) paste(peak_label, ": ", sep = "") else peak_label
  fname <- if (length(peak_RT) == 1) {
    gsub("\\W+", "", paste(peak_label, sprintf("RT%0.3fmz%0.3f", peak_RT, peak_mz)))
  } else {
    gsub("\\W+", "", paste(peak_label, sprintf("fmz%0.3f", peak_mz)))
  }
  peakfile <- paste0(pth$preprocessing$results, "/", mode, fname, ".png")
  
  if (!file.exists(peakfile)) {
    chr_raw <- xcms::chromatogram(raw_data, mz = mzr, rt = rtr)
    if (all(is.infinite(rtr))) {
      rtr <- c(round(min(unlist(lapply(lapply(chr_raw, rtime), min)))),
               round(max(unlist(lapply(lapply(chr_raw, rtime), max)))))
    }
    peak_title <- paste(peak_label, "m/z =", mzr[1], "-", mzr[2])
    
    if (!is.null(ignore)) {
      idx <- !chr_raw$sample_group %in% ignore
      chr_raw <- chr_raw[, idx]
    }
    
    unigroups <- if (groupcolors) unique(chr_raw$sample_group) else unique(chr_raw$sample_name)
    ngroups <- length(unigroups)
    
    group_colors <- setNames(palette()[1:ngroups], unigroups)
    
    # Create Overlay TICs Plot
    png(file = peakfile, width = 29.21, height = 12.09, units = "cm", res = 600)
    par(fig = c(0, 0.7, 0, 1), mar = c(5, 4, 1, 1), xpd = TRUE, cex = 0.8)
    plot(chr_raw, col = group_colors[chr_raw$sample_group], main = peak_title, lwd = 2)
    par(fig = c(0.7, 1, 0, 1), mar = c(0, 0, 1, 1), xpd = TRUE, cex = 0.8, new = TRUE)
    plot.new()
    legend("topleft", legend = unigroups, col = group_colors, lty = 1, cex = 0.8, bg = "transparent", lwd = 2)
    dev.off()
  } else {
    chr_raw <- NULL
  }
  
  if (!is.null(pptx) && file.exists(peakfile)) {
    mode <- gsub("_Neg", "-", mode)
    mode <- gsub("_Pos", "+", mode)
    pptx <- add_slide(pptx, layout = "Title and Content", master = "Office Theme")
    pptx <- ph_with(x = pptx, value = paste(peak_label, mode, sep = " "), location = ph_location_type(type = "title"))
    pptx <- ph_with(x = pptx, external_img(peakfile), location = ph_location_type(type = "body"), use_loc_size = TRUE)
  }
  
  return(chr_raw)
}
#' Safe Fill Peaks
#'
#' This function attempts to fill peaks in parallel. If it fails, it tries serially. If that also fails, it skips the fill peaks step.
#'
#' @param xset3 The preprocessing results structure before fill peaks.
#'
#' @return A list containing the logging information and the preprocessing results structure after fill peaks.
#' @export
#'
safe_fillpeaks <- function(xset3) {
  log <- list()
  log$tstart <- Sys.time()
  log$parallel <- "Parallel"
  
  tryCatch({
    xsetfinal <- fillPeaks(xset3)
    log$tend <- Sys.time()
    log$duration <- difftime(log$tend, log$tstart)
    return(list("xsetfinal" = xsetfinal, "log" = log))
  },
  error = function(e) {
    message('WARNING: Could not create FILL PEAKS in parallel mode. Switching to serial.')
    message('This can take considerable time.')
    log$parallel <- "Serial"
    bppars <- bpparam()
    
    tryCatch({
      register(SerialParam(), default = TRUE)
      xsetfinal <- fillPeaks(xset3)
      register(bppars, default = TRUE)
      log$tend <- Sys.time()
      log$duration <- difftime(log$tend, log$tstart)
      return(list("xsetfinal" = xsetfinal, "log" = log))
    },
    error = function(e) {
      message('WARNING: Could not create FILL PEAKS in either parallel or serial mode. Skipping.')
      log$parallel <- "Skipped"
      xsetfinal <- xset3
      log$tend <- Sys.time()
      log$duration <- difftime(log$tend, log$tstart)
      register(bppars, default = TRUE)
      return(list("xsetfinal" = xsetfinal, "log" = log))
    }
    )
  }
  )
}

#' Set phenoData for xcmsSet Object from Sample List
#'
#' This function updates the `phenoData` slot of an `xcmsSet` object by adding columns from a given `samplelist` dataframe.
#' The function ensures that only rows in the `samplelist` where `File.Name` matches the row names of the `phenoData` slot are included.
#' Existing columns in the `phenoData` slot are preserved.
#'
#' @param xset An `xcmsSet` object whose `phenoData` slot is to be updated.
#' @param samplelist A dataframe containing the sample information. It must include the following columns:
#'                   "Sample.Type", "Sample.ID", "Sample.Name", "Protein",
#'                   "Group.Number", "Group.Name", "Mode", "File.Name"
#' 
#' @return The updated `xcmsSet` object with the `phenoData` slot modified to include the columns from the `samplelist`.
#' 
#' @examples
#' \dontrun{
#' xset <- setPhenoDataFromSampleList(xset, samplelist)
#' }
#' 
#' @export
setPhenoDataFromSampleList <- function(xset, samplelist) {
  # Ensure the samplelist has the required columns
  required_cols <- c("Sample.Type", "Sample.ID", "Sample.Name", "Protein",
                     "Group.Number", "Group.Name", "Mode", "File.Name")
  
  if (!all(required_cols %in% colnames(samplelist))) {
    stop("Samplelist does not contain all required columns")
  }
  
  # Filter samplelist to only include rows that match the rownames of xset@phenoData
  matching_files <- rownames(phenoData(xset))
  filtered_samplelist <- samplelist[samplelist$File.Name %in% matching_files, ]
  
  # Ensure the order matches
  filtered_samplelist <- filtered_samplelist[match(matching_files, filtered_samplelist$File.Name), ]
  
  # Extract the existing phenoData
  existing_phenoData <- phenoData(xset)
  
  # Combine existing phenoData with filtered samplelist (excluding File.Name)
  combined_phenoData <- cbind(existing_phenoData, filtered_samplelist[, !(colnames(filtered_samplelist) %in% "File.Name")])
  
  combined_phenoData %>% mutate(across(where(is.factor), as.character)) -> combined_phenoData
  
  # Set the new phenoData
  phenoData(xset) <- combined_phenoData
  
  # Set the new phenoData
  #  phenoData(xset) <- combined_phenoData
  
  return(xset)
}


#' Add phenotype information (phenoData) to xcmsSet data object
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access
#' @param xset xcmsSet data object 
#' @param samplelist list of all measurements in all modes
#' @param vars columns from samplelist to include in phenoData
#'
#' @return phenoData dataframe with phenodata in correct sample order
#' @export
#'
#' @examples 
#' xset@phenoData <- xsetsetpheno(pth,xset,samplelist)
xsetsetpheno <- function(pth,xset,samplelist,vars = c("Sample.Type", "Sample.ID", "Sample.Name", "Protein",
                                                      "Group.Number", "Group.Name", "Mode")) {
  x <- xset@phenoData
  x$id <- 1:nrow(x)
  out <- merge(x,samplelist,by.x=0,by.y="File")
  out <- out[order(out$id), ]
  
  for(var in vars) {
    if(var %in% colnames(out)) {
      x[[var]] <- out[[var]]
    }
  }
  return(x)
}


#' File of a Saved xcmsSet Data Object
#'
#' Returns the file in which the preprocessing saves the `xcmsSet` data object of one step.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param mode Measurement mode, one of "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param step Preprocessing step: "findpeaks" (peak detection), "retcor" (retention time
#'        correction), "group" (peak grouping) or "fill" (peak filling, the final result).
#'
#' @return The file path.
#' @export
#'
xsetfile <- function(pth, mode, step = c("findpeaks", "retcor", "group", "fill")) {
  step <- match.arg(step)
  prefix <- c(findpeaks = "xset_only_", retcor = "xset2_", group = "xset3_only_",
              fill = "xsetfinal_only_")[[step]]
  file.path(pth$preprocessing$results, mode, paste0(prefix, mode, ".Rdata"))
}

#' Is the Preprocessing Finished for Every Mode?
#'
#' The preprocessing of a mode is finished when its final `xcmsSet` (`xsetfile(pth, mode,
#' "fill")`) exists. Checked per mode, so other files under `Processing/PreProcessing` (a copy
#' of a results directory, a mode that is not in the sample lists) do not count.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param modes Character vector with the measurement modes of the (filtered) sample lists.
#' @param verbose Logical, if TRUE report the modes that are not finished.
#'
#' @return TRUE when the preprocessing of all `modes` is finished, otherwise FALSE.
#' @export
#'
xcms_finished <- function(pth, modes, verbose = FALSE) {
  done <- file.exists(vapply(modes, function(m) xsetfile(pth, m, "fill"), character(1)))
  if (verbose && !all(done)) {
    message("Preprocessing not finished for: ", paste(modes[!done], collapse = ", "))
  }
  all(done)
}

#' Make the mzML File Paths of an xcmsSet Local
#'
#' An `xcmsSet` data object stores the absolute paths of its mzML/mzXML files, as they were on
#' the machine and in the directory where it was made. The files always lie in `Data/Processed`
#' of the project, so the part after `Data/Processed/` is kept and put after `Data/Processed` of
#' this project. The name and location of the project directory therefore do not matter.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param paths Character vector with the stored file paths.
#'
#' @return Character vector with the file paths in this project. Gives a warning for files that
#'         do not exist (they are only needed for steps that read the data again).
#' @export
#'
localmzpaths <- function(pth, paths) {
  datadir <- "^.*[/\\\\]Data[/\\\\]Processed[/\\\\]"
  inside <- grepl(datadir, paths, perl = TRUE)
  if (!all(inside)) {
    stop("localmzpaths(): file path(s) not inside Data/Processed: ",
         paste(head(paths[!inside], 3), collapse = ", "))
  }
  relative <- gsub("\\\\", "/", sub(datadir, "", paths, perl = TRUE))
  local <- paste(pth$data$processed, relative, sep = "/")
  missing <- !file.exists(local)
  if (any(missing)) {
    warning(sum(missing), " of ", length(local), " data files not found, e.g. ", local[missing][1])
  }
  local
}

#' Load xcmsSet Data Object with Correct Absolute Filepaths
#'
#' This function loads an `xcmsSet` data object saved by the preprocessing, and makes the file
#' paths of its data files local with `localmzpaths()`.
#'
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#'        This list should contain `data$processed` and `preprocessing$results` fields.
#' @param mode Measurement mode, one of "NP_Neg", "NP_Pos", "RP_Neg", or "RP_Pos".
#' @param corrected Logical, if TRUE loads the data after the last preprocessing step (peak filling with corrected RT).
#'        If FALSE, loads the data after the first preprocessing step (peak detection with original RT).
#'        Not used when `step` is given.
#' @param step Preprocessing step, see `xsetfile()`; by default "fill" when `corrected` is TRUE,
#'        otherwise "findpeaks".
#'
#' @return An `xcmsSet` data object with updated file paths, or NULL if the specified file does not exist.
#' @export
#'
loadxset <- function(pth, mode, corrected = TRUE, step = if (corrected) "fill" else "findpeaks") {
  file <- xsetfile(pth, mode, step)
  if (!file.exists(file)) {
    return(NULL)
  }
  # each file holds one object (xset, xset2, xset3 or xsetfinal)
  env <- new.env()
  objname <- load(file, envir = env)
  xs <- get(objname[1], envir = env)
  xs@filepaths <- localmzpaths(pth, xs@filepaths)
  xs
}


#' Remove Duplicate Peaks in xcmsSet Data Object
#'
#' This function removes duplicate peaks from an `xcmsSet` data object. Peaks are considered duplicates if
#' they fall within specified mz and RT distance thresholds. Specifically, peak1 and peak2 are duplicates when:
#' - (mzpeak1 - mz.abs) < mzpeak2 < (mzpeak1 + mz.abs)
#' - AND (rtpeak1 - rt.abs) < rtpeak2 < (rtpeak1 + rt.abs)
#' - OR vice versa
#'
#' @param object `xcmsSet` data object containing peak information.
#' @param mz.abs Numeric, the absolute mz distance threshold to consider peaks as duplicates.
#' @param rt.abs Numeric, the absolute RT distance threshold to consider peaks as duplicates.
#'
#' @return `xcmsSet` data object with duplicate peaks removed.
#' @export
#'
deDuper <- function(object, mz.abs = 0.1, rt.abs = 2) {
  # require(xcms)
  
  mzdiff = 0
  
  # Extract peaks matrix from the xcmsSet object
  peaks.mat <- object@peaks
  
  # Compute mz and rt ranges
  mz.min <- peaks.mat[, "mz"] - mz.abs
  mz.max <- peaks.mat[, "mz"] + mz.abs
  rt.min <- peaks.mat[, "rt"] - rt.abs
  rt.max <- peaks.mat[, "rt"] + rt.abs
  
  peaks.mat.out <- NULL
  # Get unique sample indices
  samples <- unique(peaks.mat[,"sample"])
  
  # Print progress message
  cat("Duplicate peak removal; % complete: ")
  percplus <- -1
  
  for (i in seq_along(samples)) {
    # Calculate progress percentage
    perc <- round(i / length(samples) * 100)
    if (perc %% 10 == 0 && perc != percplus) {
      cat(perc, " ")
    }
    percplus <- perc
    
    # Subset peaks for the current sample
    peaks.mat.i <- peaks.mat[which(peaks.mat[, "sample"] == i), , drop = FALSE]
    mz.min.i <- mz.min[which(peaks.mat[, "sample"] == i)]
    mz.max.i <- mz.max[which(peaks.mat[, "sample"] == i)]
    rt.min.i <- rt.min[which(peaks.mat[, "sample"] == i)]
    rt.max.i <- rt.max[which(peaks.mat[, "sample"] == i)]
    
    # Order peaks by intensity
    uorder.i <- order(peaks.mat.i[, "into"], decreasing = TRUE)
    
    # Identify unique peaks based on mz and rt ranges
    uindex.i <- xcms:::rectUnique(cbind(mzmin = mz.min.i, mzmax = mz.max.i, rtmin = rt.min.i, rtmax = rt.max.i), uorder.i, mzdiff = 0)
    
    # Subset unique peaks and add to the output matrix
    peaks.mat.i <- peaks.mat.i[uindex.i, , drop = FALSE]
    peaks.mat.out <- rbind(peaks.mat.out, peaks.mat.i)
  }
  
  cat("\n")
  
  # Update the peaks in the xcmsSet object
  object@peaks <- peaks.mat.out
  return(object)
}

#' Get Intensities for Total Ion Chromatogram (TIC) Plots
#'
#' This function extracts the intensities for Total Ion Chromatogram (TIC) plots from a raw mass spectrometry file.
#'
#' @param file Character, the path to the raw mass spectrometry data file.
#' @param rtcor Numeric vector, corrected retention times. If NULL, original scan times are used. Default is NULL.
#'
#' @return A matrix with two columns: retention times and corresponding intensities.
#' @export
#'
rawTIC <- function(file, rtcor = NULL) {
  # Load the raw data file using xcmsRaw
  object <- xcms::xcmsRaw(file)
  
  # Determine the retention times: use rtcor if provided, otherwise use original scan times
  rt_times <- if (is.null(rtcor)) object@scantime else rtcor
  
  # Extract the intensities for the entire m/z range
  eic <- xcms::rawEIC(object, mzrange = range(object@env$mz))
  
  # Combine retention times and intensities into a matrix
  result <- cbind(rt_times, eic$intensity)
  
  return(result)
}

#' Get Total Ion Chromatograms (TICs)
#'
#' This function retrieves Total Ion Chromatograms (TICs) for the specified mode from mzXML files. If TICs have 
#' been previously computed and saved, they are loaded from the saved file unless `force` is set to TRUE.
#'
#' @param mode A character string specifying the mode of the samples (e.g., "NP_Neg" or "RP_Pos").
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param samplelist A data frame containing the sample list with a column named "Mode".
#' @param force A logical value indicating whether to force re-computation of TICs even if a saved file exists. Defaults to FALSE.
#' 
#' @return A list with the following elements:
#' \item{TICs}{A list of TICs for each mzXML file.}
#' \item{phenoData}{The filtered sample list for the specified mode.}
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#' mode <- "NP_Neg"
#' pth <- setpaths(mode)
#' samplefilters <- readsamplefilters(filepath = pth$preprocessing$settings)
#' samplelist <- readsamplelists(pth,samplefilters)
#' tics <- get_tics(mode, pth, samplelist, force = FALSE)
#' }

get_tics <- function(mode, pth, samplelist, force = FALSE) {
  
  resultsdir <- setdir(pth$preprocessing$results, mode)
  outfile <- file.path(resultsdir, paste0("TICs_", mode, ".Rdata"))
  
  if (file.exists(outfile) && !force) {
    cat(sprintf("TICs %s already present and not forcing to overwrite. Skipping get_tics\n",mode))
    load(outfile)
  } else {
    cat(sprintf("Calculating TICs %s\n",mode))
    logging <- startlogging(pth, "tics", mode)
    
    
    # Location of mzXML files for current mode
  xmlfiles <- list.files(pth$data$processed, recursive = TRUE, full.names = TRUE,
                         pattern = "\\.mzML|mzXML$", ignore.case = TRUE)
    # xmlfiles <- list.files(pth$data$processed, recursive = TRUE, full.names = TRUE, pattern = "\\.mzXML$")
    
    # Filter sample list for the specified mode
    samplelist <- samplelist[samplelist$Mode == mode, ]
    xmlfiles <- filter_xmlfiles(samplelist$File.Name, xmlfiles)
    
    # Compute TICs in parallel with the workers registered by setup_bpparam():
    # on an HPC node detectCores() counts every core of the machine, not the
    # ones allocated, and that many workers ran out of memory.
    TIC <- tryCatch(
      suppressWarnings(suppressMessages(BiocParallel::bplapply(xmlfiles, rawTIC,
                                                               BPPARAM = BiocParallel::bpparam()))),
      error = function(e) {
        message("get_tics: parallel processing failed (", conditionMessage(e), "), continuing sequentially")
        NULL
      })

    # If parallel processing fails, fallback to sequential processing
    if (length(TIC) != length(xmlfiles)) {
      TIC <- vector("list", length(xmlfiles))
      for (i in seq_along(xmlfiles)) {
        TIC[[i]] <- rawTIC(xmlfiles[i])
      }
    }
    
    TICs <- list("TICs" = TIC, "phenoData" = samplelist)
    save(TICs, file = outfile)
    logging <- stoplogging(pth,  parent = "tics", child = mode, logging = logging)
  }
  
  return(TICs)
}

#' Draw Total Ion Current Chromatogram Plot
#'
#' This function creates a plot of the Total Ion Current (TIC) chromatograms for the provided TICs.
#'
#' @param TICs A list containing TIC data and sample metadata.
#' 
#' @return A vector containing the plot limits (x and y axis ranges).
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#' TICs <- get_tics("NP_Neg", pth, samplelist)
#' draw.ticplot(TICs)
#' }

draw.ticplot <- function(TICs) {
  ttl <- 'Total Ion Current Chromatogram'
  pd <- TICs$phenoData
  TICs <- TICs$TICs
  
  groups <- pd$Comment
  unigroups <- unique(groups)
  ngroups <- length(unigroups)
  
  # Define group colors
  group_colors <- palette()
  group_colors <- group_colors[1:ngroups]
  names(group_colors) <- unigroups
  nsamples <- length(groups)
  
  maxint <- max(sapply(TICs, function(x) max(x[,2], na.rm = TRUE)))
  maxrt <- max(sapply(TICs, function(x) max(x[,1], na.rm = TRUE)))
  limits <- ticlimits(TICs)
  
  # Setup figure layout
  par(fig=c(0,0.7,0,1), mar=c(5, 4, 1, 1), xpd=TRUE, cex = .8)
  plot(0, 0, type="n", xlim=limits[1:2], ylim=limits[3:4], lwd=2,
       xlab = "Retention Time [seconds]", ylab = "Intensity")
  limits <- par("usr")
  
  for (i in 1:nsamples) {
    points(TICs[[i]][,1], TICs[[i]][,2], type="l", col = group_colors[[groups[i]]])
  }
  
  # Add legend
  par(fig=c(0.7,1,0,1), mar=c(0, 0, 1, 1), xpd=TRUE, cex = .8, new=TRUE)
  plot.new()
  legend("topleft", legend=gsub("_", " ", unigroups), col = group_colors, 
         lty = 1, cex=0.8, bg="transparent", lwd=2)
  
  return(limits)
}

#' Make TIC Plots
#'
#' This function creates overlay and individual Total Ion Current (TIC) plots for the given TICs.
#'
#' @param TICs A list containing TIC data and sample metadata.
#' @param pth A list of paths inside the ENCORE sFSS for quick access.
#' @param mode A character string specifying the mode of the samples (e.g., "NP_Neg" or "RP_Pos").
#' @param ylimits A character string specifying the y-axis limits: "all", "group", or "sample". Defaults to "all".
#' @param force A logical value indicating whether to force re-creation of TIC plots even if existing ones are found. Defaults to FALSE.
#' 
#' @return The updated TICs list.
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#' TICs <- get_tics("NP_Neg", pth, samplelist)
#' maketicplots(TICs, pth, "NP_Neg", ylimits = "all", force = FALSE)
#' }

maketicplots <- function(TICs, pth, mode, ylimits = "all", force = FALSE) {
  
  ticfile <- file.path(pth$preprocessing$mode, paste0("/TICsplot", mode, ".png"))
  
  if (!file.exists(ticfile) || force) {
    # Create Overlay TICs Plot
    png(file=ticfile, width=29.21, height=12.09, units = "cm", res = 600)
    draw.ticplot(TICs)
    dev.off()
    #    message("maketicplots - all TICs single plot done")
  }
  
  pd <- TICs$phenoData
  TICs <- TICs$TICs
  
  groups <- pd$Comment
  unigroups <- unique(groups)
  
  # Define group colors
  group_colors <- palette()
  group_colors <- group_colors[1:length(unigroups)]
  names(group_colors) <- unigroups
  
  pngfiles <- list.files(setdir(pth$preprocessing$mode, "TICs"),
                         full.names=TRUE, pattern="*.png")
  
  limits <- ticlimits(TICs)
  
  if (length(pngfiles) < 1 || force) {
    for (group in unigroups) {
      idx <- which(pd$Comment == group)
      if (ylimits == "group") {
        limits <- ticlimits(TICs, idx)
      }
      # Create Individual TIC Plots for each sample
      par(fig=c(0,1,0,1), mar=c(5, 4, 1, 1), xpd=TRUE, cex = .5)
      
      for (i in idx) {
        png(file=paste0(setdir(pth$preprocessing$mode, "TICs"), "/", pd$File.Name[i], ".png"),
            width=29.21, height=12.09, units = "cm", res = 200)
        plot(TICs[[i]][,1], TICs[[i]][,2], type="l",
             col=1, lwd=1.5,
             main=paste(pd$Comment[i], pd$Sample.Name[i], pd$File.Name[i]),
             xlim=limits[1:2], ylim=if (ylimits == "sample") NULL else limits[3:4],
             xlab = "Retention Time [seconds]", ylab = "Intensity")
        dev.off()
      }
    }
  }
  #stop("planned")
  return(TICs)
}


#' Get TIC Limits
#'
#' This function calculates the maximum retention time and intensity for the given TICs.
#'
#' @param TICs A list of TICs for each sample.
#' @param idx A numeric vector specifying the indices of TICs to consider. Defaults to NULL (all TICs).
#' 
#' @return A numeric vector containing the limits (x and y axis ranges).
#' 
#' @export
#' 
#' @examples
#' \dontrun{
#' TICs <- get_tics("NP_Neg", pth, samplelist)
#' limits <- ticlimits(TICs)
#' }
ticlimits <- function(TICs, idx = NULL) {
  if (is.null(idx)) {
    idx <- seq_along(TICs)
  }
  
  maxint <- max(sapply(TICs[idx], function(x) max(x[,2], na.rm = TRUE)))
  maxrt <- max(sapply(TICs[idx], function(x) max(x[,1], na.rm = TRUE)))
  
  return(c(0, maxrt, 0, maxint))
}


#' Filter and Order XML Files Based on Filenames
#'
#' This function filters the list of XML files based on the provided filenames and 
#' ensures the order of XML files matches the order of the filenames.
#'
#' @param filenames A character vector containing the filenames (without extensions).
#' @param xmlfiles A character vector containing the full paths to the XML files.
#'
#' @return A character vector containing the filtered and ordered XML file paths.
#' @export
#'
#' @examples
#' filenames <- c("LIPIDS3_20231027_034", "LIPIDS3_20231027_036", "LIPIDS3_20231027_037")
#' xmlfiles <- c("path/to/LIPIDS3_20231027_034.mzXML", "path/to/LIPIDS3_20231027_036.mzXML", "path/to/LIPIDS3_20231027_037.mzXML")
#' filtered_xmlfiles <- filter_xmlfiles(filenames, xmlfiles)
#' print(filtered_xmlfiles)
filter_xmlfiles <- function(filenames, xmlfiles) {
  # Create a data frame from xmlfiles
  df_xml <- data.frame(
    xmlfile = xmlfiles,
    filename = sub("\\.(mzML|mzXML)$", "", basename(xmlfiles)),
    stringsAsFactors = FALSE
  )
  
  # Filter and arrange xmlfiles based on filenames
  filtered_xmlfiles <- df_xml %>%
    filter(filename %in% filenames) %>%
    arrange(match(filename, filenames)) %>%
    pull(xmlfile)
  
  return(filtered_xmlfiles)
}

library(mzR)

#' Extract All Metadata from mzXML File
#'
#' This function extracts all available metadata from a given mzXML file using the mzR package.
#'
#' @param file_path A character string specifying the path to the mzXML file.
#' @return A list containing all available metadata from the mzXML file.
#' @examples
#' metadata <- extract_all_metadata("path/to/your/file.mzXML")
extract_all_metadata <- function(file_path) {
  # Open the mzXML file
  ms_data <- mzR::openMSfile(file_path)
  
  # Extract metadata
  instrument_info <- mzR::instrumentInfo(ms_data)
  run_info <- mzR::runInfo(ms_data)
  software_info <- mzR::softwareInfo(ms_data)
  # processing_info <- mzR::processingInfo(ms_data)
  scan_data <- mzR::header(ms_data)
  
  # Close the mzXML file
  mzR::close(ms_data)
  
  # Combine all metadata into a list
  metadata <- list(
    instrument_info = instrument_info,
    run_info = run_info,
    software_info = software_info,
    scan_data = scan_data
  )
  
  return(metadata)
}

#' Extract msInstrument Information from mzXML File
#'
#' This function extracts the msInstrument information from a given mzXML file using the mzR package.
#'
#' @param file_path A character string specifying the path to the mzXML file.
#' @return A list containing the msInstrument information including msManufacturer, msModel,
#'         msIonisation, msMassAnalyzer, msDetector, and software information.
#' @examples
#' ms_instrument_info <- extract_ms_instrument_info("path/to/your/file.mzXML")
extract_ms_instrument_info <- function(file_path) {
  # Open the mzXML file
  ms_data <- openMSfile(file_path)
  
  # Extract instrument information
  instrument_info <- instrumentInfo(ms_data)
  
  # Close the mzXML file
  close(ms_data)
  
  ms_instrument_info <- list(
    msManufacturer = instrument_info$manufacturer,
    msModel = instrument_info$model,
    msIonisation = instrument_info$ionisation,
    msMassAnalyzer = instrument_info$massAnalyzer,
    msDetector = instrument_info$detector,
    software = instrument_info$software
  )
  
  return(instrument_info)
}



#' Interpolate Retention Times for Blank Samples and Adjust Peak Retention Times
#'
#' This function interpolates retention times for blank samples in an `xset` object
#' based on neighboring non-blank samples. The interpolation uses the corrected retention
#' times from adjacent samples (before and after the blank) to estimate the corrected 
#' retention time for each blank sample. Additionally, it adjusts the retention times 
#' of peaks detected in earlier processing based on these interpolations.
#'
#' @param xset An `xset` object containing sample data, including retention times.
#' @param xset0 An `xset` object containing initial peak retention time information.
#' @param sorton A character string specifying the column name in `phenoData` on which to 
#' sort the samples. If `NULL`, the samples are processed in the original order.
#' 
#' @return The modified `xset` object with interpolated retention times for blank samples 
#' and corrected retention times for previously detected peaks.
#' 
#' @details This function identifies "blank" samples and interpolates their 
#' corrected retention times based on adjacent non-blank samples. If only one neighboring 
#' sample exists (either before or after the blank), linear interpolation is done using 
#' that sample. If both neighboring samples exist, the corrected retention time is 
#' calculated as the average of the interpolations from both neighbors.
#' 
#' Additionally, the function updates the retention times of previously detected peaks 
#' (`rt`, `rtmin`, and `rtmax` columns in `xset@peaks`) for blank samples based on the 
#' interpolated values, ensuring that peak data remains aligned with corrected retention times.
#'
#' @examples
#' xset <- loadxset(pth, mode = "RP_Neg", corrected = FALSE)
#' xset2 <- loadxset(pth, mode = "RP_Neg", corrected = TRUE)
#' xset2 <- rtinterpblanks(xset2, xset, sorton = "Date.Order")
#' draw.retcorplot(xset, xset2)
#'
#' @export
rtinterpblanks <- function(xset, xset0, sorton = NULL) {
  
  # Get the number of samples
  nsamples <- dim(xset@phenoData)[1]
  
  # Sort samples based on the column specified in 'sorton', if provided
  if (!is.null(sorton)) {
    # Get sorted sample order based on 'sorton' column
    ix <- order(xset@phenoData[, sorton])
  } else {
    # Use original sample order if no sorting is required
    ix <- 1:nsamples
  }
  
  # Identify indices of blank samples in the dataset
  idxblank <- which(xset@phenoData$Sample.Type == "blank")
  
  # Loop through each blank sample to interpolate its retention time
  for (idx in idxblank) {
    rthigh <- NULL  # Retention time interpolation from the next non-blank sample
    rtlow <- NULL   # Retention time interpolation from the previous non-blank sample
    
    # Find the position of the blank sample in the sorted sample list
    orgpos <- which(ix == idx)
    
    # Interpolate using the next sample's retention times if it exists
    if (orgpos < nsamples) {
      p <- 1
      while ((orgpos + p) <= nsamples) {
        if(xset@phenoData$Sample.Type[ix[orgpos + p]]=="blank") {
          p <- p + 1
        } else {
          rthigh <- approx(x = xset@rt$raw[[ix[orgpos + p]]], 
                           y = xset@rt$corrected[[ix[orgpos + p]]], 
                           xout = xset@rt$raw[[idx]], rule = 2)
          break
        }
      }
    }
    
    # Interpolate using the previous sample's retention times if it exists
    if (orgpos > 1) {
      p <- 1
      while ((orgpos - p) >= 1) {
        if(xset@phenoData$Sample.Type[ix[orgpos - p]]=="blank") {
          p <- p + 1
        } else {
          rtlow <- approx(x = xset@rt$raw[[ix[orgpos - p]]], 
                          y = xset@rt$corrected[[ix[orgpos - p]]], 
                          xout = xset@rt$raw[[idx]], rule = 2)
          break
        }
      }
    }
    
    # Assign interpolated retention time to the blank sample
    if (is.null(rthigh)) {
      # If no next neighbor, use only the lower interpolation
      xset@rt$corrected[[idx]] <- rtlow$y
    } else if (is.null(rtlow)) {
      # If no previous neighbor, use only the higher interpolation
      xset@rt$corrected[[idx]] <- rthigh$y
    } else {
      # Average both interpolations if both neighbors are present
      xset@rt$corrected[[idx]] <- rowMeans(cbind(rtlow$y, rthigh$y))
    }
    
    # Adjust retention times for peaks in the blank sample based on interpolated retention times
    idxpeaks <- xset@peaks[,"sample"] == idx
    idxpeaks0 <- xset0@peaks[,"sample"] == idx
    columns <- c("rt", "rtmin", "rtmax")
    
    # Update each peak retention time field for the blank sample
    for (column in columns) {
      # Set all intensities to 0
      xset@peaks[idxpeaks, column] <- 0
      
      # Interpolate peak retention times using newly corrected values
      peakrts <- approx(x = xset@rt$raw[[idx]],
                        y = xset@rt$corrected[[idx]],
                        xout = xset0@peaks[idxpeaks0, column], rule = 2)
      
      # Assign corrected retention times to peaks
      xset@peaks[idxpeaks0, column] <- peakrts$y
    }
  }
  
  # Return the modified xset object with interpolated retention times for blanks 
  # and updated peak retention times
  return(xset)
}

#' Identify the Most Central QC Sample and Check Study Sample Placement
#'
#' This function identifies the most central QC sample in a dataset and determines whether study samples
#' are present both before and after this QC sample.
#'
#' @param xset An object containing a `phenoData` data frame with a `Sample.Type` column indicating "QC" or "study".
#' @param sorton An optional column name in `phenoData` to sort samples before analysis. Default is NULL (no sorting).
#'
#' @return A list with two elements:
#'   - `idx`: The index of the most central QC sample in the original xset order, adjusted if necessary based on study sample presence.
#'   - `iscentral`: A logical value indicating whether study samples are present both before and after this QC sample.
#'
#' @examples
#' # Assuming xset is an object with the required structure:
#' result <- returnmiddleQC(xset, sorton = "RunOrder")
#' print(result)
#'
returnmiddleQC <- function(xset, sorton = NULL) {
  # Get the number of samples
  nsamples <- nrow(xset@phenoData)
  
  # Sort samples if sorton is provided
  if (!is.null(sorton)) {
    ix <- order(xset@phenoData[[sorton]])
  } else {
    ix <- seq_len(nsamples)
  }
  
  # Identify QC and study sample indices in sorted order
  idx_qc_sorted <- which(xset@phenoData$Sample.Type[ix] == "QC")
  idx_study_sorted <- which(xset@phenoData$Sample.Type[ix] == "study")
  
  # Check if there are any QC samples
  if (length(idx_qc_sorted) == 0) {
    warning("No QC samples found in the dataset.")
    return(list(idx = -1, iscentral = FALSE)) # this will lead to default xcms behaviour
  }
  
  # Find the most central QC sample
  middle_qc_index_sorted <- idx_qc_sorted[ceiling(length(idx_qc_sorted) / 2)]
  
  # Determine if there are study samples before and after the central QC sample
  has_study_before <- any(idx_study_sorted < middle_qc_index_sorted)
  has_study_after <- any(idx_study_sorted > middle_qc_index_sorted)
  
  # Adjust idx if iscentral is FALSE
  if (!(has_study_before & has_study_after)) {
    if (has_study_before) {
      middle_qc_index_sorted <- max(idx_qc_sorted[idx_qc_sorted < max(idx_study_sorted)])
    } else if (has_study_after) {
      middle_qc_index_sorted <- min(idx_qc_sorted[idx_qc_sorted > min(idx_study_sorted)])
    }
  }
  
  # Convert sorted index to original index
  middle_qc_index <- ix[middle_qc_index_sorted]
  
  # Return the index and logical flag
  list(idx = middle_qc_index, iscentral = has_study_before & has_study_after)
}
