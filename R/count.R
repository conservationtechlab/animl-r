#' Count Module
#'
#' This module provides functions for counting animal detections
#' across image sequences. Ported from animl-py's Python implementation
#' as native R code (not a reticulate wrapper around animl-py) -- see
#' count_detections() and deduplicate() below, which reuse the
#' existing native sequence_calculation() from file_management.R
#' rather than calling into Python.
#'
#' Nikita Sharma 2026


#' Compute intersection-over-union between two bounding boxes
#'
#' @param bbox_a numeric vector of length 4: x, y, w, h (top-left x/y,
#'   width, height -- matching the bbox_x/bbox_y/bbox_w/bbox_h column
#'   convention used throughout animl)
#' @param bbox_b numeric vector of length 4: x, y, w, h
#'
#' @returns numeric IOU value between 0 and 1. Returns 0 if either box
#'   has any NA coordinate (e.g. an "empty" detection row with no real
#'   box) -- two boxes that can't be compared are never treated as
#'   duplicates of each other.
#'
#' @noRd
get_iou <- function(bbox_a, bbox_b) {
  #if either box has a missing value (like an "empty" row), they can't overlap
  if (anyNA(bbox_a) || anyNA(bbox_b)) {
    return(0)
  }
  
  #find the corners of the overlapping rectangle:
  #top-left= the larger of the two top-left corners
  xA <- max(bbox_a[1], bbox_b[1])
  yA <- max(bbox_a[2], bbox_b[2])
  #bottom-right = the smaller of the bottom-right corners (x+width, y+height)
  xB <- min(bbox_a[1] + bbox_a[3], bbox_b[1] + bbox_b[3])
  yB <- min(bbox_a[2] + bbox_a[4], bbox_b[2] + bbox_b[4])
  
  #overlap width and height, max(0, ...) gives 0 when the boxes don't touch 
  inter_w <- max(0, xB - xA)
  inter_h <- max(0, yB - yA)
  #area of the overlap
  inter_area <- inter_w * inter_h
  
  #area of each box
  area_a <- bbox_a[3] * bbox_a[4]
  area_b <- bbox_b[3] * bbox_b[4]
  
  #union = both areas added together, minus the overlap  that was counted twice
  union_area <- area_a + area_b - inter_area
  #avoid dividing by zero
  if (union_area <= 0) { return(0) }
  #IOU = overlap/union ( 1 = identical boxes, 0 = no overlap)
  inter_area / union_area
}


#' Remove duplicate detections within a single image using IOU
#'
#' When two detections overlap above the IOU threshold, keeps the one
#' with higher confidence.
#'
#' @param image_detections dataframe of detections for a single image.
#'   Expected columns: bbox_x, bbox_y, bbox_w, bbox_h, conf.
#' @param iou_threshold IOU threshold above which two detections are
#'   considered the same animal, default = 0.9
#'
#' @returns dataframe of deduplicated detections
#' @export
#'
#' @examples
#' \dontrun{
#' deduped <- deduplicate(image_detections, iou_threshold = 0.9)
#' }
deduplicate <- function(image_detections, iou_threshold = 0.9) {
  #nothing to remove if there are no detections
  if (nrow(image_detections) == 0) {
    return(image_detections)
  }
  
  #kept= detection we are keeping so far
  kept <- list()
  
  #go through detections one at a time
  for (i in seq_len(nrow(image_detections))) {
    #get this box and its detection as c(x, y, w, h)
    row <- image_detections[i, ]
    bbox_a <- c(row$bbox_x, row$bbox_y, row$bbox_w, row$bbox_h)
    #assume it's new until we find the kept box that overlaps it
    is_duplicate <- FALSE
    
    #compare it against every detection we have already kept
    if (length(kept) > 0) {
      for (j in seq_along(kept)) {
        kept_row <- kept[[j]]
        bbox_b <- c(kept_row$bbox_x, kept_row$bbox_y, kept_row$bbox_w, kept_row$bbox_h)
        #how much do the two boxes overlap
        iou <- get_iou(bbox_a, bbox_b)
        
        #overlaps enough, treat it as same animal
        if (iou >= iou_threshold) {
          is_duplicate <- TRUE
          #if this one is more confident, replace the kept one (missing confidence never wins)
          if (!is.na(row$conf) && (is.na(kept_row$conf) || row$conf > kept_row$conf)) {
            kept[[j]] <- row
          }
          #already matched, so stop checking
          break
        }
      }
    }
    
    #no match found means it is a new animal, so keep it. 
    if (!is_duplicate) {
      kept[[length(kept) + 1]] <- row
    }
  }
  
  #put the kept rows back together into one dataframe
  do.call(rbind, kept)
}


#' Count detections per species across image sequences
#'
#' Groups detections into sequences per station (via the existing
#' sequence_calculation()), then counts detections per species in each
#' image and aggregates (max or mean) across the images within each sequence.
#'
#' @param detections dataframe, output of parse_detections()
#' @param station_col column name representing the station or camera,
#'   default = "station"
#' @param confidence_threshold minimum confidence to consider a
#'   detection, default = 0.5
#' @param iou_threshold IOU threshold for duplicate detection removal
#'   (see deduplicate()), default = 0.9
#' @param maxdiff max time difference in seconds between images in a
#'   sequence, default = 60
#' @param max_n optional max number of images per sequence to
#'   consider, taking the earliest images in capture order,
#'   default = NULL (no limit)
#' @param count_type "max" or "mean", how to aggregate per-image counts
#'   within a sequence, default = "max"
#' @param classes character vector of category_label values to count.
#'   NULL (default) counts every class found, except "empty".
#' @param file_col column name containing the image file path,
#'   default = "filepath"
#' @param timestamp_col column name containing the image timestamp,
#'   default = "datetime"
#'
#' @returns dataframe, one row per sequence with aggregated (max or mean)
#'   counts per species
#' @export
#'
#' @examples
#' \dontrun{
#' counts <- count_detections(detections, station_col = "station")
#' }
count_detections <- function(detections,
                             station_col = "station",
                             confidence_threshold = 0.5,
                             iou_threshold = 0.9,
                             maxdiff = 60,
                             max_n = NULL,
                             count_type = "max",
                             classes = NULL,
                             file_col = "filepath",
                             timestamp_col = "datetime") {
  #only max or mean makes sense for combining counts across images. 
  if (!count_type %in% c("max", "mean")) {
    stop("count_type must be 'max' or 'mean'")
  }
  #choose the function used to combine per image count
  agg_fn <- if (count_type == "max") max else mean
  
  #give every image a sequence number(same station, within maxdiff seconds) 
  detections <- sequence_calculation(detections, station_col = station_col,
                                     file_col = file_col,
                                     timestamp_col = timestamp_col,
                                     maxdiff = maxdiff)
  #keep every row (even empty or low-confidence ones) so sequences with
  #no detections still show up in the output with zeros
  all_rows <- detections
  
  #if no classes were given, count every label except "empty" or N/A
  if (is.null(classes)) {
    classes <- unique(detections$category_label)
    classes <- classes[!is.na(classes) & classes != "empty"]
  }
  
  #keep only confident detections of the classes we want to count
  detections <- detections[!is.na(detections$conf), ]
  detections <- detections[detections$conf >= confidence_threshold, ]
  detections <- detections[detections$category_label %in% classes, ]
  
  #results will hold one row per sequence
  results <- list()
  
  #go through each sequence, including ones with no detections
  for (seq_id in sort(unique(all_rows$sequence))) {
    #every row in this sequence, used to get the list of images
    seq_all <- all_rows[all_rows$sequence == seq_id, ]
    # keep images in capture order so max_n takes the first N images
    seq_all <- seq_all[order(seq_all[[timestamp_col]], seq_all[[file_col]]), ]
    #only the confident detections of the classes we want
    seq_group <- detections[detections$sequence == seq_id, ]
    #will hold one set of species count per image
    image_counts <- list()
    
    #the unique image files in this sequence (images with no animals count as 0)
    filepaths <- unique(seq_all[[file_col]])
    for (i in seq_along(filepaths)) {
      #if max_n is set, only use the first max_n images
      if (!is.null(max_n) && i > max_n) { break }
      
      #the confident detections for this one image (can be zero rows)
      image_group <- seq_group[seq_group[[file_col]] == filepaths[i], ]
      #remove duplicate boxes so one animal isn't counted twice
      kept <- deduplicate(image_group, iou_threshold)
      
      #start every species at 0 for this image
      counts <- stats::setNames(as.list(rep(0, length(classes))), classes)
      #add 1 for each remaining detection of each species
      for (k in seq_len(nrow(kept))) {
        label <- kept$category_label[k]
        if (label %in% names(counts)) {
          counts[[label]] <- counts[[label]] + 1
        }
      }
      #save this image's counts
      image_counts[[length(image_counts) + 1]] <- counts
    }
    
    #skip a sequence if no images were counted
    if (length(image_counts) > 0) {
      #combine the per image counts (max or mean) for each species
      agg_counts <- stats::setNames(
        lapply(classes, function(cls) {
          agg_fn(vapply(image_counts, function(c) c[[cls]], numeric(1)))
        }),
        classes
      )
      #add the sequence number to the row. 
      agg_counts$sequence <- seq_id
      #Turn it into a one-row dataframe and save it
      results[[length(results) + 1]] <- as.data.frame(agg_counts,
                                                      stringsAsFactors = FALSE,
                                                      check.names = FALSE)
    }
  }
  #if there were no sequence at all, return an empty data frame
  if (length(results) == 0) {
    return(data.frame())
  }
  #Stack the one-row-per-sequence tables into the final result. 
  do.call(rbind, results)
}
