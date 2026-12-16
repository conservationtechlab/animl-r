#' Plot bounding boxes on image from md results
#'
#' @param rows row or rows of images in which the bounding box will be plotted
#' @param file_col  Column name containing file paths
#' @param min_conf minimum confidence to plot box
#' @param classifier_label_col Column name containing class to print above the box. If None, no label is printed.
#' @param detector_category_col Column name containing the detector category to determine box color and label.
#' @param show_confidence If true, show confidence score above the box.
#' @param colors Named list mapping detector category IDs to BGR colors for the bounding boxes,
#'   e.g. list("0" = c(255, 255, 255), "1" = c(0, 255, 0), "2" = c(0, 0, 255), "3" = c(255, 0, 0)).
#'   Must have one entry per detector category. NULL uses the defaults shown.
#' @param detector_labels Named list mapping detector category IDs to human-readable labels,
#'   e.g. list("0" = "empty", "1" = "animal", "2" = "human", "3" = "vehicle").
#'   NULL uses the defaults shown.
#' @param return_img If true, return the full-size image array (BGR) with boxes overlaid
#'   instead of plotting it
#' @param max_size longest side, in pixels, of the image drawn in the plot panel.
#'   Larger images are scaled down first, so full-resolution camera images plot quickly.
#'   NULL plots at full size. Ignored if return_img is TRUE.
#'
#' @return the image array if return_img is TRUE, otherwise NULL invisibly and the image
#'   with bounding boxes is drawn in the plot panel
#' @export
#'
#' @examples
#' \dontrun{
#' plot_box(manifest[1, ], file_col='filepath', min_conf=0.5,
#'          classifier_label_col='prediction', show_confidence=TRUE)
#' }
plot_box <- function(rows,
                     file_col='filepath',
                     min_conf=0,
                     classifier_label_col=NULL,
                     detector_category_col='category',
                     show_confidence=FALSE,
                     colors=NULL,
                     detector_labels=NULL,
                     return_img=FALSE,
                     max_size=1280) {

  animl_py <- .animl_internal$animl_py
  args <- list(rows,
               file_col=file_col,
               min_conf=min_conf,
               classifier_label_col=classifier_label_col,
               detector_category_col=detector_category_col,
               show_confidence=show_confidence,
               colors=as_category_dict(colors, color=TRUE),
               detector_labels=as_category_dict(detector_labels),
               return_img=TRUE)
  if (return_img) {
    return(do.call(animl_py$plot_box, args))
  }

  # animl-py would show the image with cv2.imshow at full resolution, which opens
  # a window bigger than the screen and blocks R until a key is pressed.
  # Get the image back instead, unconverted so it can be shrunk before it is
  # copied into R, and draw it in the plot panel.
  plot_box_py <- reticulate::import("animl", convert = FALSE)$plot_box
  img <- do.call(plot_box_py, args)
  if (!is.null(max_size)) {
    shape <- reticulate::py_to_r(img$shape)
    scale <- max_size / max(shape[[1]], shape[[2]])
    if (scale < 1) {
      cv2 <- reticulate::import("cv2", convert = FALSE)
      new_size <- reticulate::tuple(max(1L, as.integer(round(shape[[2]] * scale))),
                                    max(1L, as.integer(round(shape[[1]] * scale))))
      img <- cv2$resize(img, new_size, interpolation = cv2$INTER_AREA)
    }
  }
  img <- reticulate::py_to_r(img)

  old_par <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(old_par))
  # opencv images are BGR
  graphics::plot(grDevices::as.raster(img[, , 3:1], max = 255))
  invisible(NULL)
}


#' Plot all bounding boxes in a manifest
#'
#' @param manifest manifest of detections
#' @param out_dir Name of the output directory
#' @param file_col Column name containing file paths
#' @param min_conf Confidence threshold to plot the box, defaults to 0
#' @param classifier_label_col Column name containing class to print above the box. If None, no label is printed.
#' @param detector_category_col Column name containing the detector category to determine box color and label.
#' @param show_confidence If true, show confidence score above the box.
#' @param colors Named list mapping detector category IDs to BGR colors for the bounding boxes,
#'   e.g. list("0" = c(255, 255, 255), "1" = c(0, 255, 0), "2" = c(0, 0, 255), "3" = c(255, 0, 0)).
#'   Must have one entry per detector category. NULL uses the defaults shown.
#' @param detector_labels Named list mapping detector category IDs to human-readable labels,
#'   e.g. list("0" = "empty", "1" = "animal", "2" = "human", "3" = "vehicle").
#'   NULL uses the defaults shown.
#' 
#' @return None
#' @export
#'
#' @examples
#' \dontrun{plot_all_bounding_boxes(manifest, 'Plots/', classifier_label_col='prediction',
#'                                  show_confidence=TRUE, 
#'                                  colors=list("0" = c(255, 255, 255),
#'                                              "1" = c(0, 255, 0),
#'                                              "2" = c(0, 0, 255),
#'                                              "3" = c(255, 0, 0)))}
plot_all_bounding_boxes <- function(manifest,
                                    out_dir,
                                    file_col='filepath',
                                    min_conf=0, 
                                    classifier_label_col=NULL,
                                    detector_category_col='category',
                                    show_confidence=FALSE,
                                    colors=NULL,
                                    detector_labels=NULL){
  
  animl_py <- .animl_internal$animl_py
  animl_py$plot_all_bounding_boxes(manifest,
                                   out_dir,
                                   file_col=file_col,
                                   min_conf=min_conf, 
                                   classifier_label_col=classifier_label_col,
                                   detector_category_col=detector_category_col,
                                   show_confidence=show_confidence,
                                   colors=as_category_dict(colors, color=TRUE),
                                   detector_labels=as_category_dict(detector_labels))
}


#' Convert a named list keyed by detector category to a Python dict with integer keys
#'
#' animl-py looks colors and labels up by integer category, but R list names
#' are always strings.
#'
#' @param x named list, or NULL
#' @param color if TRUE, convert each value to an integer tuple
#'
#' @returns python dict, or NULL
#'
#' @noRd
as_category_dict <- function(x, color = FALSE) {
  if (is.null(x) || inherits(x, "python.builtin.dict")) { return(x) }
  if (is.null(names(x)) || any(is.na(suppressWarnings(as.integer(names(x)))))) {
    stop("names must be detector category IDs, e.g. list('0' = ..., '1' = ...)")
  }
  values <- unname(as.list(x))
  if (color) {
    values <- lapply(values, function(v) reticulate::tuple(as.list(as.integer(v))))
  }
  reticulate::py_dict(as.list(as.integer(names(x))), values, convert = FALSE)
}
