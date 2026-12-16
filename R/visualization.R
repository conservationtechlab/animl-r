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
#' @param return_img If true, return the image array with boxes overlaid, otherwise display it
#'
#' @return no return value, produces bounding box in plot panel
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
                     return_img=FALSE) {
  
  animl_py <- .animl_internal$animl_py
  animl_py$plot_box(rows,
                    file_col=file_col,
                    min_conf=min_conf, 
                    classifier_label_col=classifier_label_col,
                    detector_category_col=detector_category_col,
                    show_confidence=show_confidence,
                    colors=as_category_dict(colors, color=TRUE),
                    detector_labels=as_category_dict(detector_labels),
                    return_img=return_img)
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
