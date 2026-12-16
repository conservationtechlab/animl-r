#' Load a Classifier Model and Class List
#'
#' @param model_path path to model
#' @param classes path to class list, loaded class list, or number of classes
#' @param device send model to the specified device
#' @param architecture model architecture
#' @param quiet bool, provide device information to user
#'
#' @return list with two elements: $model - classifier model, $classes - class list as dataframe or null
#' @export
#'
#' @examples
#' \dontrun{
#' classes <- load_class_list('sdzwa_andes_v1_classes.csv')
#' andes <- load_classifier('andes_v1.pt', nrow(classes))
#' }
load_classifier <- function(model_path,
                            classes,
                            device=NULL,
                            architecture="efficientnet_v2_m",
                            quiet=TRUE){
  
  animl_py <- .animl_internal$animl_py
  if(is.numeric(classes)){ classes = as.integer(classes)}
  classifier <- animl_py$load_classifier(model_path,
                                         classes,
                                         device=device,
                                         architecture=architecture,
                                         quiet=quiet)
  names(classifier) <- c('model','classes')
  return(classifier)
}


#' Load class list .csv file
#'
#' @param classlist_file path to class list
#'
#' @returns dataframe version of csv
#' @export
#'
#' @examples
#' \dontrun{classes <- load_class_list('andes_classes.csv')}
load_class_list <- function(classlist_file){
  utils::read.csv(classlist_file)
}


#' Infer Species for Given Detections
#'
#' @param model loaded classifier model
#' @param detections manifest of animal detections
#' @param resize_width image width input size
#' @param resize_height image height input size
#' @param file_col column in manifest containing file paths
#' @param crop use bbox to crop images before feeding into model
#' @param normalize normalize the tensor before inference
#' @param batch_size batch size for generator 
#' @param num_workers number of processes, defaults to 8
#' @param device send model to the specified device
#' @param out_file path to csv to save results to
#'
#' @return list with two elements: $predictions model output logits. $failed_rows rows of detections that returned error on inference
#' @export
#'
#' @examples
#' \dontrun{animals <- classify(classifier, animals, file_col='filepath')}
classify <- function(model,
                     detections, 
                     resize_width=480,
                     resize_height=480,
                     file_col='filepath',
                     crop=TRUE,
                     normalize=TRUE,
                     batch_size=1,
                     num_workers=8,
                     device=NULL,
                     out_file=NULL){ 
  
    animl_py <- .animl_internal$animl_py
    
    #unpack if necessary
    if (is.list(model)){ model <- model$model }
    
    results <- animl_py$classify(model,
                                 detections,
                                 resize_width=as.integer(resize_width),
                                 resize_height=as.integer(resize_height), 
                                 file_col=file_col,
                                 crop=crop,
                                 normalize=normalize,
                                 batch_size=as.integer(batch_size),
                                 num_workers=as.integer(num_workers),
                                 device=device,
                                 out_file=out_file)
    names(results) <- c('predictions','failed_rows')
    # animl-py returns 0-based positions
    results$failed_rows <- as.integer(unlist(results$failed_rows)) + 1L
    return(results)
}


#' Get Maximum likelihood label for each Detection
#'
#' @param animals manifest of animal detections 
#' @param empty manifest of md human, vehicle and empty images
#' @param predictions output of classify()
#' @param class_list list of class labels
#' @param best whether to return one prediction per file
#' @param count whether to add a count column with number of detections of each species per file
#' @param file_col column name for file paths in the dataframe
#'
#' @returns dataframe with prediction and confidence columns
#' @export
#'
#' @examples
#' \dontrun{animals <- single_classification(animals, empty, pred_raw, class_list)}
single_classification <- function(animals,
                                  empty,
                                  predictions,
                                  class_list,
                                  best=FALSE,
                                  count=FALSE,
                                  file_col='filepath'){

  if (is(predictions, "list")) {
    predictions_raw <- predictions$predictions
    failed_rows <- predictions$failed_rows
  }
  else{
    predictions_raw <- predictions
    failed_rows <- NULL
  }
  
  animl_py <- .animl_internal$animl_py
  # animl-py expects a list of 0-based positions
  if (!is.null(failed_rows)) { failed_rows <- as.list(as.integer(failed_rows) - 1L) }
  animl_py$single_classification(animals,
                                 empty,
                                 predictions_raw,
                                 class_list,
                                 best=best,
                                 count=count,
                                 file_col = file_col,
                                 failed_rows = failed_rows)
}
