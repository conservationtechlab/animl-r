library(testthat)

# plot_box ---------------------------------------------------------------
# Visualization functions use a 'detector_category_col' parameter (default 'category')
# to map numeric detection categories (0=empty, 1=animal, 2=human, 3=vehicle)
# to box colors and labels.

test_that("plot_box has detector_category_col parameter defaulting to 'category'", {
  params <- formals(plot_box)
  expect_true("detector_category_col" %in% names(params))
  expect_equal(as.character(params$detector_category_col), "category")
})

test_that("plot_box has classifier_label_col parameter", {
  params <- formals(plot_box)
  expect_true("classifier_label_col" %in% names(params))
})

test_that("plot_box requires animl_py and a real image", {
  skip_if(!animl_py_available(), "animl_py not available")
  skip("plot_box requires a real image file — test manually")
})

# plot_all_bounding_boxes ------------------------------------------------

test_that("plot_all_bounding_boxes has detector_category_col parameter defaulting to 'category'", {
  params <- formals(plot_all_bounding_boxes)
  expect_true("detector_category_col" %in% names(params))
  expect_equal(as.character(params$detector_category_col), "category")
})

test_that("plot_all_bounding_boxes has classifier_label_col parameter", {
  params <- formals(plot_all_bounding_boxes)
  expect_true("classifier_label_col" %in% names(params))
})

test_that("plot_all_bounding_boxes requires animl_py and real images", {
  skip_if(!animl_py_available(), "animl_py not available")
  skip("plot_all_bounding_boxes requires real image files — test manually")
})

test_that("plot_all_bounding_boxes min_conf defaults to 0, matching plot_box", {
  expect_equal(formals(plot_all_bounding_boxes)$min_conf, 0)
  expect_equal(formals(plot_box)$min_conf, 0)
})

# as_category_dict -------------------------------------------------------

test_that("as_category_dict converts named lists to integer-keyed python dicts", {
  skip_if(!animl_py_available(), "animl_py not available")
  colors <- animl:::as_category_dict(list("0" = c(255, 255, 255), "1" = c(0, 255, 0)), color = TRUE)
  builtins <- reticulate::import_builtins(convert = FALSE)
  expect_equal(reticulate::py_to_r(builtins$str(colors[1L])), "(0, 255, 0)")
  labels <- animl:::as_category_dict(list("1" = "animal"))
  expect_equal(reticulate::py_to_r(labels[1L]), "animal")
})

test_that("as_category_dict passes NULL through and rejects non-numeric names", {
  expect_null(animl:::as_category_dict(NULL))
  expect_error(animl:::as_category_dict(list(deer = "deer")), "category IDs")
})
