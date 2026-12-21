library(testthat)

# Simple tests to check that animl_py is available and can be imported.test_that("check_animl_py returns a list", {

test_that("check_animl_py returns a list", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  result <- check_animl_py()
  expect_type(result, "list")
  expect_length(result, 3)
})

test_that("check_animl_py list has correct structure", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  result <- check_animl_py()
  
  expect_named(result, c("exiftool", "torch_cuda", "onnx_cuda"))
  # exiftool can be logical (FALSE) or character (version string)
  expect_true(is.logical(result$exiftool) || is.character(result$exiftool))
  expect_type(result$torch_cuda, "logical")
  expect_type(result$onnx_cuda, "logical")
})

test_that("check_animl_py exiftool returns version or FALSE", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  result <- check_animl_py()
  
  # Should be either FALSE or a version string
  if (isFALSE(result$exiftool)) {
    expect_false(result$exiftool)
  } else {
    expect_type(result$exiftool, "character")
    # Version strings typically contain numbers
    expect_match(result$exiftool, "[0-9]")
  }
})

test_that("check_animl_py torch_cuda returns logical", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  result <- check_animl_py()
  expect_type(result$torch_cuda, "logical")
})

test_that("check_animl_py onnx_cuda returns logical", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  result <- check_animl_py()
  expect_type(result$onnx_cuda, "logical")
})

test_that("check_animl_py returns FALSE values when animl not installed", {
  skip_if(animl_module_installed(), "animl-py is installed")
  
  result <- check_animl_py()
  expect_false(result$exiftool)
  expect_false(result$torch_cuda)
  expect_false(result$onnx_cuda)
})

test_that("check_animl_py prints system configuration", {
  skip_if_not(animl_module_installed(), "animl-py not installed")
  
  cat("\n=== System Configuration ===\n")
  result <- check_animl_py()
  cat("=============================\n")
  
  cat("\nDetailed Results:\n")
  exif_status <- if(isFALSE(result$exiftool)) "NOT FOUND" else result$exiftool
  cat("  Exiftool:", exif_status, "\n")
  cat("  PyTorch CUDA:", result$torch_cuda, "\n")
  cat("  ONNX CUDA:", result$onnx_cuda, "\n")
  
  expect_true(TRUE)
})
# animl_py_compatible ------------------------------------------------------

test_that("animl_py_compatible accepts any patch of the pinned minor release", {
  base <- animl:::ANIML_VERSION
  minor <- animl:::extract_major_minor(base)
  expect_true(animl:::animl_py_compatible(base))
  expect_true(animl:::animl_py_compatible(paste0(minor, ".99")))
  expect_true(animl:::animl_py_compatible(paste0(minor, ".99+cu130")))
})

test_that("animl_py_compatible rejects other minor releases and junk", {
  parts <- as.integer(strsplit(animl:::ANIML_VERSION, "\\.")[[1]])
  expect_false(animl:::animl_py_compatible(sprintf("%d.%d.0", parts[1], parts[2] + 1)))
  expect_false(animl:::animl_py_compatible(sprintf("%d.%d.0", parts[1] + 1, parts[2])))
  expect_false(animl:::animl_py_compatible("dev"))
})

test_that("animl_py_compatible rejects patches below the minimum", {
  local_mocked_bindings(ANIML_VERSION = "3.4.2", .package = "animl")
  expect_false(animl:::animl_py_compatible("3.4.1"))
  expect_true(animl:::animl_py_compatible("3.4.2"))
})

test_that("ANIML_REQUIREMENT is a compatible-release pin on ANIML_VERSION", {
  expect_equal(animl:::ANIML_REQUIREMENT, paste0("animl~=", animl:::ANIML_VERSION))
})
