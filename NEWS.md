# animl 3.4.0

## New Functions

- `count_detections()`: Count detections per species in each sequence, taking the max or mean of the per-image counts.
- `deduplicate()`: Remove overlapping detections within one image, keeping the most confident.

## API Changes

- `classify()`: The returned list is now named `predictions` and `failed_rows` (was `preditions` and `failed_files`). `failed_rows` holds the 1-based rows of `detections` that failed to load, so several crops of one image are handled separately.
- `single_classification()`: `predictions_output` renamed to `predictions`, and `failed_files` removed. Pass the output of `classify()`, and its failed rows are dropped.
- `sequence_classification()`: Takes the output of `classify()` and drops its failed rows, instead of failed files.

- `export_camtrapdp()`: Renamed from the misspelled `export_camptrapdp()`, which still works but is deprecated.
- `export_train_val_test()`: Added `groupby_col` parameter to keep groups (e.g. stations) from being shared between splits.
- `save_classifier()`: Added `scaler` parameter to save a GradScaler state for mixed-precision training.
- `extract_frames()`: Added `quiet` parameter to suppress progress bars and messages.
- `plot_all_bounding_boxes()`: Changed default `min_conf` from `0.1` to `0`, matching `plot_box()` and animl-py.
- `classify()` and `extract_frames()`: Changed default `num_workers` to `8`, matching animl-py.
- `active_times()`: First argument renamed from `manifest_dir` to `manifest`. It takes a manifest data frame only. Default `camera_depth` changed from `0` to `1`, counted from the folder shared by every file, so one folder per camera works without arguments.
- `sequence_calculation()`: Now checks that `file_col` is present in the manifest, matching animl-py.
- `animl_install()`, `update_animl_py()`, `create_pyenv()`: Install any animl-py patch release in the same minor series (`animl~=3.4.0`) instead of one exact version, since animl and animl-py patch releases are independent. `load_animl()` accepts any such patch, and `update_animl_py()` upgrades to the newest one.

## Bug Fixes

- `active_times()`: Fixed an error on every call caused by passing an argument name animl-py does not accept.
- `sequence_classification()`: Works when there are no animal detections, instead of stopping with "'predictions_raw' must be a matrix".
- `detect()`: Always returns `detections` and `failed_files`, including when a checkpoint already covers every image and animl-py returns only the detections.
- `parse_detections()`: Accepts checkpoint files loaded with `load_json()`, and works when exactly one file failed.
- `plot_box()`: Draws the image in the R plot panel, scaled down so its longest side is at most 1280 pixels. It used to open a full-resolution OpenCV window, often bigger than the screen, that blocked R until a key was pressed. New `max_size` parameter sets the longest side of the image plotted or returned; `return_img = TRUE` returns the full-size image unless `max_size` is given.
- `plot_box()` and `plot_all_bounding_boxes()`: `colors` and `detector_labels` given as R named lists now work; their names are converted to the integer category IDs animl-py expects.

# animl 3.3.0

## New Functions for 3.3

- `active_times()`: Get start and stop dates for each camera folder from a manifest or directory.
- `export_yolo()`: Export a manifest to YOLO format for model training, including train/val/test splits.
- `export_camptrapdp()`: Export a manifest to Camera Trap Data Package (camtrapdp) format.
- `export_camtrapR()`: Export data into sorted folders organized by station in camtrapR format.

## API Changes

### Detection
- `load_detector()`: Expanded supported `model_type` values to include `"mdv5"`, `"mdv6"`, `"mdv1000-cedar"`, `"mdv1000-larch"`, `"mdv1000-sorrel"`, `"mdv1000-redwood"`, `"mdv1000-spruce"`, `"yolov5"`, `"yolo"`, and `"onnx"`.
- Detection category mapping (`MD_LABELS`): numeric categories in the `category` column now follow the MegaDetector convention — `0` = empty, `1` = animal, `2` = human, `3` = vehicle. This mapping is used consistently by `get_empty()`, `get_animals()`, and the visualization functions.
- `get_empty()`: Returns all non-animal frames (`category != 1`), including empty (`0`), human (`2`), and vehicle (`3`) detections. NA categories are treated as empty (`0`). Adds `prediction` and `confidence` columns to the result.
- `get_animals()`: Returns only frames where `category == 1` (animal detections).

### Classification
- `load_classifier()`: Changed default `architecture` from `"CTL"` to `"efficientnet_v2_m"`.
- `classify()`: Now automatically unpacks a model if it is passed as a list.
- `single_classification()`: Renamed parameter `predictions_raw` to `predictions_output`; added `file_col` and `failed_files` parameters.

### Visualization
- `plot_box()` and `plot_all_bounding_boxes()`: Replaced `label_col` parameter with `classifier_label_col` and added `detector_category_col` parameter (default `"category"`) for more granular control over bounding box display. The `detector_category_col` column is used to color-code and label boxes by detection category (0=empty, 1=animal, 2=human, 3=vehicle).

### File Management
- `sequence_calculation()`: Renamed parameter `datetime_col` to `timestamp_col`; added `sort_columns` and `file_col` parameters.

### Export
- `export_folders()`: Added `timestamp_col` and `station_col` parameters.
- `remove_link()`: Fixed bug where `pbapply` was used instead of `pbsapply`.
- `export_megadetector()`: Output JSON now includes a `detection_categories` field with the standard category mapping (0=empty, 1=animal, 2=human, 3=vehicle).

## Re-ID

Distance metric functions (`remove_diagonal()`, `euclidean_squared_distance()`, `cosine_distance()`, `compute_distance_matrix()`, `compute_batched_distance_matrix()`) are now implemented natively in R, removing the dependency on the Python back-end for these calculations.

## Other Changes

- `video_processing`: Increased default `num_workers` to 4 for faster video processing.
- `install_animl()`: Added conda environment handling for more flexible Python environment management.
- Added comprehensive `testthat` unit tests for all core functions.
- not loading conda env correctly (returning Null read as error)
- update classifier and detector docs to reflect named object output
- build_file_manifest() now returns posixct for datetime, createdate, filemodifydate
- fix interactive messaging for .onLoad and .onAttach
