# animl Re-Identification Workflow
#
# c 2021 Mathias Tobler
# Maintained by Kyra Swanson
#
#
#-------------------------------------------------------------------------------
# Setup
#-------------------------------------------------------------------------------
library(animl)

imagedir <- "examples/Southwest"

#create global variables for output file and directory names
WorkingDirectory(imagedir, globalenv())

# Build file manifest for all images and videos within base directory
files <- build_file_manifest(imagedir, out_file=filemanifest_file, exif=TRUE,
                             station_depth = 0, camera_depth = 0)

# Process videos, extract frames for ID
allframes <- extract_frames(files, frames=1, out_file=imageframes_file,
                            parallel=TRUE, num_workers=parallel::detectCores())

#===============================================================================
# MegaDetector
#===============================================================================

# see list_models() and download_model() to get model files
md_py <- load_detector("~/models/md_v5b.0.0.pt", model_type = 'mdv5')

mdraw <- detect(md_py, allframes, 1280, 1280, batch_size=4, checkpoint_path = mdraw_file)
mdresults <- parse_detections(mdraw, manifest = allframes, out_file = detections_file)

#select animal crops for classification
animals <- get_animals(mdresults)
empty <- get_empty(mdresults)

#===============================================================================
# Species Classifier
#===============================================================================

southwest <- load_classifier('~/models/sdzwa_southwest_v3.pt',
                             '~/models/sdzwa_southwest_v3_classes.csv')

# get likelihoods
pred_raw <- classify(southwest$model, animals, resize_width=299, resize_height=299,
                     out_file=predictions_file, batch_size=4)

# Sequence Classification
manifest <- sequence_classification(animals, empty=empty, pred_raw,
                                    classes=southwest$classes$class,
                                    station_col="station", empty_class="empty")

#===============================================================================
# Symlinks
#===============================================================================

#symlink species predictions
manifest <- export_folders(manifest, linkdir, out_file = results_file)

#===============================================================================
# REID
#===============================================================================

# embed only the animal detections
reid_animals <- get_animals(manifest)

miew <- load_miew("~/models/miewid_v3.bin")
embeddings <- extract_miew_embeddings(miew, reid_animals, batch_size=4)

# pairwise distances between detections; smaller means more likely the same individual
dist_matrix <- compute_distance_matrix(embeddings, embeddings, metric='cosine')
