#!/bin/bash

# ============================================================
# FreeSurfer statistics extraction script
# This script converts subject-level FreeSurfer outputs into
# group-level CSV tables for downstream statistical analysis.
# ============================================================

SUBJECTS_DIR=${1:-"./freesurfer_subjects"}
export SUBJECTS_DIR

echo "Using SUBJECTS_DIR: $SUBJECTS_DIR"

# --------- Get subject list ---------
# List all subject folders in SUBJECTS_DIR.
subjects=$(ls "$SUBJECTS_DIR")

# --------- Extract cortical volume ---------
# Left hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi lh \
  --meas volume \
  --parc aparc \
  --tablefile volumelh.csv

# Right hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi rh \
  --meas volume \
  --parc aparc \
  --tablefile volumerh.csv

# --------- Extract cortical surface area ---------
# Left hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi lh \
  --meas area \
  --parc aparc \
  --tablefile arealh.csv

# Right hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi rh \
  --meas area \
  --parc aparc \
  --tablefile arearh.csv

# --------- Extract cortical thickness ---------
# Left hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi lh \
  --meas thickness \
  --parc aparc \
  --tablefile thicknesslh.csv

# Right hemisphere
aparcstats2table \
  --subjects $subjects \
  --hemi rh \
  --meas thickness \
  --parc aparc \
  --tablefile thicknessrh.csv

# --------- Extract subcortical volumes ---------
asegstats2table \
  --subjects $subjects \
  --common-segs \
  --meas volume \
  --stats aseg.stats \
  --tablefile aseg.csv

echo "All tables have been generated successfully."
