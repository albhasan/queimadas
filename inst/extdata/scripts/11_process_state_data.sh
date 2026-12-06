#!/bin/bash
###############################################################################
# PROCESS THE DATA OF STATE.
###############################################################################

SCRIPT=/home/alber/Documents/github/queimadas/inst/extdata/scripts/./fire_by_state.R

# Directory with the files with the time series of aggregated active fires.
RDS_DIR=/home/alber/Documents/github/slides/queimadas/slides/figures_R/s10/cell_ts

# Directory for storing the results.
OUT_DIR=/home/alber/Documents/github/slides/queimadas/slides/figures_R/s11/cell_lm

# Call the script and run it in parallel.
parallel -j12 $SCRIPT -f {1} -o $OUT_DIR ::: $(find $RDS_DIR -type f -iname "*.RDS")
