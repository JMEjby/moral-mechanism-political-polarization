#!/bin/sh

export RUN_MODE=local # switch to remote if running on cluster
export DATASET=sample # switch to full for comeplete dataset

Rscript 1-turtle_post_processing.R
Rscript 2-link_post_processing.R

# combine the per-tick LINK csvs into one raw file
csvstack ./intermediate-data/links/*.csv > ./intermediate-data/Link_data_raw.csv

Rscript 3-link_post_processing_2.R
Rscript 4-cluster_post_processing.R
Rscript 5-parquet_turtle_data.R
