#!/usr/bin/env bash
set -e

# Fit each stage in a fresh R process: compiled models build up within one
# process and enlarge the saved fixtures.
for stage in toxicant_joint hurdle_ogl joint_zip joint_log hurdle_log; do
  Rscript data-raw/bayesnec_observed_log_zip.R "$stage"
done
