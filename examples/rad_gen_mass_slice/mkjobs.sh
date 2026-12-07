#!/bin/bash
# Make jobs.json with N jobs per mass slice (default 1); job IDs start at 1.
hps-mc-job-template -j 1 -r ${1:-1} -a vars.json job.json.tmpl jobs.json
