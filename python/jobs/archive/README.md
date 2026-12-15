# Archived job scripts

Older job scripts, kept for reference. They are not maintained and some are known to be incomplete
(for example, readout stops after `nevents` bunches, or SLIC runs with seed 1 in every job).

`hps-mc-job` finds scripts by name only in `python/jobs`, so these must be given by path:

    hps-mc-job run $HPSMC_DIR/lib/python/jobs/archive/<name>_job.py job.json
