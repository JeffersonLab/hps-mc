# Archived job scripts

Older job scripts, kept for reference. They are not maintained and some are known to be incomplete
(for example, readout stops after `nevents` bunches, or SLIC runs with seed 1 in every job).

`hps-mc-job` finds scripts by name only in `python/jobs`, so these must be given by path:

    hps-mc-job run $HPSMC_DIR/lib/python/jobs/archive/<name>_job.py job.json

The staged LHE production scripts are replaced by maintained ones in `python/jobs` that give the same results:

| archived script                         | replacement                                   |
|-----------------------------------------|-----------------------------------------------|
| `tritrig_prep_and_slic_job.py`          | `lhe_to_slic_job.py` with `"process": "tritrig"` |
| `wab_lhe_to_slic_job.py`                | `lhe_to_slic_job.py` with `"process": "wab"`     |
| `rad_lhe_to_slic_job.py`                | `lhe_to_slic_job.py` with `"process": "rad"`     |
| `signal_pulser_overlay_to_recon_job.py` | `slic_pulser_to_recon_job.py`                 |
