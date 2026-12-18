"""!
@file lhe_gen_job.py

MadGraph5 generation only (LHE output) for tritrig, WAB or RAD. First stage of the staged mass-sliced production
(lhe_gen -> lhe_to_slic -> slic_pulser_to_recon); see examples/lhe_gen and the "Mass-sliced samples" section of the
examples documentation.

Job params:
  **process**             MadGraph process directory: tritrig, WAB or RAD.
  **run_params**          beam energy key, e.g. 3pt74 or 1pt92 (selects Cards/run_card_<run_params>.dat).
  **run_card_overrides**  optional dict of run-card values, e.g. {"mmaxeemin": 0.2} for a pair-mass slice
                          (tritrig/RAD: mmaxeemin, mmaxeemax, esummaxmin; WAB: mmff, mmffmax). Default: no overrides.
  **seed**, **nevents**   MadGraph random seed and number of unweighted events.

Output: <process>_unweighted_events.lhe.gz (persistency tag lhe). The cross section is in its <init> block.
"""
from hpsmc.generators import MG5

if 'process' not in job.params:
    raise Exception("Missing required job parameter 'process' (tritrig, WAB or RAD)")
process = job.params['process']

job.description = '%s MadGraph5 generation only' % process

mg = MG5(name=process, event_types=['unweighted'])

job.ptag('lhe', '%s_unweighted_events.lhe.gz' % process)

job.add([mg])
