"""!
@file wab_pulser_gen_to_recon_job.py

WAB (wide-angle bremsstrahlung) generation to MiniDST, 2021, with pulser-data overlay.

Generation as in wab_gen_to_recon_job.py.
Pulser overlay:
  ExtractEventsWithHitAtHodoEcal (>=1 hodoscope hit, no spacing)
  -> Overlay.lcsim (each MC event gets the next pulser-data event)
  -> FilterBunches (no cuts, 250 bunches between events)
  -> readout (PhysicsRun2021TrigSinglesWithPulserDataMerging) -> recon -> MiniDST.

Job param **pulser_file**: pulser-data LCIO file, read in place (not copied).
It must have more events than pass the hodoscope/ECal filter.
"""
from hpsmc.generators import MG5, StdHepConverter
from hpsmc.tools import SLIC, JobManager, FilterBunches, BeamCoords, ExtractEventsWithHitAtHodoEcal

from hpsmc.tools import ProcessMiniDst

job.description = 'WAB gen to recon with 2021 pulser-data overlay'

## Per-job random seed. SLIC does not read the job-param seed and would use seed 1 in every job.
seed = job.params['seed'] if 'seed' in job.params else 1

if 'pulser_file' not in job.params:
    raise Exception("Missing required job parameter pulser_file")
pulser_file = job.params['pulser_file']

## Generate WAB events in MG5 (unweighted events are the first output)
mg = MG5(name='WAB', event_types=['unweighted'])   # WAB writes no weighted-events file

## Convert LHE output to stdhep (EGS5 lhe_v1: transport through the target)
cnv = StdHepConverter()

## Rotate events into beam coords (beam spot, rotation, target position from the job params)
rot = BeamCoords(seed=seed)

## Simulate events in SLIC
sim = SLIC(seed=seed)

## Keep events with >=1 hodoscope hit (and ECal hits); no spacing yet
filter_events = ExtractEventsWithHitAtHodoEcal(inputs=sim.output_files(), outputs=["wab_filt.slcio"],
                                               event_interval=0, num_hodo_hits=1)

## Overlay each MC event with one pulser-data event
overlay = JobManager(steering='overlay', inputs=filter_events.output_files(),
                     overlay_file=pulser_file, outputs=["wab_pulser.slcio"],
                     ignore_job_params=['nevents'])

## Insert 250 empty bunches between overlaid events
space_overlay = FilterBunches(inputs=overlay.output_files(), outputs=["wab_pulser_spaced.slcio"],
                              filter_no_cuts=True, filter_event_interval=250)

## Readout with pulser-data merging, singles2 + singles3 triggers
readout = JobManager(steering='readout', inputs=space_overlay.output_files(),
                     outputs=["wab_pulser_readout.slcio"], ignore_job_params=['nevents'])

## Run physics reconstruction
recon = JobManager(steering='recon', inputs=readout.output_files(),
                   outputs=["wab_pulser_recon.slcio"], ignore_job_params=['nevents'])

## One tag per step output (output_files in the job json chooses which ones are copied out):
job.ptag('lhe', 'WAB_unweighted_events.lhe.gz')       # MadGraph events
job.ptag('conv', 'WAB_unweighted_events.stdhep')               # after lhe_v1 (EGS5 target transport)
job.ptag('rot', 'WAB_unweighted_events_rot.stdhep')                # after BeamCoords = SLIC input
job.ptag('sim', 'WAB_unweighted_events_rot.slcio')                # SLIC output
job.ptag('filt', 'wab_filt.slcio')                    # after ExtractEventsWithHitAtHodoEcal
job.ptag('overlay', 'wab_pulser.slcio')               # MC + pulser data merged
job.ptag('spaced', 'wab_pulser_spaced.slcio')         # after FilterBunches spacing
job.ptag('readout', 'wab_pulser_readout.slcio')
job.ptag('recon', 'wab_pulser_recon.slcio')

## MiniDST from the recon file (make_mini_dst from [ProcessMiniDst] minidst_install_dir in .hpsmc)
mdst = ProcessMiniDst(inputs=['wab_pulser_recon.slcio'], outputs=['wab_pulser_recon_minidst.root'], minidst_args=['-a'])
job.ptag('minidst', 'wab_pulser_recon_minidst.root')

job.add([mg, cnv, rot, sim, filter_events, overlay, space_overlay, readout, recon, mdst])
