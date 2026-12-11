"""!
@file fee_gen_to_recon_job.py

FEE (full-energy electron) generation to MiniDST. The year (beam energy, detector, steering files) is set in the job json.

EGS5 beam -> BeamCoords -> RandomSample -> SLIC -> event spacing (250 bunches) -> readout -> recon -> MiniDST.
"""
from hpsmc.generators import EGS5
from hpsmc.tools import BeamCoords, RandomSample, SLIC, ExtractEventsWithHitAtHodoEcal, JobManager

from hpsmc.tools import ProcessMiniDst

job.description = 'FEE gen to recon'

## Get job input file targets
inputs = list(job.input_files.values())

if 'nevents' in job.params:
    nevents = job.params['nevents']
else:
    nevents = 250000

## Per-job random seed. SLIC does not read the job-param seed and would use seed 1 in every job.
seed = job.params['seed'] if 'seed' in job.params else 1

## Generate beam
egs5 = EGS5(name="beam_v7_%s" % job.params['run_params'])

## Rotate events into beam coordinates
rot = BeamCoords(seed=seed)

## Sample events into new stdhep file
sample = RandomSample()

## Simulate events
slic = SLIC(nevents=nevents + 1, seed=seed)

## Space signal events
space_events = ExtractEventsWithHitAtHodoEcal(event_interval=250, num_hodo_hits=0)

## Run simulated events in readout to generate triggers
readout = JobManager(steering='readout', ignore_job_params=['nevents'])

## Run physics reconstruction
recon = JobManager(steering='recon', ignore_job_params=['nevents'])

## Set persistency tags for output files
job.ptag('sim', 'beam_rot_sampled.slcio')
job.ptag('readout', 'beam_rot_sampled_filt_readout.slcio')
job.ptag('recon', 'beam_rot_sampled_filt_readout_recon.slcio')

## Run the job
## MiniDST from the recon file (make_mini_dst from [ProcessMiniDst] minidst_install_dir in .hpsmc)
mdst = ProcessMiniDst(inputs=['beam_rot_sampled_filt_readout_recon.slcio'], outputs=['beam_rot_sampled_filt_readout_recon_minidst.root'], minidst_args=['-a'])
job.ptag('minidst', 'beam_rot_sampled_filt_readout_recon_minidst.root')

job.add([egs5, rot, sample, slic, space_events, readout, recon, mdst])
