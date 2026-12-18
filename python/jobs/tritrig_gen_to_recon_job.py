"""!
@file tritrig_gen_to_recon_job.py

Tritrig generation to MiniDST, 2021, no pulser overlay.

MG5 (tritrig) -> lhe_v1 -> AddMother -> BeamCoords -> SLIC ->
FilterBunches (ECal-energy cut, 250 bunches between events) -> readout -> recon -> MiniDST.
"""
from hpsmc.generators import MG5, StdHepConverter
from hpsmc.tools import SLIC, JobManager, FilterBunches, BeamCoords, AddMother

from hpsmc.tools import ProcessMiniDst

job.description = 'tritrig gen to recon'

## Per-job random seed. SLIC does not read the job-param seed and would use seed 1 in every job.
seed = job.params['seed'] if 'seed' in job.params else 1

## Generate tritrig in MG5
mg = MG5(name='tritrig')

## Convert LHE output to stdhep
stdhep_cnv = StdHepConverter()

## Add mother particle to tag trident particles
mom = AddMother()

## Rotate events into beam coords
rot = BeamCoords(seed=seed)

## generate events in slic
sim = SLIC(seed=seed)

## insert empty bunches expected by pile-up simulation
filter_bunches = FilterBunches()

## Run simulated events in readout to generate triggers
readout = JobManager(steering='readout', ignore_job_params=['nevents'])

## Run physics reconstruction
recon = JobManager(steering='recon', ignore_job_params=['nevents'])

## Set persistency tags for output files
job.ptag('gen', 'tritrig_unweighted_events_mom_rot.stdhep')
job.ptag('sim', 'tritrig_unweighted_events_mom_rot.slcio')
job.ptag('readout', 'tritrig_unweighted_events_mom_rot_filt_readout.slcio')
job.ptag('recon', 'tritrig_unweighted_events_mom_rot_filt_readout_recon.slcio')

## Add job components -- stops at recon, no HPSTR
## MiniDST from the recon file (make_mini_dst from [ProcessMiniDst] minidst_install_dir in .hpsmc)
mdst = ProcessMiniDst(inputs=['tritrig_unweighted_events_mom_rot_filt_readout_recon.slcio'], outputs=['tritrig_unweighted_events_mom_rot_filt_readout_recon_minidst.root'], minidst_args=['-a'])
job.ptag('minidst', 'tritrig_unweighted_events_mom_rot_filt_readout_recon_minidst.root')

job.add([mg, stdhep_cnv, mom, rot, sim, filter_bunches, readout, recon, mdst])
