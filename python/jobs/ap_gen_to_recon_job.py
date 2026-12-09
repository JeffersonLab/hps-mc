"""!
@file ap_gen_to_recon_job.py

A' generation to MiniDST, 2021, no pulser overlay.

MG5 (ap) -> A' decay (job param **ap_decay_dist**, default lhe_uniform) -> BeamCoords -> SLIC ->
FilterBunches (ECal-energy cut, 250 bunches between events) -> readout -> recon -> MiniDST.
"""
from hpsmc.generators import MG5, StdHepConverter
from hpsmc.tools import ProcessMiniDst, DisplaceTime, Unzip, BeamCoords, AddMotherFullTruth, SLIC, FilterBunches, JobManager

job.description = 'ap gen to recon'

## Per-job random seed. SLIC does not read the job-param seed and would use seed 1 in every job.
seed = job.params['seed'] if 'seed' in job.params else 1

if 'nevents' in job.params:
    nevents = job.params['nevents']
else:
    nevents = 10000

## Generate A' in MG5
mg = MG5(name='ap', event_types=['unweighted'])

if 'ap_decay_dist' in job.params:
    ap_decay_dist = job.params['ap_decay_dist']
else:
    ap_decay_dist = "lhe_uniform"

## Unzip the LHE events to a local file
unzip = Unzip(inputs=["ap_unweighted_events.lhe.gz"], outputs=["ap_unweighted_events.lhe"])

if ap_decay_dist == "lhe_uniform":
    cnv = StdHepConverter(name="lhe_uniform", inputs=["ap_unweighted_events.lhe"])
elif ap_decay_dist == "lhe_prompt":
    cnv = StdHepConverter(name="lhe_prompt", inputs=["ap_unweighted_events.lhe"])
elif ap_decay_dist == "displace_time":
    if 'ctau' in job.params:
        ## DisplaceTime handles the A' (PDG 622): exponential proper decay length, mean ctau [mm].
        ## (DisplaceUni only handles SIMP rho_D 625 / iDM, so it left every A' prompt.)
        cnv = DisplaceTime(seed=seed, inputs=["ap_unweighted_events.lhe"])
    else:
        logger.error("Missing parameter ctau")
else:
    logger.error("Invalid ap decay distribution: ap_decay_dist = %s" % ap_decay_dist)

## Truth label: only for lhe_uniform. The EGS5 lhe_uniform converter drops MG5's A' and makes the
## recoil e- the mother of the e+e-; AddMotherFullTruth then adds ONE PDG-622 stand-in (mother of
## the e+e-, vertex = decay point) + a 623 placeholder (mother of the recoil e-) and fixes that.
## displace_time keeps MG5's real A' (with its e+e- daughters), so it gets no label
## (a label there would duplicate the A').
if ap_decay_dist == "lhe_uniform":
    mom = AddMotherFullTruth(inputs=["ap_unweighted_events.stdhep", unzip.output_files()[0]], outputs=["ap_mom.stdhep"])
    rot_input = mom.output_files()
else:
    mom = None
    rot_input = ["ap_unweighted_events.stdhep"]

rot = BeamCoords(seed=seed, inputs=rot_input, outputs=["ap_rot.stdhep"])

## Simulate signal events
slic = SLIC(seed=seed, nevents=nevents + 1, inputs=rot.output_files(), outputs=["ap.slcio"])

## insert empty bunches expected by pile-up simulation
filter_bunches = FilterBunches()

## Run simulated events in readout to generate triggers
## ignore job param nevents so readout sees ALL filtered bunches (no -n)
readout = JobManager(steering='readout', ignore_job_params=['nevents'])

## Run physics reconstruction
recon = JobManager(steering='recon', ignore_job_params=['nevents'])

## Set persistency tags for output files
job.ptag('lhe', 'ap_unweighted_events.lhe.gz')
job.ptag('sim', 'ap.slcio')
job.ptag('readout', 'ap_filt_readout.slcio')
job.ptag('recon', 'ap_filt_readout_recon.slcio')

## MiniDST from the recon file (make_mini_dst from [ProcessMiniDst] minidst_install_dir in .hpsmc)
mdst = ProcessMiniDst(inputs=['ap_filt_readout_recon.slcio'], outputs=['ap_filt_readout_recon_minidst.root'], minidst_args=['-a'])
job.ptag('minidst', 'ap_filt_readout_recon_minidst.root')

job.add([c for c in [mg, unzip, cnv, mom, rot, slic, filter_bunches, readout, recon, mdst] if c is not None])
