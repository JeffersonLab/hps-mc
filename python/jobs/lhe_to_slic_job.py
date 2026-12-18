"""!
@file lhe_to_slic_job.py

Pre-generated LHE events (tritrig, WAB or RAD) through SLIC. Second stage of the staged mass-sliced production
(lhe_gen -> lhe_to_slic -> slic_pulser_to_recon); see examples/lhe_to_slic and the "Mass-sliced samples" section of
the examples documentation.

Chain:
  [LHERadiate] -> StdHepConverter (EGS5 target transport) -> mother tagging -> [AddLHETruth] -> BeamCoords -> SLIC

Job params:
  **process**         tritrig, wab or rad (case does not matter). Sets the defaults below.
  **lhe_converter**   EGS5 LHE converter (default lhe_v1; lhe_rad for rad, which tags the recoil and the pair).
  **add_lhe_truth**   true: append the original LHE particles as generator-status-3 copies, i.e. the exact
                      generated kinematics, needed to weight mass-sliced samples (hpsmc.slice_weights). Default false.
  **lhe_radiation**   true, or a dict of hpsmc.lhe_radiate options: add the QED radiation missing from the tree-level
                      LHE before the converter. The truth tools keep the original LHE. Default false.
  **seed**            passed to LHERadiate, BeamCoords and SLIC.
  **nevents**         events to simulate; set it to the number of events in the LHE file to simulate all of it.
  plus the usual beam/target/detector params (beam_energy, target_*, beam_sigma_*, beam_rot_*, detector, run_number).

The input file is the first entry of input_files (.lhe.gz or plain .lhe). Output files are named after the process,
e.g. tritrig_mom_rot.slcio; they also have persistency tags (lhe_radiated, conv, mom, truth, rot, sim).
"""
from hpsmc.generators import StdHepConverter
from hpsmc.tools import Unzip, AddMother, AddMotherFullTruth, AddLHETruth, BeamCoords, SLIC, LHERadiate

## Per process: file tag, default EGS5 converter, mother tagging (full truth needs the LHE), SLIC event count offset.
## These reproduce the earlier tritrig_prep_and_slic, wab_lhe_to_slic and rad_lhe_to_slic jobs exactly.
PROCESSES = {
    'tritrig': dict(tag='tritrig', converter='lhe_v1', full_truth_mother=True, slic_extra_event=False),
    'wab': dict(tag='wab', converter='lhe_v1', full_truth_mother=False, slic_extra_event=True),
    'rad': dict(tag='rad', converter='lhe_rad', full_truth_mother=True, slic_extra_event=True),
}

if 'process' not in job.params:
    raise Exception("Missing required job parameter 'process' (one of %s)" % ', '.join(sorted(PROCESSES)))
process = str(job.params['process']).lower()
if process not in PROCESSES:
    raise Exception("Unknown process '%s' (one of %s)" % (job.params['process'], ', '.join(sorted(PROCESSES))))
cfg = PROCESSES[process]
tag = cfg['tag']

job.description = '%s from LHE to SLIC' % tag

seed = job.params['seed'] if 'seed' in job.params else 1
nevents = job.params.get('nevents', 10000)
converter = job.params.get('lhe_converter', cfg['converter'])
add_lhe_truth = job.params.get('add_lhe_truth', False)
lhe_radiation = job.params.get('lhe_radiation', False)

## Pre-generated LHE mapped in by the job JSON
inputs = list(job.input_files.values())
if len(inputs) != 1:
    raise Exception("Expected exactly one LHE input file in input_files, got %d" % len(inputs))

## Plain LHE copy for the truth tools (.lhe.gz is unzipped, a plain .lhe is copied)
unzip = Unzip(inputs=inputs, outputs=['%s.lhe' % tag])
need_unzip = cfg['full_truth_mother'] or add_lhe_truth

## Optional QED radiation; only the converter input is radiated
rad = LHERadiate(options=lhe_radiation if isinstance(lhe_radiation, dict) else None, seed=seed,
                 inputs=inputs, outputs=['%s_radiated.lhe' % tag])
cnv_inputs = rad.output_files() if lhe_radiation else inputs

## LHE -> StdHep, propagating the particles through the target
cnv = StdHepConverter(name=converter, inputs=cnv_inputs, outputs=['%s.stdhep' % tag])

## Mother particles: tritrig and rad tag the trident/pair and recoil trees from the LHE, wab adds one mother
if cfg['full_truth_mother']:
    mom = AddMotherFullTruth(inputs=[cnv.output_files()[0], unzip.output_files()[0]], outputs=['%s_mom.stdhep' % tag])
else:
    mom = AddMother(inputs=cnv.output_files(), outputs=['%s_mom.stdhep' % tag])

## Optional generator-level truth (status-3 copies of the LHE particles)
truth = AddLHETruth(inputs=[mom.output_files()[0], unzip.output_files()[0]], outputs=['%s_mom_truth.stdhep' % tag])

## Rotate into beam coordinates
rot = BeamCoords(seed=seed, inputs=(truth if add_lhe_truth else mom).output_files(), outputs=['%s_mom_rot.stdhep' % tag])

## SLIC
sim = SLIC(seed=seed, inputs=rot.output_files(), outputs=['%s_mom_rot.slcio' % tag],
           **({'nevents': nevents + 1} if cfg['slic_extra_event'] else {}))

job.ptag('lhe_radiated', '%s_radiated.lhe' % tag)
job.ptag('conv', '%s.stdhep' % tag)
job.ptag('mom', '%s_mom.stdhep' % tag)
job.ptag('truth', '%s_mom_truth.stdhep' % tag)
job.ptag('rot', '%s_mom_rot.stdhep' % tag)
job.ptag('sim', '%s_mom_rot.slcio' % tag)

job.add(([unzip] if need_unzip else []) + ([rad] if lhe_radiation else []) + [cnv, mom] +
        ([truth] if add_lhe_truth else []) + [rot, sim])
