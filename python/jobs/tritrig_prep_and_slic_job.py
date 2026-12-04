"""!
@file tritrig_prep_and_slic_job.py

Add mother particle information to tritrig events and rotate them into beam coordinates before simulating detector response using slic.
"""
from hpsmc.generators import StdHepConverter
from hpsmc.tools import Unzip, AddMotherFullTruth, AddLHETruth, BeamCoords, SLIC, LHERadiate

job.description = 'Convert tritrig events to StdHep and simulate detector response'

## Get job input file targets
inputs = list(job.input_files.values())

## Unzip the LHE events to a local file
unzip = Unzip(inputs=inputs, outputs=["tritrig.lhe"])

## Optionally add the QED radiation missing from the tree-level LHE (job param lhe_radiation: true, or a dict of
## hpsmc.lhe_radiate options). Only the converter input is radiated; the truth tools keep the original LHE.
lhe_radiation = job.params.get('lhe_radiation', False)
rad = LHERadiate(options=lhe_radiation if isinstance(lhe_radiation, dict) else None,
                 inputs=inputs, outputs=['tritrig_radiated.lhe'])
cnv_inputs = rad.output_files() if lhe_radiation else inputs

## Convert LHE output to stdhep
cnv = StdHepConverter(inputs=cnv_inputs, outputs=['tritrig.stdhep'])

## Add mother particle to tag trident particles
mom = AddMotherFullTruth(inputs=[cnv.output_files()[0], unzip.output_files()[0]], outputs=['tritrig_mom.stdhep'])

## Optionally append the LHE particles as status-3 copies (exact generated kinematics, e.g. for mass slicing)
add_lhe_truth = job.params.get('add_lhe_truth', False)
truth = AddLHETruth(inputs=['tritrig_mom.stdhep', unzip.output_files()[0]], outputs=['tritrig_mom_truth.stdhep'])

## Rotate events into beam coords
rot = BeamCoords(inputs=truth.output_files() if add_lhe_truth else ['tritrig_mom.stdhep'],
                 outputs=['tritrig_mom_rot.stdhep'])

## Simulate detector response
slic = SLIC(inputs=rot.output_files())

## Run the job
job.add([unzip] + ([rad] if lhe_radiation else []) + [cnv, mom] + ([truth] if add_lhe_truth else []) + [rot, slic])
