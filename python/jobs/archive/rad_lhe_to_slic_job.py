"""!
@file rad_lhe_to_slic_job.py

Radiative (rad) events from a pre-generated LHE file through SLIC.

"""
from hpsmc.generators import StdHepConverter
from hpsmc.tools import Unzip, AddMotherFullTruth, AddLHETruth, BeamCoords, SLIC, LHERadiate

job.description = 'rad from LHE to slic'

## Pre-generated LHE mapped in by the job JSON
inputs = list(job.input_files.values())

nevents = job.params.get('nevents', 10000)

## EGS5 LHE->StdHep converter
converter = job.params.get('lhe_converter', 'lhe_rad')

## Unzip the LHE events to a local file
unzip = Unzip(inputs=inputs, outputs=['rad.lhe'])

## Optionally add the QED radiation missing from the tree-level LHE (job param lhe_radiation: true, or a dict of
## hpsmc.lhe_radiate options). Only the converter input is radiated; the truth tools keep the original LHE.
lhe_radiation = job.params.get('lhe_radiation', False)
rad = LHERadiate(options=lhe_radiation if isinstance(lhe_radiation, dict) else None,
                 inputs=inputs, outputs=['rad_radiated.lhe'])
cnv_inputs = rad.output_files() if lhe_radiation else inputs

## Convert LHE output to stdhep, propagating particles through the target
cnv = StdHepConverter(name=converter, inputs=cnv_inputs)

## Add mother particles to tag trident particles
mom = AddMotherFullTruth(inputs=[cnv.output_files()[0], unzip.output_files()[0]],
                         outputs=['rad_mom.stdhep'])

## Optionally append the LHE particles as status-3 copies (exact generated kinematics, e.g. for mass slicing)
add_lhe_truth = job.params.get('add_lhe_truth', False)
truth = AddLHETruth(inputs=[mom.output_files()[0], unzip.output_files()[0]], outputs=['rad_mom_truth.stdhep'])

## Rotate events into beam coords
rot = BeamCoords(inputs=(truth if add_lhe_truth else mom).output_files(), outputs=['rad_mom_rot.stdhep'])

## SLIC
slic = SLIC(inputs=rot.output_files(), outputs=['rad_mom_rot.slcio'],
            nevents=nevents + 1)

## Run the job
job.add([unzip] + ([rad] if lhe_radiation else []) + [cnv, mom] + ([truth] if add_lhe_truth else []) + [rot, slic])
