"""!
@file wab_lhe_to_slic_job.py

Wide-angle bremsstrahlung (WAB) events from a pre-generated LHE file through SLIC.

Same chain as the 2021 central WAB production (wab_prep_and_slic): LHE -> StdHep with the
default EGS5 converter (propagates the particles through the target), AddMother, BeamCoords, SLIC.
"""
from hpsmc.generators import StdHepConverter
from hpsmc.tools import Unzip, AddMother, AddLHETruth, BeamCoords, SLIC

job.description = 'wab from LHE to slic'

## Pre-generated LHE mapped in by the job JSON
inputs = list(job.input_files.values())

## Events to simulate: set to the number of events in the LHE file to simulate all of it
nevents = job.params.get('nevents', 10000)

## EGS5 LHE->StdHep converter
converter = job.params.get('lhe_converter', 'lhe_v1')

## Convert LHE output to stdhep, propagating particles through the target
cnv = StdHepConverter(name=converter, inputs=inputs, outputs=['wab.stdhep'])

## Add mother particle
mom = AddMother(inputs=cnv.output_files(), outputs=['wab_mom.stdhep'])

## Optionally append the LHE particles as status-3 copies (exact generated kinematics, e.g. for mass slicing)
add_lhe_truth = job.params.get('add_lhe_truth', False)
unzip = Unzip(inputs=inputs, outputs=['wab.lhe'])
truth = AddLHETruth(inputs=[mom.output_files()[0], unzip.output_files()[0]], outputs=['wab_mom_truth.stdhep'])

## Rotate events into beam coords
rot = BeamCoords(inputs=(truth if add_lhe_truth else mom).output_files(), outputs=['wab_mom_rot.stdhep'])

## SLIC
slic = SLIC(inputs=rot.output_files(), outputs=['wab_mom_rot.slcio'],
            nevents=nevents + 1)

## Run the job
job.add(([unzip] if add_lhe_truth else []) + [cnv, mom] + ([truth] if add_lhe_truth else []) + [rot, slic])
