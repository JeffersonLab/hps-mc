"""!
@file slic_pulser_to_recon_job.py

Overlay SLIC events with pulser data, then readout, reconstruction and conversion to an hpstr ntuple. Third stage of
the staged mass-sliced production (lhe_gen -> lhe_to_slic -> slic_pulser_to_recon); see examples/slic_pulser_to_recon.

Chain:
  ExtractEventsWithHitAtHodoEcal (>=1 hodoscope hit, no spacing) -> Overlay.lcsim (each MC event gets the next
  pulser-data event) -> FilterBunches (no cuts, 250 bunches between events) -> readout -> recon -> HPSTR (cnv)

Input files (input_files): the SLIC file(s) under a local name containing "signal" (e.g. signal_1.slcio) and one
pulser-data file under a local name containing "pulser" (pulser.slcio, or a name containing "evio" for raw EVIO,
which is converted first). The pulser file must have more events than pass the hodoscope/ECal filter, otherwise
the overlay stops with "Ran out of overlay events".

Job params: detector, run_number, steering_files (overlay, readout, recon; and evio_to_lcio for EVIO pulser input),
config_files (cnv), seed, nevents (-1 for all events), filter_* (FilterBunches), year, is_data, tracking.

Outputs: signal_pulser_recon.slcio and signal_pulser_recon.root (persistency tags recon, ntuple; also filt, overlay,
spaced, readout).
"""


from hpsmc.tools import ExtractEventsWithHitAtHodoEcal, EvioToLcio, JobManager, FilterBunches, LCIOCount, HPSTR

job.description = 'SLIC events with pulser-data overlay to recon and hpstr ntuple'

## Get job input file targets
inputs = list(job.input_files.values())

## Input signal events (slcio format)
signal_file_name = []

## Input pulser events (evio format)
pulser_file_name = []

for input in inputs:
    if "signal" in input:
        signal_file_name.append(input)
    if "pulser" in input:
        pulser_file_name.append(input)

## Check for expected input file targets
if len(signal_file_name) == 0:
    raise Exception("Missing required input file(s) for signal")
if len(pulser_file_name) == 0:
    raise Exception("Missing required input file(s) for pulser data")

## Detect pulser input format by checking if 'evio' appears anywhere in the file name
pulser_is_evio = 'evio' in pulser_file_name[0]

## Base name of intermediate signal files
signal_name = 'signal'

## Base pulser of intermediate pulser files
pulser_name = 'pulser'

## Base name of merged files
signal_pulser_name = 'signal_pulser'

## Filter signal events and catenate files before overlaying with pulser data
filter_events = ExtractEventsWithHitAtHodoEcal(inputs=signal_file_name,
                                               outputs=['%s_filt.slcio' % signal_name],
                                               event_interval=0, num_hodo_hits=1)

## Count filtered events
count_filter = LCIOCount(inputs=filter_events.output_files())

## Convert evio to lcio for raw pulser data
evio_to_lcio = EvioToLcio(steering='evio_to_lcio', inputs=pulser_file_name, output=['%s.slcio' % pulser_name])

## Count pulser events
count_pulser = LCIOCount(inputs=evio_to_lcio.output_files())

## Overlay signal with pulser data
overlay = JobManager(steering='overlay',
                     inputs=filter_events.output_files(),
                     overlay_file=pulser_file_name[0],
                     outputs=['%s.slcio' % signal_pulser_name])

## Space overlaid events
space_overlay = FilterBunches(inputs=overlay.output_files(),
                              filter_no_cuts=True,
                              outputs=['%s_spaced.slcio' % signal_pulser_name],
                              filter_event_interval=250)

## Print number of merged events
count_space_overlay = LCIOCount(inputs=space_overlay.output_files())

## Run simulated events in readout to generate triggers
readout = JobManager(steering='readout',
                     inputs=space_overlay.output_files(),
                     outputs=['%s_readout.slcio' % signal_pulser_name])

## Print number of readout events
count_readout = LCIOCount(inputs=readout.output_files())

## Run physics reconstruction
recon = JobManager(steering='recon',
                   inputs=readout.output_files(),
                   outputs=['%s_recon.slcio' % signal_pulser_name])

## Print number of recon events
count_recon = LCIOCount(inputs=recon.output_files())

## Convert LCIO to ROOT
cnv = HPSTR(inputs=recon.output_files(), cfg='cnv')

## Add the components
if pulser_is_evio:
    job.add([filter_events, count_filter, evio_to_lcio, overlay, space_overlay,
             count_space_overlay, readout, count_readout, recon, count_recon, cnv])
else:
    job.add([filter_events, count_filter, overlay, space_overlay,
             count_space_overlay, readout, count_readout, recon, count_recon, cnv])

job.ptag('filt', '%s_filt.slcio' % signal_name)
job.ptag('overlay', '%s.slcio' % signal_pulser_name)
job.ptag('spaced', '%s_spaced.slcio' % signal_pulser_name)
job.ptag('readout', '%s_readout.slcio' % signal_pulser_name)
job.ptag('recon', '%s_recon.slcio' % signal_pulser_name)
job.ptag('ntuple', '%s_recon.root' % signal_pulser_name)
