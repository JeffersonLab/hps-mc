Examples  {#examples}
========

Each directory has one `job.json` for the job script of the same name in `python/jobs`:

| example                     | sample                                  |
|-----------------------------|-----------------------------------------|
| ap_gen_to_recon             | A' 100 MeV, 2021                        |
| ap_pulser_gen_to_recon      | A' 120 MeV + pulser overlay, 2021       |
| tritrig_gen_to_recon        | tritrig, 2021                           |
| tritrig_pulser_gen_to_recon | tritrig + pulser overlay, 2021          |
| wab_gen_to_recon            | WAB, 2021                               |
| wab_pulser_gen_to_recon     | WAB + pulser overlay, 2021              |
| bh_gen_to_recon             | Bethe-Heitler, 2021                     |
| bh_pulser_gen_to_recon      | Bethe-Heitler + pulser overlay, 2021    |
| fee_gen_to_recon            | FEE (example json: 2019)                |
| lhe_gen                     | RAD, pair mass >= 200 MeV slice, 2021 (stage 1 of 3) |
| lhe_to_slic                 | RAD LHE -> SLIC, LHE truth + radiation, 2021 (stage 2) |
| slic_pulser_to_recon        | SLIC -> pulser overlay -> recon -> hpstr, 2021 (stage 3) |

Run one with:

    cd examples/tritrig_gen_to_recon
    hps-mc-job run tritrig_gen_to_recon job.json

For the pulser jobs, set `pulser_file` in `job.json` to a pulser-data LCIO file first.
The older examples are in `examples/archive`.

#### Mass-sliced samples (staged)    {#massslices}
`lhe_gen`, `lhe_to_slic` and `slic_pulser_to_recon` run the chain in three jobs, so the LHE and SLIC files can be
reused and each stage sized separately. They were used for the 2021 tritrig/WAB/RAD productions at 3.74 GeV
(run 14272) and 1.92 GeV (run 14629). The examples form one chain (each reads the previous one's output):

    cd examples/lhe_gen && hps-mc-job run lhe_gen job.json
    cd ../lhe_to_slic && hps-mc-job run lhe_to_slic job.json
    cd ../slic_pulser_to_recon && hps-mc-job run slic_pulser_to_recon job.json   # set the pulser file first

**Slicing.** The optional MadGraph job parameter `run_card_overrides` replaces run-card values (an unknown name is an
error), e.g. `{"mmaxeemin": 0.2}` for pair mass >= 200 MeV. All slicing parameters are off by default.

| process | slicing variable s (GeV)                                   | run-card parameters                    |
|---------|------------------------------------------------------------|----------------------------------------|
| RAD     | max(m(e+e-), m(e+mu-)); the mu- stands in for the recoil e- | `mmaxeemin`, `mmaxeemax`, `esummaxmin` |
| tritrig | max(m(e+e-_1), m(e+e-_2))                                  | `mmaxeemin`, `mmaxeemax`, `esummaxmin` |
| WAB     | m(e-, gamma)                                               | `mmff`, `mmffmax`                      |

s bounds the reconstructed V0 mass whichever e- the V0 uses. `esummaxmin` is a minimum on the largest e+ pair energy
sum. A maximum of `-1` means no upper limit. The run cards are chosen by `run_params` (`Cards/run_card_<run_params>.dat`,
e.g. `3pt74`, `1pt92`).

**Truth and radiation (`lhe_to_slic`).** `"add_lhe_truth": true` keeps the generated particles in the event record as
generator-status-3 copies, which the weights need. `"lhe_radiation": true` adds the QED radiation missing from the
tree-level LHE (`hpsmc.lhe_radiate`; set `lhe_radiation` to a dict to change its options). For 2021 at 1.92 GeV
(8 um target) give the target in radiation lengths, `{"target_x0": 0.002283}`; the default is 20 um W.

**Combining slices.** Slices may overlap (e.g. an inclusive sample plus s >= 100 and s >= 200 MeV). Weight every
event by its truth s, not by the file it came from: `hps-mc-slice-weights` computes the luminosity of each piece from
a manifest of the files you processed and the weight w(s) = 1 / (sum of the luminosities of the pieces with
lo <= s). Use the number of generated events behind each file, not the ntuple entries. Events without generator
truth cannot be weighted correctly; count them and treat them explicitly. In Python: `hpsmc.slice_weights`.

**Pulser overlay.** `slic_pulser_to_recon` takes one pulser-data file per job and stops if it runs out of overlay
events, so use a pulser file with more events than pass the hodoscope/ECal filter (one SLIC file of 10k tritrig events
gives about 1600 at 1.92 GeV).

#### Job parameters    {#params}
Each job in hps-mc is run with a `job.json` parameter list. These configuration files contain several parameters, the most common of which are explained below.

| param            |                                                                                        |
|------------------|----------------------------------------------------------------------------------------|
| input_files      | input files used by job:<br>"input_file": "internal_input_name"                        |
| output_files     | files that are written to the output_dir:<br>"internal_output_name": "output_file"     |
| output_dir       | output directory                                                                       |
| nevents          | number of events generated/processed                                                   |
| bunches          | number of bunches?                                                                     |
| seed             | seed for random number generation                                                      |
| target_z         | z position of target                                                                   |
| target_thickness | target thickness in cm                                                                 |
| num_electrons    | number of electrons per bunch                                                          |
| beam_energy      | beam energy in MeV                                                                     |
| run_number       | run number                                                                             |

#### Job template
Some examples include a job template (`job.json.tmpl`) and a script (`mkjobs.sh`) to create a `jobs.json` file that contains the configuration for multiple jobs. The template uses several variables that are defined in `vars.json`. There is a dedicated example directory for using the job template, @subpage jobtemplate.