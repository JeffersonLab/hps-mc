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

Run one with:

    cd examples/tritrig_gen_to_recon
    hps-mc-job run tritrig_gen_to_recon job.json

For the pulser jobs, set `pulser_file` in `job.json` to a pulser-data LCIO file first.
The older examples are in `examples/archive`.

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