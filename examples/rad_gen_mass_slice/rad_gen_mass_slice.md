Mass-sliced radiative event generation {#radgenmassslice}
======================================

Same job as the [rad_gen example](@ref radgen) (`rad_gen_job.py`), but each job can restrict the
pair mass to a window, so the high-mass tail can be populated without generating the whole
spectrum.

#### Slicing parameters
Windows are set through the optional MadGraph job parameter `run_card_overrides`, which replaces
values of parameters already present in the run card (an unknown name is an error):

    "run_card_overrides": {"mmaxeemin": 0.2, "mmaxeemax": 0.3}

The slicing variable is chosen so that it bounds the reconstructed V0 mass whichever e- the
V0 uses:

| Sample  | Variable (GeV)                                              | Run card parameters                    |
|---------|-------------------------------------------------------------|----------------------------------------|
| RAD     | max(m(e+e-), m(e+mu-)); the mu- stands in for the recoil e- | `mmaxeemin`, `mmaxeemax`, `esummaxmin` |
| tritrig | max(m(e+e-_1), m(e+e-_2))                                   | `mmaxeemin`, `mmaxeemax`, `esummaxmin` |
| WAB     | m(e-, gamma); m(e-e+) <= m(e-, gamma) after conversion      | `mmff`, `mmffmax`                      |

`esummaxmin` is a minimum on the largest e+ pair energy sum, which bounds the reconstructed psum.
For WAB, E(e-) + E(gamma) is always the beam energy, so `eftot` does not cut anything.
A maximum of `-1` means no upper limit. All slicing parameters default to "off", so jobs
without `run_card_overrides` generate exactly as before.

In `vars.json`, each `mass_slice` entry is `[tag, min, max]`; the tag goes into the output file
names. A slice with both values unset (`0.0, -1.0`) adds no overrides, giving the
standard inclusive sample.

#### Combining slices
- Weight each slice by its own cross section (the LHE `<init>` block). Single-job cross sections
  scatter more than the quoted MadGraph error, so use the mean over many jobs.
- Keep the slices disjoint in the truth slicing variable and cover the whole range. For
  example, veto truth max-pair mass > 0.2 GeV in the inclusive sample and add a
  `mmaxeemin = 0.2` slice.

#### Running
    ./mkjobs.sh            # one job per slice (or ./mkjobs.sh N for N per slice)
    mkdir -p logs
    sbatch --array=1-3 -o logs/%A_%a.log run_slurm.sh
