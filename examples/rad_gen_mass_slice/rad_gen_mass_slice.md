Mass-sliced radiative event generation {#radgenmassslice}
======================================

Same job as the [rad_gen example](@ref radgen) (`rad_gen_job.py`), but each job can restrict the
e+e- invariant mass to a window, so the high-mass tail can be populated without generating the
whole spectrum.

#### Mass slicing
The window is set through the optional MadGraph job parameter `run_card_overrides`, which
replaces values of existing run card parameters:

    "run_card_overrides": {"mmll": 0.2, "mmllmax": 0.3}

For RAD (`mu- n > a > mu- n e- e+`), the standard MadGraph `mmll`/`mmllmax` cuts (GeV) act only on
same-flavour l+l- pairs, i.e. on the true e+e- pair and not on the muon that stands in for the
recoil electron. They are also used as invariant-mass limits in the phase-space sampling, so the
generation stays efficient inside the window. `mmllmax = -1` means no upper limit.

Jobs without `run_card_overrides` produce the same run card as before.

In `vars.json`, each `mass_slice` entry is `[tag, mmll, mmllmax]`; the tag goes into the output
file names. A slice with both values unset (`0.0, -1.0`) adds no overrides, giving the
standard inclusive sample.

#### Combining slices
Weight each slice by its own cross section (the LHE `<init>` block or the `Integrated weight (pb)`
line in the banner). Keep the slices disjoint in truth e+e- mass, and cover the whole range.
For example, veto truth m(e+e-) > 0.2 GeV in the inclusive sample and add an `mmll = 0.2` slice.

#### Running
    ./mkjobs.sh            # one job per slice (or ./mkjobs.sh N for N per slice)
    mkdir -p logs
    sbatch --array=1-3 -o logs/%A_%a.log run_slurm.sh
