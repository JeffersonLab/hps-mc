"""! @package lhe_radiate
Add the QED radiation that tree-level MadGraph and the EGS5 LHE converters leave out.

MadGraph generates the hard process at the full beam energy, with no radiation. The EGS5 converters
(lhe_v1, lhe_rad) place the vertex at a uniform depth in the target and transport only the outgoing
particles through the rest of it. Three sources of energy loss are therefore missing, all of which
put events below the full-energy psum peak:

  - beam bremsstrahlung in the target before the vertex (external): u = ln(E0/E) ~ Gamma(b t_up, 1),
    b = 4/3, t_up = z * t_target, z ~ U(0, 1) (Bethe-Heitler straggling);
  - initial-state radiation of the beam (internal): energy fraction y = 1 - x drawn from the per-leg
    electron structure function with eta = beta/2 = (alpha/pi) (ln(Q^2/m_e^2) - 1);
  - final-state radiation of each outgoing charged lepton, same per-leg form.

Structure function (option structure):
  'kf' (default): Kuraev-Fadin to O(beta), the soft exponentiated part plus the first-order hard term,
        D(y) = eta (1 + 3 eta/4) y**(eta-1) - (eta/2)(2 - y), normalised to 1 on [0, 1]
        (sampled by accept-reject from eta y**(eta-1));
  'll': leading log only, D(y) = eta y**(eta-1), which overstates hard emission (per leg, P(y > 0.5)
        ~ eta ln 2 against ~ 0.57 eta for 'kf').

The beam losses multiply the momenta of all outgoing light particles by x = x_ext * x_isr (directions
kept; the heavy nucleus is left alone). This ignores how the cross section changes with the beam
energy, which is a small effect for losses of a few percent. Each final-state loss y takes y|p| from
the lepton. The emitted photons can be appended to the event as status-1 particles: the beam photon
along the beam axis, a final-state photon collinear with its lepton.

Q is the event's pair mass by default (max over e+e- pairings, or m(e-, gamma) when there is no e+),
or a fixed value. eta_scale (>= 0) multiplies eta, for tuning on the FEE peak tail; 0 switches the internal ISR/FSR
emission off (the target straggling stays).

The output is an LHE file with the same events in the same order; only the momenta change and photons
may be appended. Truth tools that identify particles by position or by the particle count (nup), such
as AddMotherFullTruth, and AddLHETruth (whose copies define the slicing variable), must keep reading
the ORIGINAL LHE file.

Usage: python3 -m hpsmc.lhe_radiate in.lhe[.gz] out.lhe[.gz] [options]
"""

import argparse
import gzip
import math
import random

ALPHA = 1.0 / 137.035999
M_E = 0.000511
## leptons treated as electrons: e, A'-decay labels 611, and the mu used as the beam stand-in in RAD
LEPTONS = {11, -11, 611, -611, 13, -13}
## 20 um W target in units of X0 (X0(W) = 0.3504 cm)
DEFAULT_TARGET_X0 = 0.002 / 0.3504
## MadGraph's fixed-target nucleus
NUCLEUS = 9000002


def _open(path, mode):
    return gzip.open(path, mode + 't') if path.endswith('.gz') else open(path, mode)


def eta(q_gev, eta_scale=1.0):
    """! Per-leg exponent of the leading-log electron structure function at scale Q [GeV]."""
    q = max(q_gev, 4 * M_E)
    return eta_scale * ALPHA / math.pi * (math.log(q * q / (M_E * M_E)) - 1.0)


def sample_x_ext(rng, t_target):
    """! Beam energy fraction left after straggling through a uniform fraction of the target."""
    if t_target <= 0:
        return 1.0
    shape = 4.0 / 3.0 * rng.random() * t_target
    if shape <= 0:
        return 1.0
    return math.exp(-rng.gammavariate(shape, 1.0))


def sample_y(rng, e, form='kf'):
    """! Radiated energy fraction for one leg, from the structure function 'kf' or 'll' (see the module doc).

    'll': P(y < Y) = Y**e, sampled as y = U**(1/e).
    'kf': propose y = U**(1/e) (density e y**(e-1)) and accept with probability
          1 - (2 - y) y**(1-e) / (2 (1 + 3e/4)), which is f / (c g) with c = 1 + 3e/4 and lies in [~0.5, 1].
    """
    if e <= 0:
        return 0.0  # eta_scale = 0: no internal emission
    while True:
        y = rng.random() ** (1.0 / e)
        if form == 'll':
            return y
        if rng.random() < 1.0 - (2.0 - y) * y ** (1.0 - e) / (2.0 * (1.0 + 0.75 * e)):
            return y


def _mass(a, b):
    m2 = (a[3] + b[3]) ** 2 - sum((a[i] + b[i]) ** 2 for i in range(3))
    return math.sqrt(max(m2, 0.0))


def pair_mass(parts):
    """! max m(e+, e-) over the pairings, or m(e-, gamma) if there is no e+; 0 if neither."""
    out = [p for p in parts if p['st'] == 1]
    pos = [p['p'] for p in out if p['id'] in (-11, -611)]
    ele = [p['p'] for p in out if p['id'] in (11, 611, 13)]
    gam = [p['p'] for p in out if p['id'] == 22]
    if pos and ele:
        return max(_mass(a, b) for a in pos for b in ele)
    if ele and gam:
        return max(_mass(a, b) for a in ele for b in gam)
    return 0.0


def radiate_event(parts, rng, opts):
    """! Apply the losses to one event (list of particle dicts); return the photons to append."""
    q = opts.q_gev if opts.q_gev else pair_mass(parts)
    if q <= 0:
        q = 1.0
    e = eta(q, opts.eta_scale)
    x = sample_x_ext(rng, opts.target_x0) * (1.0 - sample_y(rng, e, opts.structure) if opts.isr else 1.0)
    photons = []
    ebeam = None
    for p in parts:
        if p['st'] == -1 and p['id'] in LEPTONS:
            ebeam = p['p'][3]
    for idx, p in enumerate(parts):
        if p['st'] != 1 or p['id'] == NUCLEUS:
            continue
        m = p['p'][4]
        px, py, pz = (x * c for c in p['p'][:3])
        if opts.fsr and p['id'] in LEPTONS:
            y = sample_y(rng, e, opts.structure)
            pmag = math.sqrt(px * px + py * py + pz * pz)
            if pmag > 0 and y > opts.min_photon / pmag:
                photons.append(dict(id=22, st=1, mo=(idx + 1, idx + 1), col=(0, 0),
                                    p=[y * px, y * py, y * pz, y * pmag, 0.0], rest=p['rest']))
            px, py, pz = ((1.0 - y) * c for c in (px, py, pz))
        p['p'][:4] = [px, py, pz, math.sqrt(px * px + py * py + pz * pz + m * m)]
    if ebeam is not None and (1.0 - x) * ebeam > opts.min_photon:
        k = (1.0 - x) * ebeam
        photons.insert(0, dict(id=22, st=1, mo=(1, 1), col=(0, 0), p=[0.0, 0.0, k, k, 0.0], rest='0. 9.'))
    return photons if opts.photons else []


def _fmt(p):
    return ' %8d %2d %4d %4d %4d %4d %+.10e %+.10e %+.10e %.10e %.10e %s\n' % (
        p['id'], p['st'], p['mo'][0], p['mo'][1], p['col'][0], p['col'][1], *p['p'], p['rest'])


def process(fin, fout, opts):
    """! Copy the LHE file, radiating every event. Returns (events, photons added)."""
    if opts.eta_scale < 0:
        raise ValueError('eta_scale must be >= 0 (0 switches the internal ISR/FSR emission off), got %g' % opts.eta_scale)
    rng = random.Random(opts.seed)
    nev = nph = 0
    with _open(fin, 'r') as src, _open(fout, 'w') as dst:
        lines = iter(src)
        for line in lines:
            if line.startswith('<init>'):
                dst.write('<!-- hpsmc.lhe_radiate: seed=%d structure=%s isr=%d fsr=%d photons=%d target_x0=%.6g q_gev=%s eta_scale=%g -->\n'
                          % (opts.seed, opts.structure, opts.isr, opts.fsr, opts.photons, opts.target_x0, opts.q_gev or 'pair', opts.eta_scale))
            if not line.startswith('<event'):
                dst.write(line)
                continue
            dst.write(line)
            head = next(lines).split()
            nup = int(head[0])
            parts = []
            for _ in range(nup):
                t = next(lines).split()
                parts.append(dict(id=int(t[0]), st=int(t[1]), mo=(int(t[2]), int(t[3])), col=(int(t[4]), int(t[5])),
                                  p=[float(v) for v in t[6:11]], rest=' '.join(t[11:])))
            photons = radiate_event(parts, rng, opts)
            head[0] = str(nup + len(photons))
            dst.write(' ' + ' '.join(head) + '\n')
            for p in parts + photons:
                dst.write(_fmt(p))
            nev += 1
            nph += len(photons)
    return nev, nph


def parser():
    a = argparse.ArgumentParser(description=__doc__.split('\n')[1], formatter_class=argparse.RawDescriptionHelpFormatter)
    a.add_argument('input')
    a.add_argument('output')
    a.add_argument('--seed', type=int, default=1)
    a.add_argument('--no-isr', dest='isr', action='store_false', help='no initial-state radiation')
    a.add_argument('--no-fsr', dest='fsr', action='store_false', help='no final-state radiation')
    a.add_argument('--no-photons', dest='photons', action='store_false', help='do not append the emitted photons')
    a.add_argument('--target-x0', type=float, default=DEFAULT_TARGET_X0,
                   help='target thickness in X0 for the beam straggling before the vertex (0 = off); default 20 um W')
    a.add_argument('--q-gev', type=float, default=None, help='fixed scale Q [GeV]; default: the event pair mass')
    a.add_argument('--structure', choices=('kf', 'll'), default='kf',
                   help='structure function: Kuraev-Fadin O(beta) (default) or leading log')
    a.add_argument('--eta-scale', type=float, default=1.0, help='multiplies eta (tuning on the FEE tail); 0 = no internal emission')
    a.add_argument('--min-photon', type=float, default=1e-4, help='do not append photons below this energy [GeV]')
    return a


def main(argv=None):
    opts = parser().parse_args(argv)
    nev, nph = process(opts.input, opts.output, opts)
    print('lhe_radiate: %d events, %d photons appended -> %s' % (nev, nph, opts.output))


if __name__ == '__main__':
    main()
