"""Normalisation of mass-sliced MC samples (tritrig, WAB, RAD).

A sliced sample of one process is a set of *pieces*. Piece k was generated with a generator-level cut s >= lo_k on a
truth variable s (the "slicing variable"); the inclusive/central piece has lo = 0. Pieces overlap, so an event can
come from several of them, and the event weight depends on the event's TRUTH s, not on the file it came from:

    L_k      = sum over the files of piece k of  N_slic_events / sigma_k        [pb^-1]
    w(s)     = 1 / sum over pieces k with lo_k <= s of L_k                      [pb per event]

Multiply w by the data luminosity (pb^-1) to get expected data counts. N_slic_events is the number of GENERATED events
behind a file (not the number of entries in the ntuple: readout/trigger removes most events). L must be computed from
the files you actually processed: if you skip or lose files, drop their rows (see ``SliceNorm.from_csv(files=...)``).

The input is a manifest CSV with columns  process,piece,slice_lo_MeV,sigma_pb,N_slic_events[,hpstr_events,ntuple]
(one row per ntuple).

Truth s, from the hpstr ``MCParticle`` collection, particles with getGenStatus() == 3 (the original LHE particles;
radiated photons are not status 3):
  tritrig: max over the two e- of m(e+, e-)
  wab:     m(e-, gamma)
  rad:     max(m(e+, e-), m(e+, mu-)): the RAD LHE labels the recoil electron as a mu- (PDG 13); the status-3 copies
           keep that label, the status-1 particles are ordinary electrons.
AddLHETruth gives every root of the particle record its own copy of the LHE particles (RAD has two roots), so an
event can carry identical copies; ``truth_s_from_p4`` counts each distinct particle once.

If the status-3 particles are missing, ``truth_s`` returns None and the event cannot be stitched: because the pieces
overlap, its weight depends on its true s, and no stand-in works. In particular the lower edge of the event's own piece
(``SliceNorm.lo``) under-estimates s, so an inclusive event that really lies above a slice threshold would get the
inclusive-only weight and be over-counted. Count such events and treat them explicitly (e.g. drop them consistently and
quote the fraction); do not substitute a piece edge for s.

Command line:
  hps-mc-slice-weights summary  <manifest.csv> [--files list.txt]          per-piece L and weight steps
  hps-mc-slice-weights weight   <manifest.csv> <process> <s_MeV> [...]     weight of an event
  hps-mc-slice-weights export   <manifest.csv> [-o table.json]             step table for C++/other code
  hps-mc-slice-weights check    <manifest.csv>                             sanity checks of the manifest
"""
import argparse
import csv
import json
import math
import sys
from collections import defaultdict


class SliceNorm:
    """Per-piece luminosities and the stitching weight w(process, s)."""

    def __init__(self, rows):
        self.L = defaultdict(float)      # (process, piece) -> pb^-1
        self.lo_MeV = {}                 # (process, piece) -> MeV
        self.sigma = {}                  # (process, piece) -> pb
        self.nfiles = defaultdict(int)
        self.ngen = defaultdict(int)
        for r in rows:
            k = (r['process'], r['piece'])
            lo, sig, n = float(r['slice_lo_MeV']), float(r['sigma_pb']), int(float(r['N_slic_events']))
            if k in self.lo_MeV and (abs(self.lo_MeV[k] - lo) > 1e-6 or abs(self.sigma[k] / sig - 1) > 1e-6):
                raise ValueError('piece %s/%s: inconsistent slice_lo_MeV or sigma_pb between rows' % k)
            if sig <= 0 or n < 0:
                raise ValueError('piece %s/%s: bad sigma_pb %g or N_slic_events %d' % (k + (sig, n)))
            self.lo_MeV[k], self.sigma[k] = lo, sig
            self.L[k] += n / sig
            self.nfiles[k] += 1
            self.ngen[k] += n
        # per process: sorted thresholds and the weight on each step [lo_i, lo_i+1)
        self._steps = {}
        for p in self.processes():
            los = sorted({self.lo_MeV[k] for k in self.L if k[0] == p})
            steps = []
            for lo in los:
                cov = sum(self.L[k] for k in self.L if k[0] == p and self.lo_MeV[k] <= lo + 1e-9)
                steps.append((lo, 1.0 / cov if cov > 0 else 0.0))
            self._steps[p] = steps

    @classmethod
    def from_csv(cls, path, files=None, processes=None):
        """Read a manifest. ``files``: optional iterable of ntuple paths actually used; other rows are dropped."""
        keep = set(files) if files is not None else None
        rows = []
        with open(path) as f:
            for r in csv.DictReader(f):
                if keep is not None and r.get('ntuple') not in keep:
                    continue
                if processes and r['process'] not in processes:
                    continue
                rows.append(r)
        if keep is not None:
            found = {r['ntuple'] for r in rows}
            missing = keep - found
            if missing:
                raise ValueError('%d of the given files are not in the manifest, e.g. %s' % (len(missing), sorted(missing)[0]))
        return cls(rows)

    def processes(self):
        return sorted({k[0] for k in self.L})

    def pieces(self, process):
        return sorted((k[1] for k in self.L if k[0] == process), key=lambda pc: self.lo_MeV[(process, pc)])

    def lo(self, process, piece):
        """Lower edge of a piece in MeV (the generator cut of that piece). Not a substitute for a missing truth s:
        see the module documentation."""
        return self.lo_MeV[(process, piece)]

    def lumi(self, process, s_MeV):
        """Total luminosity (pb^-1) covering truth s for this process."""
        return sum(self.L[k] for k in self.L if k[0] == process and self.lo_MeV[k] <= s_MeV + 1e-9)

    def weight(self, process, s_MeV):
        """Event weight in pb. 0 if s lies below every piece of the process (cannot happen for a correct s)."""
        w = 0.0
        for lo, wi in self._steps[process]:
            if s_MeV + 1e-9 >= lo:
                w = wi
            else:
                break
        return w

    def weights(self, process, s_MeV):
        """Vectorised weight for a numpy array of s (MeV)."""
        import numpy as np
        los = np.array([lo for lo, _ in self._steps[process]])
        ws = np.concatenate([[0.0], [w for _, w in self._steps[process]]])
        return ws[np.searchsorted(los, np.asarray(s_MeV, dtype=float) + 1e-9, side='right')]

    def steps(self, process):
        """[(lo_MeV, weight_pb), ...]: weight for lo_i <= s < lo_(i+1)."""
        return list(self._steps[process])

    def to_dict(self):
        return {'formula': 'w(s) = weight of the last step with lo_MeV <= s (truth s in MeV), in pb per event; '
                           'expected data events = w * data luminosity [pb^-1]',
                'processes': {p: {'steps': [{'lo_MeV': lo, 'weight_pb': w} for lo, w in self._steps[p]],
                                  'pieces': {pc: {'lo_MeV': self.lo_MeV[(p, pc)], 'sigma_pb': self.sigma[(p, pc)],
                                                  'files': self.nfiles[(p, pc)], 'N_generated': self.ngen[(p, pc)],
                                                  'L_pb_inv': self.L[(p, pc)]} for pc in self.pieces(p)}}
                              for p in self.processes()}}


# ---- truth s from hpstr MCParticles ---------------------------------------------------------------------------

def _mass(a, b):
    e, x, y, z = a[3] + b[3], a[0] + b[0], a[1] + b[1], a[2] + b[2]
    return math.sqrt(max(e * e - x * x - y * y - z * z, 0.0))


def _distinct(p4s, digits=9):
    """The four-vectors with exact duplicates (same values to ``digits`` decimals) removed, in their original order."""
    seen, out = set(), []
    for p in p4s:
        key = tuple(round(float(c), digits) for c in p)
        if key not in seen:
            seen.add(key)
            out.append(p)
    return out


def truth_s_from_p4(process, gen3):
    """Truth s in MeV from status-3 four-vectors. ``gen3``: dict PDG -> list of (px, py, pz, E) in GeV.
    Identical copies of a particle (AddLHETruth writes one set per root of the particle record, and RAD has two roots,
    both of which can survive readout) are counted once. Returns None if the needed particles are missing."""
    gen3 = {pdg: _distinct(p4s) for pdg, p4s in gen3.items()}
    em, ep, mu, ga = gen3.get(11, []), gen3.get(-11, []), gen3.get(13, []), gen3.get(22, [])
    if process == 'tritrig':
        if len(ep) != 1 or len(em) != 2:
            return None
        s = max(_mass(ep[0], e) for e in em)
    elif process == 'wab':
        if not em or not ga:
            return None
        s = _mass(em[0], ga[0])
    elif process == 'rad':
        if len(ep) != 1 or len(em) != 1 or len(mu) != 1:
            return None
        s = max(_mass(ep[0], em[0]), _mass(ep[0], mu[0]))
    else:
        raise ValueError('unknown process %r (tritrig, wab, rad)' % process)
    return 1000.0 * s


def truth_s(process, mcparticles):
    """Truth s in MeV from an hpstr MCParticle vector (objects with getGenStatus/getPDG/getMomentum/getEnergy)."""
    gen3 = defaultdict(list)
    for p in mcparticles:
        if p.getGenStatus() == 3 and p.getPDG() in (11, -11, 13, 22):
            q = p.getMomentum()
            gen3[p.getPDG()].append((q[0], q[1], q[2], p.getEnergy()))
    return truth_s_from_p4(process, gen3)


# ---- command line ---------------------------------------------------------------------------------------------

def _load(a):
    files = None
    if getattr(a, 'files', None):
        files = [ln.strip() for ln in open(a.files) if ln.strip() and not ln.startswith('#')]
    return SliceNorm.from_csv(a.manifest, files=files)


def _summary(a):
    n = _load(a)
    for p in n.processes():
        print('%s' % p)
        print('  %-8s %8s %12s %7s %14s %12s' % ('piece', 'lo[MeV]', 'sigma[pb]', 'files', 'N_generated', 'L[pb^-1]'))
        for pc in n.pieces(p):
            k = (p, pc)
            print('  %-8s %8g %12.4g %7d %14d %12.4g' % (pc, n.lo_MeV[k], n.sigma[k], n.nfiles[k], n.ngen[k], n.L[k]))
        st = n.steps(p)
        for i, (lo, w) in enumerate(st):
            hi = '%g' % st[i + 1][0] if i + 1 < len(st) else 'inf'
            print('  s in [%g, %s) MeV: L = %.4g pb^-1, w = %.4g pb/event' % (lo, hi, 1 / w if w else 0, w))


def _weight(a):
    n = _load(a)
    for s in a.s_MeV:
        print('%s s=%g MeV: w = %.6g pb/event' % (a.process, s, n.weight(a.process, s)))


def _export(a):
    out = json.dumps(_load(a).to_dict(), indent=1)
    if a.output:
        open(a.output, 'w').write(out + '\n')
    else:
        print(out)


def _check(a):
    import os
    n_bad = 0
    with open(a.manifest) as f:
        rows = list(csv.DictReader(f))
    need = {'process', 'piece', 'slice_lo_MeV', 'sigma_pb', 'N_slic_events'}
    if not rows or not need <= set(rows[0]):
        sys.exit('manifest must have columns %s' % ','.join(sorted(need)))
    seen = set()
    for r in rows:
        nt = r.get('ntuple')
        if nt:
            if nt in seen:
                print('duplicate ntuple: %s' % nt)
                n_bad += 1
            seen.add(nt)
            if a.exists and not os.path.exists(nt):
                print('missing file: %s' % nt)
                n_bad += 1
    norm = SliceNorm(rows)   # raises on inconsistent sigma / lo within a piece
    for p in norm.processes():
        if norm.steps(p)[0][0] > 0:
            print('%s: no piece with lo = 0, events with s < %g MeV are not covered' % (p, norm.steps(p)[0][0]))
    print('%d rows, %d processes, %d problems' % (len(rows), len(norm.processes()), n_bad))
    sys.exit(1 if n_bad else 0)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest='cmd', required=True)
    for name, fn, h in (('summary', _summary, 'per-piece luminosities and weight steps'),
                        ('weight', _weight, 'weight for given truth s values'),
                        ('export', _export, 'JSON step table for use outside python'),
                        ('check', _check, 'sanity checks of a manifest')):
        sp = sub.add_parser(name, help=h)
        sp.add_argument('manifest')
        sp.set_defaults(fn=fn)
        if name != 'check':
            sp.add_argument('--files', help='text file listing the ntuples you actually used (one per line); '
                                            'luminosities are computed from these rows only')
        if name == 'weight':
            sp.add_argument('process')
            sp.add_argument('s_MeV', type=float, nargs='+')
        if name == 'export':
            sp.add_argument('-o', '--output')
        if name == 'check':
            sp.add_argument('--exists', action='store_true', help='also check that every ntuple exists')
    a = ap.parse_args(argv)
    a.fn(a)


if __name__ == '__main__':
    main()
