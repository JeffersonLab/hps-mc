import unittest

from hpsmc.slice_weights import SliceNorm, truth_s_from_p4


def _rows():
    r = []
    for piece, lo, sig, n, nfiles in (('incl', 0, 1000.0, 100, 2), ('m100', 100, 10.0, 50, 4), ('m200', 200, 1.0, 10, 1)):
        r += [dict(process='tritrig', piece=piece, slice_lo_MeV=lo, sigma_pb=sig, N_slic_events=n, ntuple='%s_%d' % (piece, i))
              for i in range(nfiles)]
    return r


class TestSliceWeights(unittest.TestCase):

    def test_lumi_and_weight(self):
        n = SliceNorm(_rows())
        self.assertAlmostEqual(n.L[('tritrig', 'incl')], 0.2)
        self.assertAlmostEqual(n.L[('tritrig', 'm100')], 20.0)
        self.assertAlmostEqual(n.weight('tritrig', 50), 1 / 0.2)
        self.assertAlmostEqual(n.weight('tritrig', 100), 1 / 20.2)
        self.assertAlmostEqual(n.weight('tritrig', 500), 1 / 30.2)

    def test_inconsistent_sigma(self):
        rows = _rows()
        rows[0]['sigma_pb'] = 999.0
        with self.assertRaises(ValueError):
            SliceNorm(rows)

    def test_truth_s(self):
        # e+ and e- back to back, 0.1 GeV each: m = 0.2 GeV
        ep, em = (0, 0, 0.1, 0.1), (0, 0, -0.1, 0.1)
        self.assertAlmostEqual(truth_s_from_p4('rad', {-11: [ep], 11: [(0, 0, 0.1, 0.1)], 13: [em]}), 200.0)
        self.assertAlmostEqual(truth_s_from_p4('wab', {11: [ep], 22: [em]}), 200.0)
        self.assertIsNone(truth_s_from_p4('tritrig', {-11: [ep], 11: [em]}))


if __name__ == '__main__':
    unittest.main()
