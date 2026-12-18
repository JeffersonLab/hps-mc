import os
import tempfile
import unittest

from hpsmc import lhe_radiate

# One RAD-like event: beam e- (status -1), nucleus, recoil (mu- label), e-, e+
EVENT = """<LesHouchesEvents version="1.0">
<init>
</init>
<event>
 5 0 +1.0e+00 0.0 0.0 0.0
       11 -1    0    0    0    0 +0.0000000000e+00 +0.0000000000e+00 +3.7400000000e+00 3.7400000000e+00 5.1100000000e-04 0. 9.
  9000002  1    1    2    0    0 +0.0000000000e+00 +0.0000000000e+00 +0.0000000000e+00 1.7120000000e+02 1.7120000000e+02 0. 9.
       13  1    1    2    0    0 +1.0000000000e-02 +0.0000000000e+00 +2.0000000000e+00 2.0000250000e+00 5.1100000000e-04 0. 9.
       11  1    1    2    0    0 -2.0000000000e-02 +1.0000000000e-02 +9.0000000000e-01 9.0027800000e-01 5.1100000000e-04 0. 9.
      -11  1    1    2    0    0 +1.0000000000e-02 -1.0000000000e-02 +8.0000000000e-01 8.0012500000e-01 5.1100000000e-04 0. 9.
</event>
</LesHouchesEvents>
"""


class TestLHERadiate(unittest.TestCase):

    def _run(self, *extra):
        d = tempfile.mkdtemp()
        fin, fout = os.path.join(d, 'in.lhe'), os.path.join(d, 'out.lhe')
        with open(fin, 'w') as f:
            f.write(EVENT)
        opts = lhe_radiate.parser().parse_args([fin, fout] + list(extra))
        return lhe_radiate.process(fin, fout, opts)

    def test_eta_scale_zero_is_no_internal_emission(self):
        # no target straggling either: nothing can be radiated
        nev, nph = self._run('--eta-scale', '0', '--target-x0', '0')
        self.assertEqual((nev, nph), (1, 0))

    def test_eta_scale_negative_rejected(self):
        with self.assertRaises(ValueError):
            self._run('--eta-scale', '-1')

    def test_sample_y_zero_exponent(self):
        import random
        self.assertEqual(lhe_radiate.sample_y(random.Random(1), 0.0), 0.0)


if __name__ == '__main__':
    unittest.main()
