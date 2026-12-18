import unittest
import os
import shutil
import tempfile

from hpsmc.generators import EventGenerator, EGS5, MG, MG4, MG5


class TestEventGenerator(unittest.TestCase):

    def test_required_params(self):
        event_generator = EventGenerator('generator')
        self.assertEqual(event_generator.required_parameters(), ['nevents'])


class TestEGS5(unittest.TestCase):

    def test_init(self):
        egs5 = EGS5()
        self.assertEqual(egs5.bunches, 5e5)

    def test_init_kwrags(self):
        egs5 = EGS5(inputs="input/file.root", nevents=100)
        self.assertEqual(egs5.nevents, 100)
        self.assertEqual(egs5.inputs, "input/file.root")

    def test_required_params(self):
        egs5 = EGS5()
        self.assertEqual(egs5.required_parameters(), ['seed', 'target_thickness', 'beam_energy', 'num_electrons'])

    def test_optional_params(self):
        egs5 = EGS5()
        self.assertEqual(egs5.optional_parameters(), ['bunches'])

    def test_output_files(self):
        egs5 = EGS5()
        egs5_moller = EGS5(name='moller')
        self.assertEqual(egs5.output_files(), ['beam.stdhep'])
        self.assertEqual(egs5_moller.output_files(), ['moller.stdhep'])

    def test_set_parameters(self):
        egs5 = EGS5()
        params = {'seed': 1, 'target_thickness': 1.0, 'beam_energy': 1.0, 'num_electrons': 1}
        egs5.set_parameters(params)
        self.assertEqual(egs5.seed, 1)
        self.assertEqual(egs5.target_thickness, 1.0)
        self.assertEqual(egs5.beam_energy, 1.0)
        self.assertEqual(egs5.num_electrons, 1)

    def test_setup(self):
        egs5 = EGS5()
        params = {'seed': 1, 'bunches': 1, 'target_thickness': 0.0004062, 'beam_energy': 1100.00, 'num_electrons': 625}
        egs5.set_parameters(params)
        egs5.setup()
        egs5_dir = os.getenv("HPSMC_DIR", None) + '/share/generators/egs5'
        self.assertEqual(egs5.egs5_dir, egs5_dir)
        self.assertEqual(egs5.egs5_data_dir, egs5_dir + '/data')
        self.assertEqual(egs5.egs5_config_dir, egs5_dir + '/config')

        with open("seed.dat", 'r') as seed_file:
            seed_vals = [line.split() for line in seed_file]
        self.assertEqual(seed_vals[0][0], str(1))
        self.assertEqual(seed_vals[0][1], str(egs5.target_thickness))
        self.assertEqual(seed_vals[0][2], str(egs5.beam_energy))
        self.assertEqual(seed_vals[0][3], str(egs5.num_electrons * params['bunches']))

        # remove created symlinks and files
        os.remove(os.getcwd() + '/data')
        os.remove(os.getcwd() + '/pgs5job.pegs5inp')
        os.remove(os.getcwd() + '/seed.dat')


class test_MG(unittest.TestCase):

    def test_init(self):
        mg = MG('mg')
        self.assertEqual(mg.param_card, "param_card.dat")
        self.assertEqual(mg.event_types, ['unweighted', 'weighted'])
        self.assertEqual(mg.name, 'mg')

    def test_output_files(self):
        mg = MG('mg')
        self.assertEqual(mg.output_files(), ['mg_unweighted_events.lhe.gz', 'mg_events.lhe.gz'])

    def test_required_params(self):
        mg = MG('mg')
        self.assertEqual(mg.required_parameters(), ['nevents', 'run_params'])

    def test_optional_params(self):
        mg = MG('mg')
        self.assertEqual(mg.optional_parameters(), ['seed', 'param_card', 'apmass', 'map', 'mpid', 'mrhod', 'Map', 'mchi', 'dmchi',
                                                    'run_card_overrides'])

    def test_set_parameters(self):
        mg = MG('mg')
        params = {'nevents': 1, 'run_params': '1pt1', 'seed': 1, 'param_card': 'param_card.dat', 'apmass': 1, 'map': 1, 'mpid': 1, 'mrhod': 1}
        mg.set_parameters(params)
        self.assertEqual(mg.nevents, 1)
        self.assertEqual(mg.run_params, '1pt1')
        self.assertEqual(mg.seed, 1)
        self.assertEqual(mg.param_card, 'param_card.dat')
        self.assertEqual(mg.apmass, 1)
        self.assertEqual(mg.map, 1)
        self.assertEqual(mg.mpid, 1)
        self.assertEqual(mg.mrhod, 1)
        self.assertEqual(mg.run_card, 'run_card_' + params['run_params'] + '.dat')

    def test_setup(self):
        mg = MG('mg')
        params = {'nevents': 1, 'run_params': '1pt1', 'seed': 1, 'param_card': 'param_card.dat', 'apmass': 1, 'map': 1, 'mpid': 1, 'mrhod': 1}
        mg.set_parameters(params)
        mg.setup()
        mg_dir = os.getenv("HPSMC_DIR", None) + '/share/generators'
        self.assertEqual(mg.madgraph_dir, mg_dir)


class test_MG_run_card(unittest.TestCase):
    """Tests for MG.make_run_card, using the RAD 4pt55 run card from the source tree."""

    src_card = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..',
                            'generators', 'madgraph5', 'src', 'RAD', 'Cards', 'run_card_4pt55.dat')

    def setUp(self):
        self.tmpdir = tempfile.mkdtemp()
        self.card = os.path.join(self.tmpdir, 'run_card.dat')
        shutil.copyfile(self.src_card, self.card)
        with open(self.src_card) as f:
            self.orig = f.readlines()

    def tearDown(self):
        shutil.rmtree(self.tmpdir)

    def make_mg(self, **params):
        mg = MG('RAD')
        p = {'nevents': 1234, 'run_params': '4pt55', 'seed': 42}
        p.update(params)
        mg.set_parameters(p)
        return mg

    def read_card(self):
        with open(self.card) as f:
            return f.readlines()

    def changed_lines(self, new):
        self.assertEqual(len(new), len(self.orig))
        return [(o, n) for o, n in zip(self.orig, new) if o != n]

    def test_no_overrides_only_nevents_and_seed_change(self):
        self.make_mg().make_run_card(self.card)
        changed = self.changed_lines(self.read_card())
        self.assertEqual(len(changed), 2)
        self.assertIn('1234 = nevents', changed[0][1])
        self.assertIn('42 = iseed', changed[1][1])

    def test_overrides_mass_window(self):
        self.make_mg(run_card_overrides={'mmll': 0.2, 'mmllmax': 0.3}).make_run_card(self.card)
        new = self.read_card()
        changed = self.changed_lines(new)
        self.assertEqual(len(changed), 4)
        self.assertIn(' 0.2 = mmll ! min invariant mass of l+l- (same flavour) lepton pair\n', new)
        self.assertIn(' 0.3 = mmllmax ! max invariant mass of l+l- (same flavour) lepton pair\n', new)
        # custom HPS cut with a similar name must be untouched
        self.assertIn(' 0.01 = mmllminsp    ! min invariant mass for at least one l+l- pair\n', new)

    def test_override_hash_comment_card(self):
        # MG5 3.x cards (e.g. WAB) use '#' comments
        wab_card = os.path.join(os.path.dirname(self.src_card), '..', '..', 'WAB', 'Cards', 'run_card_3pt74.dat')
        shutil.copyfile(wab_card, self.card)
        mg = self.make_mg(run_card_overrides={'mmff': 0.2, 'eftot': 2.5})
        mg.run_params = '3pt74'
        mg.make_run_card(self.card)
        new = self.read_card()
        self.assertIn(' 0.2 = mmff # minimum invariant mass of electron and photon, -1 = no limit\n', new)
        self.assertIn(' 2.5 = eftot # minimum total energy of electron and photon\n', new)

    def test_override_unknown_param_raises(self):
        mg = self.make_mg(run_card_overrides={'mmll_typo': 0.2})
        self.assertRaises(Exception, lambda: mg.make_run_card(self.card))


class test_MG4(unittest.TestCase):

    def test_init(self):
        mg4 = MG4()
        self.assertEqual(mg4.name, 'ap')
        self.assertEqual(mg4.event_types, ['unweighted', 'weighted'])

    def test_init_BH(self):
        mg4 = MG4('BH')
        self.assertEqual(mg4.name, 'BH')

    def test_init_RAD(self):
        mg4 = MG4('RAD')
        self.assertEqual(mg4.name, 'RAD')

    def test_init_TM(self):
        mg4 = MG4('TM')
        self.assertEqual(mg4.name, 'TM')

    def test_init_trigger(self):
        mg4 = MG4('trigg')
        self.assertEqual(mg4.name, 'trigg')

    def test_init_tritrig(self):
        mg4 = MG4('tritrig')
        self.assertEqual(mg4.name, 'tritrig')

    def test_init_wab(self):
        mg4 = MG4('wab')
        self.assertEqual(mg4.name, 'wab')

    def test_init_exception(self):
        self.assertRaises(Exception, lambda: MG4('some_invalid_name'))

    def test_get_install_dir(self):
        mg4 = MG4()
        self.assertEqual(mg4.get_install_dir(), os.getenv("HPSMC_DIR", None) + '/share/generators/madgraph4/src')


class test_MG5(unittest.TestCase):

    def test_init(self):
        mg5 = MG5()
        self.assertEqual(mg5.name, 'tritrig')
        self.assertEqual(mg5.event_types, ['unweighted', 'weighted'])

    def test_init_BH(self):
        mg5 = MG5('BH')
        self.assertEqual(mg5.name, 'BH')

    def test_init_RAD(self):
        mg5 = MG5('RAD')
        self.assertEqual(mg5.name, 'RAD')

    def test_init_simp(self):
        mg5 = MG5('simp')
        self.assertEqual(mg5.name, 'simp')

    def test_init_exception(self):
        self.assertRaises(Exception, lambda: MG5('some_invalid_name'))

    def test_get_install_dir(self):
        mg5 = MG5()
        self.assertEqual(mg5.get_install_dir(), os.getenv("HPSMC_DIR", None) + '/share/generators/madgraph5/src')


if __name__ == '__main__':
    unittest.main()
