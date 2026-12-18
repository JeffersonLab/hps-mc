import gzip
import os
import tempfile
import unittest

from hpsmc.tools import Unzip


class TestUnzip(unittest.TestCase):

    def setUp(self):
        self.dir = tempfile.mkdtemp()
        self.text = b'<LesHouchesEvents>\n</LesHouchesEvents>\n'

    def test_gzip_input(self):
        fin, fout = os.path.join(self.dir, 'a.lhe.gz'), os.path.join(self.dir, 'a.lhe')
        with gzip.open(fin, 'wb') as f:
            f.write(self.text)
        self.assertEqual(Unzip(inputs=[fin], outputs=[fout]).execute(None, None), 0)
        with open(fout, 'rb') as f:
            self.assertEqual(f.read(), self.text)

    def test_plain_input_is_copied(self):
        fin, fout = os.path.join(self.dir, 'b.lhe'), os.path.join(self.dir, 'wab.lhe')
        with open(fin, 'wb') as f:
            f.write(self.text)
        self.assertEqual(Unzip(inputs=[fin], outputs=[fout]).execute(None, None), 0)
        with open(fout, 'rb') as f:
            self.assertEqual(f.read(), self.text)

    def test_plain_input_already_in_place(self):
        fin = os.path.join(self.dir, 'wab.lhe')
        with open(fin, 'wb') as f:
            f.write(self.text)
        self.assertEqual(Unzip(inputs=[fin], outputs=[fin]).execute(None, None), 0)
        with open(fin, 'rb') as f:
            self.assertEqual(f.read(), self.text)


if __name__ == '__main__':
    unittest.main()
