"""The strict probes compile outside the truth tests' namespace scopes."""
from importlib import import_module
import unittest


class DensityAdapters(unittest.TestCase):
    def test_standalone_density_calls(self):
        for tool in ('fit-density', 'seam-check'):
            module = import_module(tool)
            calls = module.adapters()
            with self.subTest(tool=tool):
                self.assertEqual(set(calls), {p.parent.name for p in module.DISTS.glob('*/golden.json')})
            for family in ('gandh', 'gk'):
                with self.subTest(tool=tool, family=family):
                    self.assertEqual(''.join(calls[family].split()),
                                     f'cppunivariate::distributions::d{family}(x,p[0],p[1],p[2],p[3],log)')


if __name__ == '__main__':
    unittest.main()
