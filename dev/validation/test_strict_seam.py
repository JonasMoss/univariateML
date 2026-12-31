"""Regression tests for replaying guarded archive and golden fits."""
import gzip
from importlib import import_module
import json
import unittest
from unittest.mock import Mock, patch

probe = import_module('seam-check')
strict = import_module('strict-seam')


class SeamReplay(unittest.TestCase):
    def test_select_only_requested_inputs(self):
        archive = gzip.compress(b'[{"family":"exp","index":7},{"family":"exp","index":8}]')

        def select(**options):
            return [(c['family'], c['index']) for c in probe.cases(['exp', 'norm'], archive, **options)]

        self.assertEqual(select(), [('exp', 7), ('exp', 8), ('exp', -1), ('norm', -1)])
        self.assertEqual(select(indices=[7]), [('exp', 7)])
        self.assertEqual(select(goldens=['norm']), [('norm', -1)])
        self.assertEqual(select(indices=[8], goldens=['exp']), [('exp', 8), ('exp', -1)])

    def test_retry_keeps_golden_families_distinct_and_fails_if_still_open(self):
        def output(*rows):
            result = Mock()
            result.read_text.return_value = '\n'.join(map(json.dumps, rows))
            return result

        archive = dict(source='archive', family='exp', index=7, outcome='open fit')
        golden = dict(source='golden', family='exp', index=-1, outcome='open fit')
        other = dict(golden, family='norm')
        passed = dict(archive, index=8, outcome='pass')
        first = output(archive, passed, golden, other)
        retry = output(dict(archive, outcome='stop'), other, dict(golden, outcome='pass'))
        with patch.object(strict, 'run', side_effect=[first, retry]) as run:
            rows = strict.records('double', ['--jobs', '2'])
        self.assertEqual(run.call_count, 2)
        self.assertEqual([r['outcome'] for r in rows], ['stop', 'pass', 'pass', 'open fit'])
        run.assert_called_with('double', strict.WORK/'double-retry.jsonl',
                               ['--jobs', '2', '--timeout', '300', '--case', '7', '--golden', 'exp', '--golden', 'norm'])
        failures, judged = strict.judge('double', rows)
        self.assertEqual(len(judged), 4)
        self.assertEqual(set(failures), {'seam-open|double|norm|golden|golden'})


if __name__ == '__main__':
    unittest.main()
