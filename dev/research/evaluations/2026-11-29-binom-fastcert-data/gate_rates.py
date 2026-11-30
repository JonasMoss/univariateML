"""How often the theory report's exact one-zero gates (TASK-591 section 4) apply.
For gate-passing samples two certified increments at the search's crossing (or
one at the endpoint) complete the certificate. Reads stress-cases.txt,
hard-cases.txt and bench-cases.txt; prints pass counts per sample family."""
import sys
from pathlib import Path
from collections import Counter, defaultdict
sys.path.insert(0, str(Path(__file__).resolve().parent))
from verify_large import gates, ell  # noqa: E402
rows = defaultdict(Counter)
here = Path(__file__).resolve().parent
for f in ['stress-cases.txt', 'hard-cases.txt', 'bench-cases.txt']:
    for line in open(here / f):
        t = line.split(); name = t[0]
        v = list(map(int, t[2::2])); c = list(map(int, t[3::2]))
        fam = {'bench-cases.txt': 'bench', 'hard-cases.txt': 'hard'}.get(f, name.rstrip('0123456789'))
        g = gates(v, c)
        rows[fam]['n'] += 1
        rows[fam]['one-zero gate'] += bool(g['one_zero'])
        rows[fam]['m<=mean+1'] += bool(g['m_le_mu_plus_1'])
        endpoint_up = g['m_le_mu_plus_1'] and not g['one_zero'] and ell(v, c, max(v) + 1) > ell(v, c, max(v))
        rows[fam]['m<=mean+1, Delta(m)>0'] += bool(endpoint_up)
        rows[fam]['either'] += bool(g['one_zero'] or endpoint_up)
for fam, r in sorted(rows.items()):
    print('%-6s n=%5d one-zero gate=%5d  m<=mean+1=%5d  of which (no gate, Delta(m)>0)=%5d  certificate by gate=%5d'
          % (fam, r['n'], r['one-zero gate'], r['m<=mean+1'], r['m<=mean+1, Delta(m)>0'], r['either']))
