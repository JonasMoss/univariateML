#!/usr/bin/env python3
"""Compare every base regime with the uniqueness stopping rule.

Writes regimes.csv. With --check, fail if the file no longer matches the atlas.
Claims graded exact were read by hand on 2026-12-21. claim_sha256 pins the text
that was read, so a changed claim shows up as a difference and needs a new look.

lean.csv is maintained by hand. It covers the regimes whose atlas grade does not
settle whether the part needed by the rule is in Lean, and names a theorem for each
one where there is one. For rule_in_lean=no it is the closest result, not a proof.
For counts with a known tie, the Lean part is the finite procedure, not the tie.
Regimes whose mathematics is open are marked open whatever lean.csv says.
"""
import collections
import csv
import hashlib
import io
import re
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ATLAS = HERE.parents[1] / 'existence-atlas/atlas.csv'
DIST = HERE.parents[3] / 'univariateML-cpp/include/cppunivariate/distributions'
COUNTS = {path.parent.name for path in DIST.glob('*/README.md')
          if re.search(r'^support:.*\btype: *integer\b', path.read_text(encoding='utf-8'), re.M)}
assert {'binom', 'pois', 'yulesimon'} <= COUNTS and 'norm' not in COUNTS
GENERIC = '2026-11-27-uniq-generic-math-report.md#kinks-and-support-contacts'
SHAPE = '2026-11-27-uniq-shape-math-report.md#'
SKEW = '2026-11-27-uniq-skew2-math-report.md#'
NOTE = '2026-12-21-uniqueness-audit.md#'
EARLIER = {
    ('fatigue', 'alpha'): SHAPE + 'fatigue-held-alpha',
    ('fatigue', 'alpha+mu'): SHAPE + 'fatigue-held-alphamu',
    ('ged', 'nu'): GENERIC, ('ged', 'nu+sd'): GENERIC,
    ('sged', 'nu+xi'): SKEW + 'sged-held-nuxi',
    ('sged', 'nu+sd+xi'): SKEW + 'sged-held-nusdxi',
}
NEW = {(family, held): NOTE + anchor for family, anchor, helds in (
    ('snorm', 'two-piece-normal', ('all free', 'mean', 'mean+sd', 'sd')),
    ('ht', 'half-student', ('all free',)),
    ('pgw', 'power-generalized-weibull', ('all free',)),
    ('dblpareto', 'double-pareto', ('all free', 'left_rate', 'right_rate')),
    ('triang', 'triangular', ('a', 'b', 'a+b')),
    ('sged', 'skewed-ged-with-the-mean-held',
     ('mean', 'mean+sd', 'mean+nu', 'mean+nu+sd', 'mean+nu+xi'))) for held in helds}
# Counts whose claim is a finite procedure. Closed by an explicit tie between different fits.
TIES = {
    ('bbinom', 'alpha'): '2026-12-13-bbinom-tails.md',
    ('bnbinom', 'alpha'): '2026-11-27-uniq-discrete-math-report.md',
    ('bnbinom', 'beta'): '2026-11-27-uniq-discrete-math-report.md',
    ('bnbinom', 'size'): '2026-11-27-uniq-discrete-math-report.md',
    ('cmb', 'nu'): '2026-11-27-uniq-discrete-math-report.md',
    **{(family, held): NOTE + 'ties-between-count-fits' for family, helds in (
        ('hyper', ('all free', 'N', 'k', 'm')), ('nhyper', ('all free',))) for held in helds},
}
# Neither a proof of uniqueness nor a tie is known. binom has an exact claim, but it does not settle this.
OPEN = {(family, 'all free') for family in ('bbinom', 'binom', 'bnbinom', 'cmb', 'skellam')}
NULL = re.compile(r'almost (every|all)|\bnull\b', re.I)
LABELS = {
    'exact': 'Exact claim in the atlas',
    'null': 'Unique for almost every sample above a stated number of levels, with any flat pieces named',
    'tie': 'Counts: explicit tie between different fits, and a finite procedure',
    'earlier proof': 'Earlier written proof, not reflected in the atlas claim',
    'proved here': 'Proved in this note',
    'open': 'Open. Counts: finite procedure, but no proof of uniqueness and no known tie',
}


def verdict(row):
    key = row['family'], row['held']
    if key in OPEN:
        return 'open', ''
    if key in TIES:
        return 'tie', TIES[key]
    if key in NEW:
        return 'proved here', NEW[key]
    if key in EARLIER:
        return 'earlier proof', EARLIER[key]
    if row['uniqueness_direction'] == 'exact':
        return 'exact', ''
    assert row['uniqueness_direction'] == 'one-sided', key
    assert row['family'] not in COUNTS, f'counts need uniqueness or a tie: {key}'
    assert NULL.search(row['uniqueness_claim']), f'no almost-everywhere statement: {key}'
    return 'null', ''


with ATLAS.open(newline='', encoding='utf-8') as stream:
    atlas = list(csv.DictReader(stream))
keys = {(row['family'], row['held']) for row in atlas}
assert len(keys) == len(atlas) and keys >= EARLIER.keys() | NEW.keys() | TIES.keys() | OPEN

with (HERE / 'lean.csv').open(newline='', encoding='utf-8') as stream:
    sorted_by_hand = {(row['family'], row['held']): row for row in csv.DictReader(stream)}
assert sorted_by_hand.keys() <= keys
sources = '\n'.join(path.read_text(encoding='utf-8') for path in (HERE.parents[2] / 'lean/UnivariateML').rglob('*.lean'))
declared = set(re.findall(r'^(?:theorem|lemma) ([\w.]+)', sources, re.M))
for key, row in sorted_by_hand.items():
    assert row['rule_in_lean'] in ('yes', 'part', 'no') and bool(row['missing']) == (row['rule_in_lean'] != 'yes'), key
    assert row['theorem'] or row['rule_in_lean'] == 'no', key
    assert not row['theorem'] or row['theorem'].rpartition('.')[2] in declared, row['theorem']

out = io.StringIO()
writer = csv.writer(out, lineterminator='\n')
writer.writerow(['family', 'held', 'met_by', 'extra_evidence', 'rule_in_lean', 'claim_sha256'])
tally, lean = collections.Counter(), collections.Counter()
for row in atlas:
    how, evidence = verdict(row)
    key = row['family'], row['held']
    graded = row['uniqueness_status'] == 'lean' and (how == 'tie' or not evidence)
    assert graded != (key in sorted_by_hand), key
    in_lean = 'open' if how == 'open' else 'yes' if graded else sorted_by_hand[key]['rule_in_lean']
    tally[how] += 1
    lean[in_lean] += 1
    writer.writerow([row['family'], row['held'], how, evidence, in_lean,
                     hashlib.sha256(row['uniqueness_claim'].encode()).hexdigest()[:12]])

target = HERE / 'regimes.csv'
if '--check' in sys.argv:
    if target.read_text(encoding='utf-8') != out.getvalue():
        sys.exit('regimes.csv does not match the atlas: reread the changed claims, then rerun')
else:
    target.write_text(out.getvalue(), encoding='utf-8')
for how, label in LABELS.items():
    print(f'| {label} | {tally[how]} |')
print(f'| **Total** | **{len(atlas)}** |')
print('rule in Lean:', dict(lean))
