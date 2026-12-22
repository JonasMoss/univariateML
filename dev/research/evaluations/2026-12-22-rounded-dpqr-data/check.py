"""Compare the driver with the reference: check.py DRIVER OUT [random per family] [hard rounds] [seed] [CALLS]

Writes the summary to OUT and the packed calls to CALLS. Prints every wrong rounding. The exit status is the number
of wrong roundings (capped at 1).
"""
import collections
import csv
import random
import struct
import subprocess
import sys
from calls import REGIMES, hard_calls, random_call
from reference import Hard, bits, reference

driver, out = sys.argv[1:3]
per_family = int(sys.argv[3]) if len(sys.argv) > 3 else 120000
rounds = int(sys.argv[4]) if len(sys.argv) > 4 else 300
seed = int(sys.argv[5]) if len(sys.argv) > 5 else 118
names = ('exp', 'weibull', 'logis')

r = random.Random(seed)
cases = []
for family in range(3):
    for i in range(per_family):
        regime = REGIMES[i % len(REGIMES)]
        cases.append((regime, random_call(r, family, regime)))
cases += [(f'hard: {name}', call) for name, call in hard_calls(r, rounds)]
data = b''.join(struct.pack('<qddd', *call) for _, call in cases)
if len(sys.argv) > 6:
    open(sys.argv[6], 'wb').write(data)
done = subprocess.run([driver], input=data, capture_output=True, check=True).stdout
answers = list(struct.iter_unpack('<ddqq', done))
assert len(answers) == len(cases)

count = collections.defaultdict(collections.Counter)
levels = collections.Counter()
wrong = 0
for (regime, call), (value, current, status, precision) in zip(cases, answers):
    code = call[0]
    family, function = names[code & 3], 'dpq'[(code >> 2) & 3]
    Hard.refined = Hard.ties = 0
    truth = reference(call)
    for key in ((family, 'random' if not regime.startswith('hard') else 'hard', 'all'),
                (family, regime, 'all'),
                (family, 'random' if not regime.startswith('hard') else 'hard', function + (' log' if code & 32 else ''))):
        c = count[key]
        c['calls'] += 1
        c['undecided'] += status == 1
        c['wrong'] += status == 2 or (status == 0 and bits(value) != bits(truth))
        c['fallback'] += precision > 128
        c['most_bits'] = max(c['most_bits'], precision)
        c['current_right'] += current == truth
        c['reference_beyond_390_digits'] += Hard.refined
        c['reference_ties'] += Hard.ties
        if Hard.closeness is not None:
            c['closest_log2_ulp'] = min(c['closest_log2_ulp'], Hard.closeness)
    levels[regime.startswith('hard'), precision] += 1
    if status == 2 or (status == 0 and bits(value) != bits(truth)):
        wrong += 1
        if wrong <= 20:
            print('WRONG', regime, call, [v.hex() for v in call[1:]], value, truth, precision)
    if status == 1 and count['shown']['undecided'] < 20:
        count['shown']['undecided'] += 1
        print('UNDECIDED', regime, call, [v.hex() for v in call[1:]], truth)
count.pop('shown', None)
fields = ['calls', 'wrong', 'undecided', 'fallback', 'most_bits', 'current_right',
          'reference_beyond_390_digits', 'reference_ties', 'closest_log2_ulp']
with open(out, 'w', newline='') as f:
    w = csv.writer(f, lineterminator='\n')
    w.writerow(['family', 'inputs', 'function'] + fields)
    for key in sorted(count):
        w.writerow(list(key) + [count[key][k] for k in fields])
print(open(out).read())
for hard, precision in sorted(levels):
    print('hard' if hard else 'random', precision, 'bits:', levels[hard, precision])
sys.exit(wrong > 0)
