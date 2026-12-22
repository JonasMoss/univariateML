"""Compare exact-uniform selection by the experimental search on paired data."""
from collections import Counter
import csv
import math
from pathlib import Path
import subprocess
import tempfile

here = Path(__file__).resolve().parent
with tempfile.TemporaryDirectory() as tmp:
    exe = Path(tmp) / 'simulate'
    subprocess.run(['c++', '-std=c++17', '-O3', '-Wall', '-Wextra', '-Werror',
                    '-I', here.parents[2]/'univariateML-cpp/include',
                    here/'uniform_fit.cpp', '-o', exe], check=True)
    print('n held reps uniform nonuniform budget failed score_quadrant')
    for n, reps in [(16,48), (64,48), (256,48), (1024,24)]:
        rows = subprocess.check_output([exe, str(n), str(reps)], text=True)
        for held in ('0','1'):
            counts = Counter()
            signs = 0
            for size, i, h, quadrant, status, a, b, gain, calls in csv.reader(rows.splitlines()):
                if h != held:
                    continue
                assert int(size) == n and int(calls) <= 10000
                signs += int(quadrant)
                if status in ('budget','failed'):
                    assert math.isnan(float(gain))
                    counts[status] += 1
                else:
                    assert status in ('uncertified','exact_uniform') and float(gain) >= -1e-10
                    counts['uniform' if float(a)==float(b)==1 else 'nonuniform'] += 1
            assert sum(counts.values()) == reps
            print(n, held, reps, counts['uniform'], counts['nonuniform'],
                  counts['budget'], counts['failed'], signs, flush=True)
