"""Optional large iid end-to-end regression. Run from the repository root."""
from math import sqrt
from pathlib import Path
from random import Random
import os
import struct
import subprocess
import tempfile

from rank_box import rank_radius, spacing_bound

rng = Random(5)
n = int(os.environ.get("FKML_IID_N", 196608))
assert n in (196608, 393216)
sample = [1+v-2*sqrt(1-v) for v in (rng.random() for _ in range(n))]
ratios = [x.as_integer_ratio() for x in sorted(sample)]
d = max(b for a, b in ratios)
ticks = [a*(d//b) for a, b in ratios]
assert rank_radius(spacing_bound(ticks, True), n-1) is None
with tempfile.TemporaryDirectory() as directory:
    path = Path(directory)/'sample.bin'
    path.write_bytes(struct.pack(f'<{n}d', *sample))
    subprocess.run(['Rscript', '-e', '''
        source("dev/research/fkml/fkml.R")
        file <- commandArgs(TRUE)[1]
        x <- readBin(file, "double", file.size(file)/8, endian="little")
        fit <- mlfkml_certified(x, tol=1e-10, iterlim=1)
        print(fit, digits=14)
        stopifnot(fit$certified, fit$exclusion$stage=="unique",
                  fit$coefficients["a"]==1,
                  fit$logLik_supremum[1]<=fit$logLik,
                  fit$logLik<=fit$logLik_supremum[2])
    ''', path], check=True)
