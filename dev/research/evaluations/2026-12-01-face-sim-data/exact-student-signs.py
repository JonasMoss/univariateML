"""Check the normal profile derivative on suspect escapes in exact integer arithmetic."""
import csv
from fractions import Fraction
import gzip
from pathlib import Path
import subprocess
import sys

directory = Path(sys.argv[1])
cases = set()
for path in directory.glob("normal-*.csv.gz"):
    with gzip.open(path, "rt", newline="") as stream:
        for row in csv.DictReader(stream):
            if row["outcome"] == "escape" and row["face"] == "FALSE":
                cases.add((int(row["n"]), int(row["seed"])))
cases = sorted(cases)
draws = subprocess.check_output(
    ["Rscript", "-e", """
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
for (key in commandArgs(TRUE)) {
  pair <- as.integer(strsplit(key, ",", fixed = TRUE)[[1]])
  set.seed(pair[2])
  cat(paste(sprintf("%a", rnorm(pair[1])), collapse = ","), "\n", sep = "")
}
""", *(f"{n},{seed}" for n, seed in cases)],
    text=True,
).splitlines()
with (directory / "exact-student-signs.csv").open("w", newline="") as output:
    writer = csv.writer(output)
    writer.writerow(["n", "seed", "sign", "score"])
    for (n, seed), sample in zip(cases, draws, strict=True):
        parts = [float.fromhex(word).as_integer_ratio() for word in sample.split(",")]
        assert len(parts) == n
        denominator = max(denom for _, denom in parts)
        integers = [num * (denominator // denom) for num, denom in parts]
        total = sum(integers)
        residuals = [n * v - total for v in integers]
        q2 = sum(v * v for v in residuals)
        q4 = sum(v**4 for v in residuals)
        gap = n * q4 - 3 * q2 * q2
        score = Fraction(n * gap, 4 * q2 * q2)
        writer.writerow([n, seed, (gap > 0) - (gap < 0), float(score)])
