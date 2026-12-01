"""Print the report's Monte Carlo diagnostics from fits.csv."""
import csv
from collections import Counter
from itertools import groupby
from pathlib import Path

import numpy as np
from scipy.special import ndtr
from scipy.stats import kstest

from simulate import B, K


with Path(__file__).with_name("fits.csv").open() as file:
    for n, rows in groupby(csv.DictReader(file), key=lambda row: int(row["n"])):
        rows = list(rows)
        counts = Counter(row["joint_status"] for row in rows)
        scalar = np.array([float(row["scalar_alpha"]) for row in rows])
        scalar = scalar[np.isfinite(scalar)]
        finite = [row for row in rows if row["joint_status"] == "finite"]
        alpha, mean, sd, skewness = (
            np.array([float(row[name]) for row in finite])
            for name in ("alpha", "mean", "sd", "skewness")
        )
        root_n = n**0.5
        standardized = root_n * np.vstack((mean, np.sqrt(2) * (sd - 1),
                                              skewness / np.sqrt(6)))
        distances = [kstest(root_n * scalar * B, ndtr).statistic,
                     kstest(n**(1/6) * alpha,
                            lambda a: ndtr(K * B**3 * a**3 / np.sqrt(6))).statistic,
                     *(kstest(values, ndtr).statistic for values in standardized)]
        print(n, counts, len(scalar), " ".join(f"{x:.3f}" for x in distances))
        print("centred sd:", standardized.std(axis=1, ddof=1).round(3))
        corr = np.corrcoef(standardized)
        print("centred corr:", corr[np.triu_indices(3, k=1)].round(3))
        checked = [row for row in rows if row["fine_status"]]
        differences = [abs(float(row["alpha"]) - float(row["fine_alpha"]))
                       for row in checked
                       if row["joint_status"] == row["fine_status"] == "finite"]
        print("fine checks:", len(checked),
              sum(row["joint_status"] != row["fine_status"] for row in checked),
              f"max |delta alpha|={max(differences):.3g}")
