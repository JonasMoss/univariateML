"""Classify population arguments only. Preserve the original fit restrictions."""
from collections import Counter
import csv
import io
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROUTES = {
    "Exponential": "beta exp gamma invgauss naka norm rayleigh invexp invgamma lgamma lnorm logitnorm hnorm pareto power binom cmb cmp dlaplace geom lgser pois zeta",
    "Location": "cauchy gumbel logis slash hcauchy invweibull llogis weibull",
    "Power": "betapr burr invburr invparalogis invpareto kumar lomax paralogis pareto2 gb2 genbeta nsbeta fpareto pareto3 pareto4",
    "Thin": "expweibull gompertz invtrgamma pgw sgomp trgamma gengamma fatigue frechet",
    "Student": "ht lst std st sstd",
    "Join": "huber snorm laplace dblpareto triang sn",
    "Cusp": "ged sged",
    "Counts": "nbinom bnbinom yulesimon bbinom",
    "Marginal": "bhatt emg nig foldnorm pig skellam dgamma dnorm dweibull",
    "Mixed": "gev gpd tlambda",
}
LOOKUP = {name: group for group, names in ROUTES.items() for name in names.split()}
assert len(LOOKUP) == sum(len(s.split()) for s in ROUTES.values()) == 84


def classify(row):
    family = row["family"]
    edge = {"fatigue": "mu", "frechet": "mu", "genbeta": "scale", "nsbeta": "min max",
            "fpareto": "min", "pareto3": "min", "pareto4": "min"}
    if set(edge.get(family, "").split()).intersection(row["free"].split("+")):
        return "Moving"
    return LOOKUP[family]


def main():
    with (HERE.parent / "raw_table.csv").open() as source:
        rows = [r for r in csv.DictReader(source) if not r["group"].startswith("X")]
    assert len(rows) == len({r["regular_row"] for r in rows}) == 422
    assert {r["family"] for r in rows} == set(LOOKUP)
    result = io.StringIO()
    fields = "regular_row group family held free dimension point route comparison conditions scope global_verdict".split()
    writer = csv.DictWriter(result, fields, extrasaction="ignore", lineterminator="\n")
    writer.writeheader()
    for r in rows:
        r["route"] = classify(r)
        writer.writerow(r)
    for group in [*ROUTES, "Moving"]:
        subset = [r for r in rows if r["route"] == group]
        print(group, len(subset), len({r["family"] for r in subset}))
    direct = [r for r in rows if r["route"] not in {"Marginal", "Mixed", "Moving"}]
    print("Direct", len(direct), len({r["family"] for r in direct}))
    print("Direct, dimension <= 3", sum(int(r["dimension"]) <= 3 for r in direct))
    covered = [r for r in rows if r["route"] not in {"Mixed", "Moving"}]
    print("Including marginal", len(covered), len({r["family"] for r in covered}))
    for key in ("comparison", "dimension", "global_verdict"):
        print(key, dict(Counter(r[key] for r in covered)))
    dest = HERE / "screen.csv"
    if "--check" in sys.argv:
        assert dest.read_text() == result.getvalue()
    else:
        dest.write_text(result.getvalue())


if __name__ == "__main__":
    main()
