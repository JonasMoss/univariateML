"""Compare documented binary64 pilots with the base existence atlas (#90)."""

from collections import Counter
import csv
from pathlib import Path
import re

DEV = Path(__file__).resolve().parents[1]
FORMAT = DEV / "validation/rounding/certificates/FORMAT.md"
ATLAS = DEV / "research/existence-atlas/atlas.csv"

# Map U1 token prefixes to the atlas. discrete_laplace is the only two-part
# family name. Other suffixes select the free coefficient.
ALIASES = {
    "normal": "norm", "halfnormal": "hnorm", "exponential": "exp",
    "poisson": "pois", "geometric": "geom", "binomial": "binom",
    "negbinomial": "nbinom", "discrete_laplace": "dlaplace",
    "logistic": "logis", "loglogistic": "llogis",
}
PRODUCER_ONLY = {"cauchy", "huber", "gompertz", "gb2", "fpareto",
                 "burr", "invburr", "pareto4"}
# Additional disjoint configurations documented in native/*.md.
EXTRA = {
    "count64.hpp": ["nbinom", "pig"],  # joint only
    "kumar64.hpp": ["kumar"] * 3,  # joint and either single hold
    "lomax64.hpp": ["lomax"] * 2,  # either single hold
    "inverse64.hpp": ["invexp"] + ["invgauss"] * 3,
    "uniform64.hpp": ["unif", "dunif"] * 3,
    "power64.hpp": ["pareto", "power"] * 3,
    "logtransform64.hpp": ["lnorm", "logitnorm"] * 3,
    "lgser64.hpp": ["lgser"],
    "gamma64.hpp": ["gamma", "invgamma", "lgamma", "naka"] * 3,
    "beta64.hpp": ["beta"] * 3,
    "betatransfer64.hpp": ["betapr", "nsbeta", "genbeta", "gb2", "fpareto"] * 3,
    "trgamma64.hpp": ["trgamma", "invtrgamma"],
    "powergamma64.hpp": ["trgamma", "invtrgamma"] * 2,
    "burrrate64.hpp": ["burr", "invburr"],
    "gompertzheld64.hpp": ["gompertz"] * 2,
    "doublepareto64.hpp": ["dblpareto"] * 2,
    "yule64.hpp": ["yulesimon"],
    "zeta64.hpp": ["zeta"],
    "invpareto64.hpp": ["invpareto"] * 2,
    "pareto264.hpp": ["pareto2"] * 2,
    "dnorm64.hpp": ["dnorm"],
    "dgamma64.hpp": ["dgamma"],
    "dweibull64.hpp": ["dweibull"],
    "cmp64.hpp": ["cmp"],
    "cmb64.hpp": ["cmb"],
    "pareto364.hpp": ["pareto3"] * 3,  # fixed threshold
    "paralogis64.hpp": ["paralogis", "invparalogis"] * 2,  # joint and fixed shape
    "paralogis_shape64.hpp": ["paralogis", "invparalogis"],  # fixed scale
    "urn64.hpp": ["hyper"] * 4 + ["nhyper"] * 5,
    "betacount64.hpp": ["bbinom"] * 4 + ["bnbinom"] * 3,
    "ged64.hpp": ["ged"] * 3,
    "foldnorm64.hpp": ["foldnorm"] * 2,
    "triang64.hpp": ["triang"] * 3,
    "extremevalue64.hpp": ["gpd"] * 2 + ["gev"] * 4,  # restricted GEV slices
    "gengamma64.hpp": ["gengamma"] * 3,
    "sgomp64.hpp": ["sgomp"] * 3,  # restricted joint
    "skellam64.hpp": ["skellam"] * 3,  # restricted joint
    "weibullextra64.hpp": ["pgw", "expweibull"] * 4,
    "skewged64.hpp": ["snorm", "sged"] * 3,
    "sstd64.hpp": ["sstd"] * 3,
    "sn64.hpp": ["sn"] * 5,
    "st64.hpp": ["st"] * 3,
    "bhatt64.hpp": ["bhatt"] * 5,
    "emg64.hpp": ["emg"] * 3,
    "nig64.hpp": ["nig"] * 3,
    "slash64.hpp": ["slash"] * 3,
    "tlambda64.hpp": ["tlambda"] * 7,
}


def family(token):
    prefix = token.split("_")[0]
    return ALIASES.get(token, ALIASES.get(prefix, prefix))


def main():
    with ATLAS.open(newline="") as f:
        atlas = {row["family"] for row in csv.DictReader(f)}
    tokens = re.findall(r"^\| `(\w+)` \| (?:binary64|int64) \|", FORMAT.read_text(), re.M)
    if len(set(tokens)) != len(tokens) or not PRODUCER_ONLY <= set(tokens):
        raise ValueError("Check U1 family table and producer-only tokens")
    covered = Counter()

    def add(label, families):
        if label.endswith(".hpp") and not (DEV / "validation/rounding/native" / label).is_file():
            raise ValueError(f"Missing native header {label}")
        covered.update(families)
        print(f"{label:16} {sum(covered.values())} configurations, {len(covered)} family IDs cumulative")

    add("fit64.hpp", map(family, set(tokens) - PRODUCER_ONLY))
    add("U1", map(family, PRODUCER_ONLY))
    for header, families in EXTRA.items():
        add(header, families)
    if unknown := covered.keys() - atlas:
        raise ValueError(f"Unknown family IDs {unknown}")
    # The zero-threshold Fréchet specialization has no extra native call.
    if not {"frechet", "frechet_scale", "frechet_shape"} <= set(tokens):
        raise ValueError("Check the zero-threshold inverse Weibull specialization")
    remaining = atlas - covered.keys() - {"invweibull"}
    print(f"{len(atlas)-len(remaining)}/{len(atlas)} atlas IDs including invweibull as a specialization")
    print(f"{len(remaining)} remaining", *sorted(remaining))


if __name__ == "__main__":
    main()
