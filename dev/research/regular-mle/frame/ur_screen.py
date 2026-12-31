"""Index the proofs in ur-applications.md, ur-continuous.md and critical.md. Run with --check to verify the CSV."""
import argparse
import csv
import io
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROUTES = {
    "cmb": {443: "size one", **dict.fromkeys([501, 502, 516, 517], "pair")},
    "bbinom": dict.fromkeys([477, 482], "pair"),
    "cmp": {520: "pair"},
    "dgamma": {530: "pair"},
    "dnorm": {536: "pair"},
    "dweibull": dict.fromkeys([542, 543], "pair"),
    "skellam": dict.fromkeys([878, 879], "one zero rate"),
}


INWARD = {
    499, *range(525, 529), 546, 547, 616, 617, 664, 665, *range(692, 701),
    702, 704, 767, 768, 825, 828, 829, *range(882, 886), 926, 942, 943, 944,
}
CONTINUOUS = {
    **dict.fromkeys(INWARD, "excluded - inward endpoint"),
    **dict.fromkeys([500, 548, 703], "critical only - rho = 1"),
    **dict.fromkeys([705, 927], "excluded - requires rho > 1"),
    **dict.fromkeys([666, 667], "held mu - rho zero"),
}


def render():
    output = io.StringIO()
    fields = ["group", "family", "held", "point", "branch"]
    writer = csv.writer(output, lineterminator="\n")
    writer.writerow(["settings_record", *fields, "ur_application"])
    with (HERE / "settings.csv").open(newline="") as source:
        for i, row in enumerate(csv.DictReader(source), 2):
            route = ROUTES.get(row["family"], {}).get(i, CONTINUOUS.get(i, "unassessed"))
            writer.writerow([i, *(row[k] for k in fields), route])
    return output.getvalue()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true")
    target = HERE / "ur-screen.csv"
    result = render()
    if parser.parse_args().check:
        if result != target.read_text():
            raise SystemExit("Review changed settings and update the proof index.")
    else:
        target.write_text(result)
