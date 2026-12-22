"""Compare the same 206 rational requests in C++, Python and Lean."""
from pathlib import Path
import sys

from check_bridge import pair, run, verify
from check_rational import word
from wire import Certificate, Request, encode_request, encode_certificate

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "native"))
from compare_rational64 import cases, reference


def request(mode, x, mu, nu):
    names = [("cauchy_scale", "lst_scale"), ("std_sd", "std_sd"),
             ("hcauchy_scale", "ht_scale"), ("hcauchy", "ht"), ("fatigue", "fatigue")]
    kind = names[mode][nu != 1]
    holds = [] if mode == 3 else [word(mu)]
    if nu != 1 and mode != 4:
        holds.append(word(nu))
    return Request(kind, tuple(map(word, x)), *holds)


def expected(case):
    req = request(*case)
    status, *payload = reference(*case).split()
    if status != "0":
        return Certificate(req, {"2": "invalid", "3": "unbounded",
                                 "5": "unattained", "6": "overflow"}[status])
    flag, *words = payload
    return Certificate(req, "ok", *(int(w, 16) for w in words), flag=int(flag))


def main(exe):
    records = [expected(case) for case in cases()]
    raw, _ = run([exe], b"".join(encode_request(c.request) for c in records))
    for c, row in zip(records, raw.splitlines(keepends=True), strict=True):
        if row != encode_certificate(c):
            raise AssertionError((c, row))
    print(f"{len(records)} exact Python comparisons passed", flush=True)
    verify("rational cross-check", [(c.request.family, pair(c), b"accept\n") for c in records])


if __name__ == "__main__":
    main(Path(sys.argv[1]).resolve())
