"""Check shape-two GED free words with the exact normal models."""
from arb_replay import replay
from verifier import bits


def replay_normal(rows, lines):
    checks = []
    for (mode, p, h, xs), line in zip(rows, lines, strict=True):
        status, domain, *words = line.split()
        if p != 2 or status == "deferred":
            continue
        data = "![" + ",".join(str(int(bits(x),16)) for x in xs) + "]"
        if mode == "joint":
            call = f"WordFit.fit {data}"
        else:
            call = f"HeldFit.fit{mode.capitalize()} {data} {int(bits(h),16)}"
        if status == "certified":
            args = [str(int(w,16)) for w in words] + [str(bool(int(domain))).lower()]
            result = ".certified " + " ".join(args)
            args[-2] = str(int(args[-2]) ^ 1)
            wrong = ".certified " + " ".join(args)
        else:
            result = "." + status
            wrong = ".invalid" if status != "invalid" else ".unbounded"
        checks.append(f"#guard decide ({call} = {result})")
        checks.append(f"#guard !decide ({call} = {wrong})")
    replay("UnivariateML.Family.NormalHeldFit", "UnivariateML.Normal", checks)
