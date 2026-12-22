"""Identify failed necessary rectangle score signs in rejected U1 records."""
import argparse
import struct
from dataclasses import replace
from decimal import Decimal, localcontext
from collections import Counter
from fractions import Fraction as Q
from pathlib import Path

from campaign_compare import read
from campaign import replay
from wire import Box, FINE_GRID, GRID, RECT_GRID, decode_request, decode_certificate, encode_certificate


def unit(cert):
    return FINE_GRID if cert.mode == "fine" else GRID


def observations(cert):
    grid = unit(cert)
    if cert.z:
        data = [(Q(b.lo, grid), Q(b.hi, grid)) for b in cert.z]
    else:
        points = [Q(struct.unpack(">d", w.to_bytes(8, "big"))[0]) for w in cert.request.words]
        if cert.mode == "scaled":
            exponent = (cert.second >> 52) - 1023
            points = [x / (Q(2) ** exponent) for x in points]
        data = [(x, x) for x in points]
    return data


def widen_center(cert):
    """Exploratory retry for unpaired rectangles, keeping all words fixed."""
    step = (cert.c.hi - cert.c.lo) // 20
    center = Box(cert.c.lo - step, cert.c.hi + step)
    c, k = [(Q(b.lo, RECT_GRID), Q(b.hi, RECT_GRID)) for b in (center, cert.k)]
    data = observations(cert)
    faces = [((v, v), k) for v in c] + [(c, (v, v)) for v in k]

    def endpoint(t):
        return int((Decimal(t.numerator) / t.denominator).exp() * unit(cert))

    def face(cf, kf):
        for lo, hi in data:
            products = [k * z for k in kf for z in (lo - cf[1], hi - cf[0])]
            yield Box(endpoint(min(products)) - 1, endpoint(max(products)) + 2)

    with localcontext() as ctx:
        ctx.prec = 100
        boxes = tuple(b for cf, kf in faces for b in face(cf, kf))
    return replace(cert, c=center, faces=boxes)


def failures(cert):
    """Evaluate LogisticInterval.lean's score bounds on the transmitted rationals."""
    grid = unit(cert)

    def response(b):
        return (1 - Q(2 * grid, grid + b.lo), 1 - Q(2 * grid, grid + b.hi))

    n = len(cert.request.words)
    left, right, bottom, top = (cert.faces[i:i+n] for i in range(0, 4*n, n))
    if not cert.pair:
        if sum(response(b)[0] for b in left) < 0:
            yield "left"
        if sum(response(b)[1] for b in right) > 0:
            yield "right"
    data = observations(cert)
    for face, boxes, k, bound in (("bottom", bottom, cert.k.lo, max),
                                   ("top", top, cert.k.hi, min)):
        score = -n * Q(RECT_GRID, k)
        for (lo, hi), e in zip(data, boxes, strict=True):
            residual = (lo - Q(cert.c.hi, RECT_GRID), hi - Q(cert.c.lo, RECT_GRID))
            score += bound(z * r for z in residual for r in response(e))
        if (face == "bottom" and score > 0) or (face == "top" and score < 0):
            yield face


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("rectangle", type=Path)
    counts = Counter()
    retries = []
    for row in read(parser.parse_args().rectangle):
        if row["result"] == "rejected":
            req = decode_request((row["request"] + "\n").encode())
            cert = decode_certificate((row["certificate"] + "\n").encode(), req)
            counts[row["stratum"], row["family"], tuple(failures(cert))] += 1
            if row["stratum"] == "ordinary" and not cert.pair:
                revised = widen_center(cert)
                retries.append((row["request"] + "\n").encode() + encode_certificate(revised))
    print(counts)
    if retries:
        answers, _ = replay(retries)
        print(f"Wider center accepted for {sum(answers)}/{len(answers)} ordinary retries")
