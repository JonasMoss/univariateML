"""U1 syntax tests. Synthetic payloads deliberately carry no mathematical claim."""
import unittest
from dataclasses import replace

if __package__:
    from . import wire
else:
    import wire


class Wire(unittest.TestCase):
    def test_normal(self):
        r = wire.Request("normal", (0, 2**63, 2**64 - 1))
        prefix = b"U1 normal 3 0 9223372036854775808 18446744073709551615"
        self.assertEqual(wire.encode_request(r), prefix + b"\n")
        for status in ("invalid", "unbounded", "overflow", "defer"):
            c = wire.Certificate(r, status)
            data = prefix + b" " + status.encode() + b"\n"
            self.assertEqual(wire.encode_certificate(c), data)
            self.assertEqual(wire.decode_certificate(data, r), c)
        for flag in (0, 1):
            c = wire.Certificate(r, "ok", 1, 0, flag)
            data = prefix + b" ok 1 0 " + str(flag).encode() + b"\n"
            self.assertEqual(wire.encode_certificate(c), data)
            self.assertEqual(wire.decode_certificate(data, r), c)

    def test_joint(self):
        h = wire.Certificate(wire.Request("huber", (1, 2), 3), "ok", 2**63, 0, 0,
                             mode="core", tags=(1, 2))
        g = wire.Certificate(wire.Request("gompertz", (1, 2)), "ok", 0, 2, 0,
                             mode="growth", growth=(2**107, -1280))
        for c in (h, g):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), c.request), c)
        for bad in (replace(h, tags=(1,)), replace(h, tags=(1, 3)), replace(h, flag=1),
                    replace(g, growth=(2**108, 1)), replace(g, growth=(2**107, -1281)),
                    replace(g, flag=1), replace(g, first=2**63)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_binary_exponent(self):
        box = wire.Box(1, 2)
        disk = wire.Certificate(wire.Request("cauchy", (1,)), "ok", 1, 1, 1,
                                mode="disk2", disk=(1, 1, 1, 1, 1))
        rect = wire.Certificate(wire.Request("burr", (1,), 2), "ok", 1, 1, 1, (box,),
                                mode="asym2", c=box, k=box, faces=(box,)*4, scale_box=box)
        for c in (disk, rect, replace(rect, mode="asym2fine", k=wire.Box(10**60, 10**61))):
            for e in (-1074, 0, 1023):
                scaled = replace(c, exponent=e)
                data = wire.encode_certificate(scaled)
                self.assertEqual(wire.decode_certificate(data, c.request), scaled)
            for e in (-1075, None, 1024):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(replace(c, exponent=e))

    def test_scalar_pair(self):
        q = wire.Request("gb2", (1, 2), 3, 4)
        h = wire.Box(1, 10**520 - 1)
        t = wire.Box(-10**45 + 1, 10**45 - 1)
        c = wire.Certificate(q, "ok", 1, 1, 1, (h, t), mode="asympair",
                             exponent=-1074, scale_box=t)
        raw = wire.encode_certificate(c)
        self.assertEqual(wire.decode_certificate(raw, q), c)
        for bad in (replace(c, z=(wire.Box(1, 10**520), t)), replace(c, exponent=None),
                    replace(c, z=(h, h)), replace(c, scale_box=h),
                    replace(c, request=replace(q, words=(1,)))):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_general_pair(self):
        q = wire.Request("burr", (1, 2), 3)
        box = wire.Box(0, 1)
        logs = wire.Box(1, 10**80-1), wire.Box(-10**80+1, 0)
        c = wire.Certificate(q, "ok", 1, 1, 1, (box, box), mode="asymgeneral",
                             exponent=0, scale_box=box, pair_logs=logs)
        overflow = wire.Certificate(q, "poweroverflow")
        tie = replace(c, mode="asymtie", exponent=None, scale_box=None)
        scaled = replace(tie, mode="asymscaled", z=(box,), pair_logs=())
        for record in (c, tie, scaled, overflow):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(record), q), record)
        for bad in (replace(c, pair_logs=(box,)), replace(c, mode="asympair"),
                    replace(c, pair_logs=(box, wire.Box(0, 10**80))),
                    replace(c, request=replace(q, words=(1, 2, 3))),
                    replace(scaled, z=(box, box)), replace(scaled, request=replace(q, words=(1, 2, 3))),
                    replace(tie, exponent=0), replace(tie, scale_box=box),
                    replace(overflow, first=1),
                    replace(overflow, request=wire.Request("cauchy", (1, 2)))):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_scale_boundary(self):
        q = wire.Request("gb2", (1, 2), 3, 4)
        box = wire.Box(0, 1)
        for status in ("scaleoverflow", "scalezero"):
            c = wire.Certificate(q, status, 1, z=(box, box), mode="asymboundary",
                                 pair_logs=(box, box))
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), q), c)
            for bad in (replace(c, first=0), replace(c, first=0x7ff0000000000000),
                        replace(c, second=0), replace(c, mode="asymgeneral"),
                        replace(c, pair_logs=(box,)), replace(c, request=replace(q, words=(1,))),
                        replace(c, request=wire.Request("cauchy", (1, 2)))):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)

    def test_two_levels(self):
        q = wire.Request("burr", (2, 1, 2), 3)
        box = wire.Box(0, 1)
        finite = wire.Certificate(q, "ok", 1, 2, 1, (box, box), mode="asymlevels",
                                  levels=(1, 2), exponent=0, scale_box=box, pair_logs=(box, box))
        limit = wire.Certificate(q, "scalezero", 1, z=(box, box), mode="levelsboundary",
                                 levels=(1, 2), pair_logs=(box, box))
        for c in (finite, limit, replace(limit, status="scaleoverflow")):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), q), c)
            for bad in (replace(c, levels=(1,)), replace(c, levels=(1, 2**64)),
                        replace(c, request=replace(q, words=(1, 2))),
                        replace(c, mode="asymgeneral"), replace(c, pair_logs=(box,))):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)

    def test_profile(self):
        q = wire.Request("burr", (1, 2, 3), 4)
        box = wire.Box(0, 1)
        faces = (wire.Box(1, 10**76-1),) * 12
        c = wire.Certificate(q, "ok", 1, 2, 1, (box,)*3, mode="asymprofile", c=box, k=box,
                             exponent=0, scale_box=box, locations=(box, box), faces=faces)
        limit = replace(c, status="scalezero", mode="profileboundary", second=None, flag=None,
                        exponent=None, scale_box=None)
        for record in (c, limit, replace(limit, status="scaleoverflow")):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(record), q), record)
            for bad in (replace(record, locations=(box,)), replace(record, faces=faces[:-1]),
                        replace(record, faces=(wire.Box(1, 10**76), *faces[1:])),
                        replace(record, locations=(box, faces[0])),
                        replace(record, request=replace(q, words=(1, 2)))):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)

    def test_huge_boundary(self):
        q = wire.Request("gb2", (1, 2, 3), 4, 5)
        unit = wire.Box(0, 1)
        c = wire.Certificate(q, "scalezero", 12, z=(unit,)*3, mode="hugeboundary",
                             c=unit, k=wire.Box(1, 10**240-1), shift_box=wire.Box(-4, -3))
        for record in (c, replace(c, status="scaleoverflow")):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(record), q), record)
        for bad in (replace(c, shift_box=None), replace(c, shift_box=wire.Box(0, 10**80)),
                    replace(c, k=wire.Box(1, 10**240)), replace(c, first=0),
                    replace(c, z=(unit,)*2), replace(c, status="ok")):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_shifted_finite(self):
        q = wire.Request("gb2", (1, 2, 3), 4, 5)
        z = wire.Box(0, 1)
        c = wire.Certificate(q, "ok", 1, 2, 1, (z,)*3, mode="asymshift", exponent=-12,
                             c=z, k=z, shift_box=wire.Box(-3, -2), scale_box=z)
        self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), q), c)
        for bad in (replace(c, shift_box=None), replace(c, shift_box=wire.Box(0, 10**80)),
                    replace(c, scale_box=None), replace(c, exponent=1024), replace(c, flag=0)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_asymmetric_balanced(self):
        q = wire.Request("gb2", (1, 2), 3, 3)
        z = wire.Box(0, 10**80 - 1)
        c = wire.Certificate(q, "ok", 1, 2, 1, (z, z), mode="asymbalanced", exponent=-1074,
                             c=z, k=wire.Box(1, 10**240 - 1), scale_box=wire.Box(1, 10**45 - 1))
        for record in (c, replace(c, exponent=1023)):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(record), q), record)
        for bad in (replace(c, exponent=1024), replace(c, exponent=-1075), replace(c, z=(z,)),
                    replace(c, c=wire.Box(1, 10**80)), replace(c, k=wire.Box(1, 10**240)),
                    replace(c, scale_box=z), replace(c, scale_box=None), replace(c, flag=0)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_asymmetric_tail(self):
        q = wire.Request("burr", (1, 2), 3)
        box = wire.Box(0, 1)
        sat = wire.Box(0, 0)
        shifts = ((-4097, sat), (4097, sat), (-4096, box), (4096, box)) * 2
        c = wire.Certificate(q, "ok", 1, 2, 1, (box, box), mode="asymtail", exponent=1023,
                             pivot=1, c=box, k=box, locations=(box, box), shifted=shifts,
                             scale_box=box)
        data = (b"U1 burr 2 1 2 3 ok 1 2 1 asymtail 1023 1" + b" 0 1" * 6
                + b" -4097 0 0 4097 0 0 -4096 0 1 4096 0 1" * 2 + b" 0 1\n")
        self.assertEqual(wire.encode_certificate(c), data)
        edge = wire.Box(0, 10**380 - 1)
        limit = replace(c, status="scalezero", mode="tailboundary", second=None, flag=None,
                        exponent=None, scale_box=None, pivot=0, k=wire.Box(1, 10**370 - 1),
                        locations=(edge, edge))
        pivot = replace(c, mode="asympivot", exponent=None, scale_box=None)
        reflected = replace(pivot, mode="asymreflect", mirror=(1, 0))
        for record in (c, pivot, reflected, limit, replace(limit, status="scaleoverflow")):
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(record), q), record)
            for bad in (replace(record, pivot=-1), replace(record, pivot=2),
                        replace(record, k=edge), replace(record, c=wire.Box(0, 10**70)),
                        replace(record, locations=(box, wire.Box(0, 10**380))),
                        replace(record, shifted=shifts[:-1]),
                        replace(record, shifted=((-4098, sat), *shifts[1:])),
                        replace(record, shifted=((4098, sat), *shifts[1:])),
                        replace(record, shifted=((1, wire.Box(0, 10**45)), *shifts[1:]))):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)
        for bad in (replace(c, exponent=-1075), replace(c, scale_box=None),
                    replace(reflected, mirror=(2, 0)), replace(reflected, mirror=(1,)),
                    replace(pivot, exponent=1), replace(pivot, scale_box=box),
                    replace(limit, exponent=1), replace(limit, scale_box=box)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_disk(self):
        r = wire.Request("cauchy", (1, 2))
        c = wire.Certificate(r, "ok", 2**63, 3, 1, mode="disk", disk=(-1, 2, 3, 0, 5))
        data = b"U1 cauchy 2 1 2 ok 9223372036854775808 3 1 disk -1 2 3 0 5\n"
        self.assertEqual(wire.decode_certificate(data, r), c)
        self.assertEqual(wire.encode_certificate(c), data)
        for bad in (replace(c, mode="asym"), replace(c, disk=c.disk[:4]), replace(c, flag=0),
                    replace(c, second=0), replace(c, first=0xfff0000000000000),
                    replace(c, disk=(0, 0, 1, 2, 3)), replace(c, disk=(0, 1, 0, 2, 3)),
                    replace(c, disk=(0, 1, 1, -1, 2)), replace(c, disk=(10**80, 1, 1, 2, 3)),
                    replace(c, request=replace(r, fixed=0))):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_asymmetric(self):
        box = wire.Box
        for family, holds in (("gb2", (2, 3)), ("fpareto", (2, 3, 4)), ("burr", (2,)),
                              ("pareto4", (2, 4)), ("invburr", (2,))):
            r = wire.Request(family, (1,), *holds)
            c = wire.Certificate(r, "ok", 5, 6, 1, (box(-2, -1),), c=box(0, 1), k=box(2, 3),
                                 mode="asym", faces=tuple(box(i, i+1) for i in range(4, 12, 2)),
                                 scale_box=box(12, 13))
            prefix = f"U1 {family} 1 1 ".encode() + b" ".join(str(h).encode() for h in holds)
            data = prefix + b" ok 5 6 1 asym -2 -1 0 1 2 3 4 5 6 7 8 9 10 11 12 13\n"
            self.assertEqual(wire.encode_certificate(c), data)
            self.assertEqual(wire.decode_certificate(data, r), c)
            self.assertEqual(wire.encode_certificate(wire.Certificate(r, "defer")), prefix + b" defer\n")
            fine = replace(c, mode="asymfine", k=box(10**65, 10**70 - 1))
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(fine), r), fine)
            for bad in (replace(fine, k=box(0, 10**70)), replace(fine, mode="asym"),
                        replace(c, first=0), replace(c, mode="wide"), replace(c, z=()),
                        replace(c, c=box(0, 10**50)), replace(c, scale_box=box(5, 2)),
                        replace(c, faces=c.faces[:-1]), replace(c, scale_box=None),
                        replace(c, request=replace(r, fixed=None))):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)
            for field in ("fixed", "threshold", "third")[:len(holds)]:
                with self.assertRaises(ValueError):
                    wire.decode_certificate(data, replace(r, **{field: 7}))

    def test_weibull_order(self):
        r = wire.Request("weibull", (1,))
        box = wire.Box
        c = wire.Certificate(r, "ok", 2, 3, 1, (box(-5, -4),),
                             wire.Probe(6, (box(7, 8),), box(9, 10), box(11, 12)),
                             wire.Probe(13, (box(14, 15),), box(16, 17), box(18, 19)))
        data = (b"U1 weibull 1 1 ok 2 3 1 -5 -4 6 7 8 9 10 11 12 "
                b"13 14 15 16 17 18 19\n")
        self.assertEqual(wire.encode_certificate(c), data)
        self.assertEqual(wire.decode_certificate(data, r), c)
        self.assertEqual(wire.decode_certificate(b"U1 weibull 1 1 defer\n", r),
                         wire.Certificate(r, "defer"))
        for bad in (replace(c, first=0), replace(c, second=0x7ff0000000000000),
                    replace(c, flag=0), replace(c, a=replace(c.a, k=0)),
                    replace(c, b=replace(c.b, k=10**40)), replace(c, z=()),
                    replace(c, z=(box(-10**40, 0),)), replace(c, z=(box(1, 0),)),
                    wire.Certificate(r, "invalid")):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_shifted_probes(self):
        box = wire.Box(0, 1)
        p = wire.Probe(2, (box,), box, box)
        for family in ("weibull", "frechet", "gumbel"):
            req = wire.Request(family, (1,), 0 if family == "frechet" else None)
            z = () if family == "gumbel" else (box,)
            c = wire.Certificate(req, "ok", 1, 1, 1, z, p, p)
            for a, b in ((0, -2), (3, 0), (-wire.GRID_MAX, wire.GRID_MAX)):
                shifted = replace(c, a=replace(p, shift=a), b=replace(p, shift=b))
                raw = wire.encode_certificate(shifted)
                self.assertEqual(raw.count(b" shift "), int(a != 0) + int(b != 0))
                self.assertEqual(wire.decode_certificate(raw, req), shifted)
        req = wire.Request("gumbel", (1,))
        c = wire.Certificate(req, "ok", 1, 1, 1, a=p, b=p)
        raw = b"U1 gumbel 1 1 ok 1 1 1 shift -3 2 0 1 0 1 0 1 2 0 1 0 1 0 1\n"
        self.assertEqual(wire.encode_certificate(replace(c, a=replace(p, shift=-3))), raw)
        for bad in (b"0", b"-0", b"03", b"-03", b"+3", b"", b"shift 3",
                    str(10**40).encode(), str(-10**40).encode()):
            with self.assertRaises(ValueError):
                wire.decode_certificate(raw.replace(b"-3", bad), req)
        for bad in (False, 0., 10**40, -10**40):
            with self.assertRaises(ValueError):
                wire.encode_certificate(replace(c, b=replace(p, shift=bad)))

    def test_joint_settings(self):
        box = wire.Box(-wire.FINE_MAX, wire.FINE_MAX)
        probe = wire.Probe(wire.FINE_MAX, (box,), box, box, -wire.FINE_MAX)
        for family in ("weibull", "frechet", "gumbel", "loglogistic"):
            req = wire.Request(family, (1,), 0 if family == "frechet" else None)
            z = () if family == "gumbel" else (box,)
            c = wire.Certificate(req, "ok", 1, 1, 1, z, mode="fine")
            if family == "loglogistic":
                c = replace(c, lower=box, upper=box, c=box, k=box, pair=1, faces=(box,) * 4)
            else:
                c = replace(c, a=probe, b=probe)
            raw = wire.encode_certificate(c)
            self.assertEqual(wire.decode_certificate(raw, req), c)
            both = raw.replace(b"fine", b"finewide")
            if family == "loglogistic":
                with self.assertRaises(ValueError):
                    wire.decode_certificate(both, req)
            else:
                self.assertEqual(wire.decode_certificate(both, req), replace(c, mode="finewide"))
            for tag in (b"wide", b"fine wide", b"fine fine", b"other"):
                with self.assertRaises(ValueError):
                    wire.decode_certificate(raw.replace(b"fine", tag), req)
            with self.assertRaises(ValueError):
                wire.decode_certificate(raw.replace(str(wire.FINE_MAX).encode(),
                                                   str(wire.FINE_MAX + 1).encode()), req)
            small = raw.replace(str(wire.FINE_MAX).encode(), b"2").replace(b"fine", b"wide")
            self.assertEqual(wire.encode_certificate(wire.decode_certificate(small, req)), small)

    def test_scaled(self):
        z = wire.Box(1, 2)
        p = wire.Probe(3, (z,), z, z)
        for family in ("gumbel", "logistic"):
            req = wire.Request(family, (1,))
            c = wire.Certificate(req, "ok", 0, 1, 1, mode="scaled")
            if family == "gumbel":
                c = replace(c, a=p, b=p)
            else:
                c = replace(c, c=z, k=z, pair=0, faces=(z,) * 4)
            raw = wire.encode_certificate(c)
            self.assertEqual(wire.decode_certificate(raw, req), c)
            for tag in (b"scaled scaled", b"scaled fine", b"wide scaled"):
                with self.assertRaises(ValueError):
                    wire.decode_certificate(raw.replace(b"scaled", tag), req)
        req = wire.Request("weibull", (1,))
        with self.assertRaises(ValueError):
            wire.encode_certificate(wire.Certificate(req, "ok", 1, 1, 1, (z,), p, p, mode="scaled"))

    def test_fixed(self):
        for family in ("frechet", "normal_mean", "normal_sd", "halfnormal_center",
                       "halfnormal_spread", "laplace", "binomial", "negbinomial",
                       "discrete_laplace"):
            r = wire.Request(family, (1, 2**63), wire.WORD_MAX)
            prefix = f"U1 {family} 2 1 9223372036854775808".encode()
            data = prefix + b" 18446744073709551615\n"
            self.assertEqual(wire.encode_request(r), data)
            self.assertEqual(wire.decode_request(data), r)
            for suffix in (b"", b" -1", b" 2 3"):
                with self.assertRaises(ValueError):
                    wire.decode_request(prefix + suffix + b"\n")
            with self.assertRaises(ValueError):
                wire.decode_certificate(data[:-1] + b" defer\n", replace(r, fixed=0))

    def test_exact(self):
        for family in ("normal_mean", "normal_sd", "halfnormal_center", "halfnormal_spread",
                       "laplace", "exponential", "rayleigh", "poisson", "geometric",
                       "binomial", "negbinomial", "discrete_laplace"):
            r = wire.Request(family, (1,), 0 if family in wire.FIXED else None)
            c = wire.Certificate(r, "ok", 2, flag=1)
            raw = wire.encode_request(r)[:-1] + b" ok 2 1\n"
            self.assertEqual(wire.encode_certificate(c), raw)
            self.assertEqual(wire.decode_certificate(raw, r), c)
            with self.assertRaises(ValueError):
                wire.encode_certificate(replace(c, second=2))
        for family, status in (("halfnormal", "overflow"), ("normal_sd", "unbounded"),
                               ("discrete_laplace", "unattained"), ("rayleigh", "multiple"),
                               ("binomial", "multiple"), ("negbinomial", "multiple")):
            r = wire.Request(family, (0,), 0 if family in wire.FIXED else None)
            c = wire.Certificate(r, status)
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), r), c)
        r = wire.Request("halfnormal", (0, 1))
        c = wire.Certificate(r, "ok", 2, 3, 0)
        self.assertEqual(wire.encode_certificate(c), b"U1 halfnormal 2 0 1 ok 2 3 0\n")
        for status in ("multiple", "unattained"):
            with self.assertRaises(ValueError):
                wire.encode_certificate(wire.Certificate(r, status))

    def test_rational(self):
        for family, count, pair in (("cauchy_scale", 1, False), ("hcauchy_scale", 1, False),
                                    ("hcauchy", 0, True), ("lst_scale", 2, False),
                                    ("std_sd", 2, False), ("ht_scale", 2, False),
                                    ("ht", 1, True), ("fatigue", 1, True)):
            req = wire.Request(family, (7,), *[8, 9][:count])
            prefix = f"U1 {family} 1 7".encode() + b" 8 9"[:2*count]
            self.assertEqual(wire.encode_request(req), prefix + b"\n")
            cert = wire.Certificate(req, "ok", 5, 6 if pair else None, 0)
            raw = prefix + (b" ok 5 6 0\n" if pair else b" ok 5 0\n")
            self.assertEqual(wire.encode_certificate(cert), raw)
            self.assertEqual(wire.decode_certificate(raw, req), cert)
            for status in ("invalid", "unbounded", "overflow", "defer", "unattained"):
                c = wire.Certificate(req, status)
                if family == "fatigue" and status == "unattained":
                    with self.assertRaises(ValueError):
                        wire.encode_certificate(c)
                else:
                    self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), req), c)
            with self.assertRaises(ValueError):
                wire.encode_certificate(replace(cert, second=None if pair else 6))
            with self.assertRaises(ValueError):
                wire.decode_request(prefix + b" 1\n")
            with self.assertRaises(ValueError):
                wire.decode_request(prefix[:-2] + b"\n")
            if count == 2:
                with self.assertRaises(ValueError):
                    wire.decode_certificate(raw, replace(req, threshold=8))

    def test_inverse(self):
        box = wire.Box(0, 1)
        p = wire.Probe(1, (box,), box, box)
        for family in ("gumbel", "frechet"):
            r = wire.Request(family, (2,), 0 if family == "frechet" else None)
            z = (box,) if family == "frechet" else ()
            c = wire.Certificate(r, "ok", 1 if z else 2**63 + 1, 2, 1, z, p, p)
            self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), r), c)
            for bad in (replace(c, z=() if z else (box,)), replace(c, first=0xfff0000000000000)):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)

    def test_rectangle(self):
        box = wire.Box
        r = wire.Request("loglogistic", (1,))
        faces = tuple(box(i, i + 1) for i in (12, 14, 16, 18))
        c = wire.Certificate(r, "ok", 2, 3, 1, (box(-1, 0),), lower=box(4, 5),
                             upper=box(6, 7), pair=1, c=box(8, 9), k=box(10, 11), faces=faces)
        data = (b"U1 loglogistic 1 1 ok 2 3 1 -1 0 4 5 6 7 1 8 9 10 11 "
                b"12 13 14 15 16 17 18 19\n")
        self.assertEqual(wire.encode_certificate(c), data)
        self.assertEqual(wire.decode_certificate(data, r), c)
        for bad in (replace(c, lower=None), replace(c, pair=2), replace(c, k=box(1, 10**80)),
                    replace(c, c=box(-10**80, 0)), replace(c, faces=faces[:-1]),
                    replace(c, faces=(box(0, 10**40),) * 4)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)
        r = wire.Request("logistic", (0,) * 64)
        c = wire.Certificate(r, "ok", 0, 1, 1, pair=0, c=box(1 - 10**80, 10**80 - 1),
                             k=box(1, 10**80 - 1), faces=(box(0, 1),) * 256)
        self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), r), c)

    def test_held_cuts(self):
        box = wire.Box
        for family in ("weibull_scale", "weibull_shape", "frechet_scale", "frechet_shape",
                       "loglogistic_scale", "loglogistic_shape", "logistic_location",
                       "gumbel_location", "logistic_scale", "gumbel_scale"):
            logged = family.startswith(("weibull_", "frechet_", "loglogistic_"))
            location = family.endswith("_location")
            threshold = 0 if family.startswith("frechet_") else None
            r = wire.Request(family, (1, 2), 3, threshold)
            prefix = f"U1 {family} 2 1 2 3".encode() + (b" 0" if threshold is not None else b"")
            self.assertEqual(wire.encode_request(r), prefix + b"\n")
            c = wire.Certificate(r, "ok", 0 if location else 4, flag=1, mode="cuts",
                                 e_lower=(box(5, 6), box(7, 8)), e_upper=(box(9, 10), box(11, 12)))
            data = prefix + (b" ok 0" if location else b" ok 4") + b" 1 cuts"
            if logged:
                c = replace(c, z=(box(-8, -7), box(-6, -5)), lower=box(-4, -3), upper=box(-2, -1))
                data += b" -8 -7 -6 -5 -4 -3 -2 -1"
            data += b" 5 6 7 8 9 10 11 12\n"
            self.assertEqual(wire.encode_certificate(c), data)
            self.assertEqual(wire.decode_certificate(data, r), c)
            self.assertEqual(wire.decode_certificate(prefix + b" defer\n", r), wire.Certificate(r, "defer"))
            for bad in (replace(c, mode=None), replace(c, flag=0), replace(c, second=1),
                        replace(c, first=0x7ff0000000000000 if location else 0),
                        replace(c, e_lower=()), replace(c, e_upper=(box(1, 10**40),) * 2),
                        replace(c, z=() if logged else (box(0, 1),) * 2),
                        wire.Certificate(r, "invalid")):
                with self.assertRaises(ValueError):
                    wire.encode_certificate(bad)
            for bad in (replace(r, fixed=None), replace(r, threshold=1 if threshold is None else None)):
                with self.assertRaises(ValueError):
                    wire.encode_request(bad)
            with self.assertRaises(ValueError):
                wire.decode_certificate(data, replace(r, fixed=4))
            if threshold is not None:
                with self.assertRaises(ValueError):
                    wire.decode_certificate(data, replace(r, threshold=2**63))

    def test_held_reflect(self):
        r = wire.Request("logistic_location", (0, 1), 2)
        c = wire.Certificate(r, "ok", 2**63 + 1, flag=1, mode="reflect")
        data = b"U1 logistic_location 2 0 1 2 ok 9223372036854775809 1 reflect\n"
        self.assertEqual(wire.encode_certificate(c), data)
        self.assertEqual(wire.decode_certificate(data, r), c)
        for bad in (replace(c, request=replace(r, family="gumbel_location")),
                    replace(c, mode="cuts"), replace(c, mode="pair"), replace(c, pair=1),
                    replace(c, first=0xfff0000000000000)):
            with self.assertRaises(ValueError):
                wire.encode_certificate(bad)

    def test_maximum_fields(self):
        r = wire.Request("weibull", (wire.WORD_MAX,) * 64)
        m = 10**40 - 1
        box = wire.Box(-m, m)
        probe = wire.Probe(m, (box,) * 64, box, box)
        c = wire.Certificate(r, "ok", 1, 0x7fefffffffffffff, 1, (box,) * 64, probe, probe)
        self.assertEqual(wire.decode_certificate(wire.encode_certificate(c), r), c)
        for n in (0, 65):
            with self.assertRaises(ValueError):
                wire.encode_request(wire.Request("normal", (1,) * n))

    def test_canonical_bytes(self):
        for field in (b"", b"00", b"+1", b"-0", b"-1", b"1.0", b"1e0", b"1_0",
                      b"18446744073709551616", b"1 ", b" 1", b"1\r", b"\t1",
                      b"1\x00", b"\xff", b"9" * 65536):
            with self.assertRaises(ValueError):
                wire.decode_request(b"U1 normal 1 " + field + b"\n")
        for data in (b"U2 normal 1 1\n", b"U1 other 1 1\n", b"U1 normal 1 1",
                     b"U1 normal 2 1\n", b"U1 normal 1 1 2\n", b"U1 normal 1 1\n\n"):
            with self.assertRaises(ValueError):
                wire.decode_request(data)

    def test_binding_and_variants(self):
        r = wire.Request("normal", (0, 1))
        for suffix in (b"ok 1 2", b"ok 1 2 2", b"ok 1 2 1 0", b"invalid 1", b"error"):
            with self.assertRaises(ValueError):
                wire.decode_certificate(b"U1 normal 2 0 1 " + suffix + b"\n", r)
        for other in (replace(r, words=(1, 0)), replace(r, words=(2**63, 1)),
                      replace(r, family="weibull")):
            with self.assertRaises(ValueError):
                wire.decode_certificate(b"U1 normal 2 0 1 defer\n", other)


if __name__ == "__main__":
    unittest.main()
