"""Canonical U1 line codec. Parsing checks syntax and request identity only."""
from dataclasses import dataclass

MAX_LINE = 65536
MAX_N = 64
GRID = 10**26
WORD_MAX = 2**64 - 1
GRID_MAX = 10**40 - 1
FINE_GRID = 10**42
FINE_MAX = 10**62 - 1
RECT_GRID = 10**60
RECT_MAX = 10**80 - 1
DISK_GRID = 10**50
DISK_MAX = 10**80 - 1
ASYM_GRID = 10**30
ASYM_MAX = 10**50 - 1
ASYM_FINE_GRID = 10**48
ASYM_FINE_MAX = 10**70 - 1

HELD_FRECHET = {"frechet_scale", "frechet_shape"}
HELD_LOGGED = HELD_FRECHET | {"weibull_scale", "weibull_shape",
                              "loglogistic_scale", "loglogistic_shape"}
HELD = HELD_LOGGED | {"gumbel_location", "gumbel_scale", "logistic_location", "logistic_scale"}
# EXACT is the original fixed-width campaign population. Keep it stable for
# the archived strata and distinguish the new rational score searches.
CENTER_DF = {"lst_scale", "std_sd", "ht_scale"}
PAIR_RATIONAL = {"hcauchy", "ht", "fatigue"}
RATIONAL = CENTER_DF | PAIR_RATIONAL | {"cauchy_scale", "hcauchy_scale"}
ASYM = {"gb2", "fpareto", "burr", "pareto4", "invburr"}
TWO_FIXED = HELD_FRECHET | CENTER_DF | {"gb2", "fpareto", "pareto4"}
FIXED = {"huber"} | ASYM | HELD | (RATIONAL - {"hcauchy"}) | {
    "frechet", "normal_mean", "normal_sd", "halfnormal_center", "halfnormal_spread",
    "laplace", "binomial", "negbinomial", "discrete_laplace",
}
PAIR_EXACT = {"normal", "halfnormal"}
EXACT = PAIR_EXACT | {"normal_mean", "normal_sd", "halfnormal_center",
                      "halfnormal_spread", "laplace", "exponential", "rayleigh",
                      "poisson", "geometric", "binomial", "negbinomial", "discrete_laplace"}
PROFILE = {"gumbel", "frechet", "weibull", "logistic", "loglogistic"}
COMPACT = EXACT | RATIONAL
PAIR_COMPACT = PAIR_EXACT | PAIR_RATIONAL
FAMILIES = COMPACT | PROFILE | HELD | ASYM | {"cauchy", "huber", "gompertz"}
UNBOUNDED_FITS = PAIR_EXACT | RATIONAL | {"normal_sd", "halfnormal_spread", "laplace", "exponential"}
STATUS_FAMILIES = {
    "invalid": COMPACT | ASYM | {"gompertz"},
    "unbounded": UNBOUNDED_FITS | ASYM | {"cauchy", "huber", "gompertz"},
    "overflow": UNBOUNDED_FITS,
    "poweroverflow": ASYM,
    "multiple": {"cauchy", "huber", "rayleigh", "binomial", "negbinomial"},
    "unattained": {"cauchy", "gompertz", "discrete_laplace"} | (RATIONAL - {"fatigue"}),
}


@dataclass(frozen=True)
class Request:
    family: str
    words: tuple[int, ...]
    fixed: int | None = None
    threshold: int | None = None  # Second hold in wire order.
    third: int | None = None  # F-Pareto minimum.


@dataclass(frozen=True)
class Box:
    lo: int
    hi: int


@dataclass(frozen=True)
class Probe:
    k: int
    weights: tuple[Box, ...]
    cut_log: Box
    cut_power: Box
    shift: int = 0


@dataclass(frozen=True)
class Certificate:
    request: Request
    status: str
    first: int | None = None
    second: int | None = None
    flag: int | None = None
    z: tuple[Box, ...] = ()
    a: Probe | None = None
    b: Probe | None = None
    lower: Box | None = None
    upper: Box | None = None
    pair: int | None = None
    c: Box | None = None
    k: Box | None = None
    faces: tuple[Box, ...] = ()
    mode: str | None = None
    e_lower: tuple[Box, ...] = ()
    e_upper: tuple[Box, ...] = ()
    disk: tuple[int, ...] = ()
    scale_box: Box | None = None
    tags: tuple[int, ...] = ()
    growth: tuple[int, ...] = ()
    exponent: int | None = None
    pair_logs: tuple[Box, ...] = ()
    levels: tuple[int, ...] = ()
    locations: tuple[Box, ...] = ()
    pivot: int | None = None
    shifted: tuple[tuple[int, Box], ...] = ()
    shift_box: Box | None = None
    mirror: tuple[int, ...] = ()


class _Reader:
    def __init__(self, data: bytes):
        if len(data) > MAX_LINE + 1 or not data.endswith(b"\n"):
            raise ValueError("oversized or unterminated line")
        self.tokens = iter(data[:-1].split(b" "))
        self.peek = next(self.tokens, None)

    def token(self):
        token, self.peek = self.peek, next(self.tokens, None)
        if not token:
            raise ValueError("missing or empty field")
        return token

    def finish(self):
        if self.peek is not None:
            raise ValueError("extra fields")

    def integer(self, lo=0, hi=WORD_MAX):
        return self.parse_integer(self.token(), lo, hi)

    @staticmethod
    def parse_integer(token, lo, hi):
        digits = token.removeprefix(b"-")
        if len(digits) > (520 if hi > 10**80 else 80) or not digits.isdigit():
            raise ValueError("invalid integer")
        value = int(token)
        if not lo <= value <= hi or str(value).encode() != token:
            raise ValueError("out of range or noncanonical integer")
        return value

    def request(self):
        if self.token() != b"U1":
            raise ValueError("unknown version")
        family = self.token().decode("ascii")
        if family not in FAMILIES:
            raise ValueError("unknown family")
        n = self.integer(1, MAX_N)
        words = tuple(self.integer() for _ in range(n))
        fixed = self.integer() if family in FIXED else None
        threshold = self.integer() if family in TWO_FIXED else None
        third = self.integer() if family == "fpareto" else None
        return Request(family, words, fixed, threshold, third)

    def box(self, limit=GRID_MAX):
        lo = self.integer(-limit, limit)
        return Box(lo, self.integer(lo, limit))

    def probe(self, n, limit):
        first = self.token()
        shift = 0
        if first == b"shift":
            shift = self.integer(-limit, limit)
            if shift == 0:
                raise ValueError("omit a zero shift")
            first = self.token()
        k = self.parse_integer(first, 1, limit)
        weights = tuple(self.box(limit) for _ in range(n))
        return Probe(k, weights, self.box(limit), self.box(limit), shift)


def decode_request(data: bytes) -> Request:
    reader = _Reader(data)
    request = reader.request()
    reader.finish()
    return request


def decode_certificate(data: bytes, expected: Request) -> Certificate:
    """Bind to an independently supplied request. Even 'ok' still needs replay."""
    reader = _Reader(data)
    request = reader.request()
    if request != expected:
        raise ValueError("request mismatch")
    status = reader.token().decode("ascii")
    family = request.family
    if status == "defer" or family in STATUS_FAMILIES.get(status, ()):
        result = Certificate(request, status)
    elif status in ("scalezero", "scaleoverflow") and family in ASYM and len(request.words) >= 2:
        first = reader.integer(1, 0x7fefffffffffffff)
        if reader.peek == b"hugeboundary":
            reader.token()
            z = tuple(reader.box(RECT_MAX) for _ in request.words)
            result = Certificate(request, status, first, z=z, mode="hugeboundary",
                                 c=reader.box(RECT_MAX), k=reader.box(10**240 - 1),
                                 shift_box=reader.box(RECT_MAX))
        elif reader.peek == b"tailboundary":
            reader.token()
            result = _asymmetric_tail(reader, request, status, first)
        elif reader.peek == b"profileboundary":
            reader.token()
            result = _asymmetric_profile(reader, request, status, first)
        else:
            many = len(request.words) > 2
            mode = "levelsboundary" if many else "asymboundary"
            if reader.token() != mode.encode():
                raise ValueError("missing asymmetric boundary witness")
            levels = (reader.integer(), reader.integer()) if many else ()
            h = reader.box(10**520 - 1)
            t = reader.box(10**45 - 1)
            logs = tuple(reader.box(10**80 - 1) for _ in range(2))
            result = Certificate(request, status, first, z=(h, t), mode=mode, pair_logs=logs, levels=levels)
    elif status != "ok":
        raise ValueError("unknown outcome")
    elif family in COMPACT:
        first = reader.integer()
        second = reader.integer() if family in PAIR_COMPACT else None
        result = Certificate(request, status, first, second, reader.integer(0, 1))
    else:
        result = _profile(reader, request)
    reader.finish()
    return result


def _asymmetric_tail(reader, request, status, first, second=None, mode="tailboundary"):
    n = len(request.words)
    finite = status == "ok"
    exponent = reader.integer(-1074, 1023) if mode == "asymtail" else None
    pivot = reader.integer(0, n - 1)
    z = tuple(reader.box(RECT_MAX) for _ in range(n))
    mirror = tuple(reader.integer(0, n-1) for _ in range(n)) if mode == "asymreflect" else ()
    c = reader.box(ASYM_FINE_MAX)  # Offset from z[pivot].
    k = reader.box(10**370 - 1)
    locations = (reader.box(10**380 - 1), reader.box(10**380 - 1))
    shifted = tuple((reader.integer(-4097, 4097), reader.box(10**45 - 1)) for _ in range(4*n))
    scale = reader.box(10**45 - 1) if mode == "asymtail" else None
    return Certificate(request, status, first, second, 1 if finite else None, z, c=c, k=k,
                       mode=mode, mirror=mirror, scale_box=scale,
                       exponent=exponent, locations=locations, pivot=pivot, shifted=shifted)


def _asymmetric_profile(reader, request, status, first, second=None):
    n = len(request.words)
    finite = status == "ok"
    exponent = reader.integer(-1074, 1023) if finite else None
    z = tuple(reader.box(ASYM_FINE_MAX) for _ in range(n))
    c, k, bottom, top = (reader.box(ASYM_FINE_MAX) for _ in range(4))
    faces = tuple(reader.box(10**76 - 1) for _ in range(4*n))
    scale = reader.box(ASYM_FINE_MAX) if finite else None
    return Certificate(request, status, first, second, 1 if finite else None, z, c=c, k=k,
                       faces=faces, mode="asymprofile" if finite else "profileboundary",
                       scale_box=scale, exponent=exponent, locations=(bottom, top))


def _profile(reader, request):
    family = request.family
    n = len(request.words)
    last = 0x7fefffffffffffff
    if family in ("huber", "gompertz"):
        first = reader.integer()
        second = reader.integer(0, last)
        flag = reader.integer(0, 1)
        mode = reader.token().decode("ascii")
        if family == "huber" and mode == "core" and first % 2**63 <= last and flag == bool(second):
            return Certificate(request, "ok", first, second, flag, mode=mode,
                               tags=tuple(reader.integer(0, 2) for _ in range(n)))
        if (family == "gompertz" and mode == "growth" and first <= last
                and flag == bool(first and second)):
            growth = (reader.integer(2**107, 2**108-1), reader.integer(-1280, 1024))
            return Certificate(request, "ok", first, second, flag, mode=mode, growth=growth)
        raise ValueError("invalid joint certificate")
    if family in ("cauchy", "gumbel", "logistic", "gumbel_location", "logistic_location"):
        first = reader.integer()
        if first % 2**63 > last:
            raise ValueError("nonfinite location")
    else:
        first = reader.integer(1, last)
    if family in HELD:
        return _held(reader, request, first)
    second = reader.integer(1, last)
    flag = reader.integer(1, 1)
    if family == "cauchy":
        mode = reader.token().decode("ascii")
        if mode not in ("disk", "disk2"):
            raise ValueError("missing disk")
        exponent = reader.integer(-1074, 1023) if mode == "disk2" else None
        disk = (reader.integer(-DISK_MAX, DISK_MAX), reader.integer(1, DISK_MAX),
                reader.integer(1, DISK_MAX), reader.integer(0, DISK_MAX),
                reader.integer(0, DISK_MAX))
        return Certificate(request, "ok", first, second, flag, mode=mode, disk=disk, exponent=exponent)
    if family in ASYM:
        mode = reader.token().decode("ascii")
        if mode == "asymscaled" and n == 2:
            return Certificate(request, "ok", first, second, flag, (reader.box(10**520 - 1),), mode=mode)
        if (mode in ("asympair", "asymgeneral", "asymtie") and n == 2) or (mode == "asymlevels" and n > 2):
            levels = (reader.integer(), reader.integer()) if n > 2 else ()
            exponent = None if mode == "asymtie" else reader.integer(-1074, 1023)
            h = reader.box(10**520 - 1)
            t = reader.box(10**45 - 1)
            scale = None if mode == "asymtie" else reader.box(10**45 - 1)
            logs = tuple(reader.box(10**80 - 1) for _ in range(2)) if mode != "asympair" else ()
            return Certificate(request, "ok", first, second, flag, (h, t), mode=mode,
                               scale_box=scale, exponent=exponent, pair_logs=logs, levels=levels)
        if mode in ("asymbalanced", "asymshift"):
            exponent = reader.integer(-1074, 1023)
            z = tuple(reader.box(RECT_MAX) for _ in range(n))
            return Certificate(request, "ok", first, second, flag, z, mode=mode, exponent=exponent,
                               c=reader.box(RECT_MAX), k=reader.box(10**240 - 1),
                               shift_box=reader.box(RECT_MAX) if mode == "asymshift" else None,
                               scale_box=reader.box(10**45 - 1))
        if mode in ("asymtail", "asympivot", "asymreflect"):
            return _asymmetric_tail(reader, request, "ok", first, second, mode)
        if mode == "asymprofile":
            return _asymmetric_profile(reader, request, "ok", first, second)
        if mode not in ("asym", "asymfine", "asym2", "asym2fine"):
            raise ValueError("missing asymmetric rectangle")
        exponent = reader.integer(-1074, 1023) if mode in ("asym2", "asym2fine") else None
        limit = ASYM_FINE_MAX if mode in ("asymfine", "asym2fine") else ASYM_MAX
        z = tuple(reader.box(limit) for _ in range(n))
        c, k = reader.box(limit), reader.box(limit)
        faces = tuple(reader.box(limit) for _ in range(4 * n))
        return Certificate(request, "ok", first, second, flag, z, c=c, k=k, faces=faces,
                           mode=mode, scale_box=reader.box(limit), exponent=exponent)
    mode = None
    if (family in ("gumbel", "logistic") and reader.peek == b"scaled" or
            family != "logistic" and reader.peek in (b"wide", b"fine") or
            family in ("weibull", "frechet", "gumbel") and reader.peek == b"finewide"):
        mode = reader.token().decode("ascii")
    limit = FINE_MAX if mode in ("fine", "finewide") else GRID_MAX
    z = () if family in ("gumbel", "logistic") else tuple(reader.box(limit) for _ in range(n))
    if family in ("weibull", "frechet", "gumbel"):
        return Certificate(request, "ok", first, second, flag, z,
                           reader.probe(n, limit), reader.probe(n, limit), mode=mode)
    lower = upper = None
    if family == "loglogistic":
        lower, upper = reader.box(limit), reader.box(limit)
    return Certificate(request, "ok", first, second, flag, z, mode=mode, lower=lower, upper=upper,
                       pair=reader.integer(0, 1), c=reader.box(RECT_MAX), k=reader.box(RECT_MAX),
                       faces=tuple(reader.box(limit) for _ in range(4 * n)))


def _held(reader, request, first):
    flag = reader.integer(1, 1)
    mode = reader.token().decode("ascii")
    if mode == "reflect" and request.family == "logistic_location":
        return Certificate(request, "ok", first, flag=flag, mode=mode)
    if mode != "cuts":
        raise ValueError("invalid held witness mode")
    n = len(request.words)
    z = ()
    lower = upper = None
    if request.family in HELD_LOGGED:
        z = tuple(reader.box() for _ in range(n))
        lower, upper = reader.box(), reader.box()
    return Certificate(request, "ok", first, flag=flag, mode=mode, z=z, lower=lower, upper=upper,
                       e_lower=tuple(reader.box() for _ in range(n)),
                       e_upper=tuple(reader.box() for _ in range(n)))


def _number(value):
    if type(value) is not int:
        raise ValueError("expected an integer")
    return str(value)


def encode_request(request: Request) -> bytes:
    fields = ["U1", request.family, str(len(request.words)), *map(_number, request.words)]
    if request.fixed is not None:
        fields.append(_number(request.fixed))
    if request.threshold is not None:
        fields.append(_number(request.threshold))
    if request.third is not None:
        fields.append(_number(request.third))
    data = (" ".join(fields) + "\n").encode("ascii")
    if decode_request(data) != request:
        raise ValueError("invalid request")
    return data


def encode_certificate(certificate: Certificate) -> bytes:
    # Decode again to enforce the same bounds, field counts and variants in both
    # directions. Equality catches misplaced fields that would otherwise shift.
    fields = [certificate.status]
    for value in (certificate.first, certificate.second, certificate.flag):
        if value is not None:
            fields.append(_number(value))

    def add_box(box):
        fields.extend((_number(box.lo), _number(box.hi)))

    if certificate.mode is not None:
        fields.append(certificate.mode)
    fields.extend(map(_number, certificate.levels))
    if certificate.exponent is not None:
        fields.append(_number(certificate.exponent))
    if certificate.pivot is not None:
        fields.append(_number(certificate.pivot))
    fields.extend(map(_number, certificate.tags + certificate.growth + certificate.disk))
    for box in certificate.z:
        add_box(box)
    for probe in (certificate.a, certificate.b):
        if probe is not None:
            shift = _number(probe.shift)
            if shift != "0":
                fields.extend(("shift", shift))
            fields.append(_number(probe.k))
            for box in probe.weights:
                add_box(box)
            add_box(probe.cut_log)
            add_box(probe.cut_power)
    for box in (certificate.lower, certificate.upper):
        if box is not None:
            add_box(box)
    fields.extend(_number(i) for i in certificate.mirror)
    if certificate.pair is not None:
        fields.append(_number(certificate.pair))
    for box in (certificate.c, certificate.k, certificate.shift_box):
        if box is not None:
            add_box(box)
    for box in (*certificate.locations, *certificate.faces, *certificate.e_lower, *certificate.e_upper):
        add_box(box)
    for shift, box in certificate.shifted:
        fields.append(_number(shift))
        add_box(box)
    if certificate.scale_box is not None:
        add_box(certificate.scale_box)
    for box in certificate.pair_logs:
        add_box(box)
    prefix = encode_request(certificate.request)[:-1]
    data = prefix + b" " + (" ".join(fields) + "\n").encode("ascii")
    if decode_certificate(data, certificate.request) != certificate:
        raise ValueError("invalid certificate")
    return data
