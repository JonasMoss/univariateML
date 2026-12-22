# Profile brackets for three or more levels

The [profile proof](../../../lean/UnivariateML/Family/AsymmetricProfile.lean)
checks two local location brackets and their spread signs. See the
[derivation](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#profiling-out-location-for-general-samples)
and [portable format](FORMAT.md#profile-probes-for-general-samples).
This is a validation producer. The installed fitters are unchanged.

## Reproduction

Use the [build instructions](README.md#reproduce) and install mpmath in
the Python environment. Run from this directory with the Lean path set.

```sh
nice -n 10 python3 stress_profile.py --jobs 3 /tmp/u-produce
```

The [generator](stress_profile.py) sends 106 requests with SHA-256
`322ccd486c7a8fba3f8b0d1e64640542a325b2b01ee1b6d63651ec24af2e10c0`.
Burr contributes 13 held shapes crossed with six designs. These include
three adjacent words at one, repeated observations and the three
levels 2⁻⁵⁰⁰, 1 and 2⁵⁰⁰. GB2, F-Pareto, inverse Burr and Pareto IV
repeat those designs in reverse order at held shape 16 and add a
64-observation sample each. The two shifted models use a negative
minimum. The reference uses the exact binary64 inputs, normalizes
the log excesses, and starts with nested bisections of the location
and spread scores. It refines both scores with 100-decimal-digit
arithmetic independently of the C++ proposals.

## Outcomes

| Requests | Finite positive pairs | Scale overflow | Scale rounding to +0 |
|---|---:|---:|---:|
| 78 Burr | 70 | 8 | 0 |
| 28 other | 24 | 3 | 1 |
| **106 total** | **94** | **11** | **1** |

Lean accepted all 106 certificates and rejected all 110 alterations.
All 106 power words and the corresponding scale words or boundary
outcomes matched the independent calculation. On the first 78 requests
the producer at `e51493f9c` returned 65 pairs and deferred 13 times.
The profile path kept all 65 pairs bit for bit and recovered five
finite pairs and eight overflows. To reproduce the baseline, compile
that revision's producer and pipe the first 78 lines from the generator
to it.

```sh
python3 -c 'from stress_profile import samples, encode_request
import sys
for q, *_ in list(samples())[:78]:
    sys.stdout.buffer.write(encode_request(q))' | /tmp/u-baseline
```

The test alters one record per family and outcome. It corrupts each
local location box, the global location and power boxes, a log excess,
the four arrays of exponentials, the power word and the scale word or
boundary direction. The two largest standardized residuals in the
previously deferred Burr samples with held shape 1/16 exceeded 50.
Their exponential boxes need more than 22 integer digits, so the
format allows 28 while retaining 48 fractional places.

This sweep tests a finite set. The construction can still defer when
Newton fails to find a candidate, a residual reaches the reduction
limit, or the location comparison or rounding cells are too narrow.
