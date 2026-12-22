# U1 certification campaign

[Setup](README.md#reproduce) · [Format](FORMAT.md) · [Benchmark issue #97](https://github.com/JonasMoss/univariateML/issues/97)

**Lean accepted 1,831 of 1,856 ordinary requests (98.65%).** It accepted
all 896 ordinary exact outcomes and 935 of 960 ordinary profile fits.
Across all three strata, Lean accepted 4,161 of 4,175 proposals. The
producer deferred on 1,393 requests. Deferrals include intentionally
invalid samples and cases without finite estimates.

| Stratum | Requests | Accepted with words | Accepted other outcome | Rejected proposal | Deferred |
|---|---:|---:|---:|---:|---:|
| Ordinary | 1,856 | 1,831 | 0 | 6 | 19 |
| Stress | 1,856 | 1,252 | 64 | 8 | 532 |
| Boundary | 1,856 | 294 | 720 | 0 | 842 |
| Total | 5,568 | 3,377 | 784 | 14 | 1,393 |

The exact path verified 2,688 of 2,688 outcomes, including 64 overflows
on stress samples. Of the profile deferrals, 654 were native invalid
statuses, 188 unbounded, 235 unresolved and 316 failures to construct
the witness after the native fit. All 842 invalid and unbounded statuses
occurred in the boundary stratum. The stress stratum accounted for all
235 unresolved decisions and 297 witness construction failures.

## What to investigate next

* **Center the exponential arguments.** All 19 ordinary producer deferrals
  occurred after a native fit, eight Weibull, nine Fréchet and two Gumbel.
  At the Arb-rounded words, the largest absolute observation predictor
  per request ranged from 6.29 to 31.43, outside the current [−6, 6]
  witness range. Subtracting the midrange reduces the largest magnitude
  to at most 2.73 in these samples. [This diagnostic](campaign_compare.py)
  uses 90-digit decimal arithmetic on shape times log observation,
  negative shape times log excess or negative observation over scale.
  It suggests testing a common shift in the weights and transformed cuts.
  A new checker would have to justify the shift and the cut comparisons.
* **Retry ordinary rectangles with a different width.** Three logistic
  and three log-logistic proposals failed both location face signs.
  [A follow-up](campaign_faces.py) widened the center interval by 5%
  of its original width on each side, with integer truncation, then
  recomputed the four exponential arrays at 100 decimal digits.
  Lean accepted all six revised witnesses with identical coefficient
  words. The width was chosen after inspecting these failures. This
  exploratory result is excluded from the baseline counts and needs
  validation on fresh samples.
* **Test finer log boxes for tightly clustered observations.** All eight
  stress rejections were log-logistic samples spaced 2⁻³² apart. Seven
  failed all four face signs. The remaining symmetric case failed both
  precision face signs. Large shapes amplify error in the input logs.

## Design

The run uses seed 2901 and 64 requests in each of three strata for each
of the 29 configurations. Each configuration has the same weight.
The rates describe these 5,568 constructed requests. They do not predict
acceptance on a fitted distribution or on package workloads.

* **Ordinary** uses moderate inputs and valid holds. A valid fit can
  still be hard to enclose in the available arithmetic.
* **Stress** targets rounding, transformations and scale. These cases
  include adjacent words, signed cancellation, extreme counts, near
  collapse and fixed thresholds where subtracting in double loses bits.
* **Boundary** includes invalid data and holds, unbounded likelihoods,
  support endpoints, and some valid constant samples. A singleton can
  have a unique conditional fit when a parameter is held.

The [exact](campaign_exact.py), [joint](campaign_joint.py) and
[held](campaign_held.py) generators use separate seeded streams per
configuration and stratum. Most samples have two to six observations.
Some have one, 16 or 64. Repeated edge cases contribute once per request.
The [results](campaign.csv) include distinct request counts per row.

## What counts as a pass

[The runner](campaign.py) supplies the original request independently,
checks canonical encoding, and requires exactly one verdict per proposal.
It aborts on process failures, malformed records or missing verdicts.
Every input contributes to exactly one of these columns.

| Column | Meaning |
|---|---|
| accepted | Lean accepted the proposed record. The subset accepted_ok has coefficient words. Inspect the domain flag before using them. |
| rejected | Lean declined a proposed record. The record remains in the local JSONL for diagnosis. Failure of the witness alone cannot establish a wrong coefficient. |
| invalid, unbounded | Native profile status with no U1 certificate. Lean has not certified the status. Exact fits can certify such outcomes and then count under accepted. |
| unresolved | The native calculation exhausted its supported range or decision procedure. |
| witness | The native result was available but the portable witness builder declined it. |
| other | Other deferrals, including unexpected native statuses. |

The last four rows break down producer deferrals. The optional
`--diagnostics` argument emits one label per request on stderr.
The verifier receives only the original request and the unmodified stdout
record. Diagnostics have no role in the proof.

## Precision measurements

Arb certified all 1,920 non-boundary profile fits. All 1,838 coefficient
words across 1,369 proposals matched, including the 14 rejected records.
Arb also supplied words for all 551 non-boundary deferrals. Of the 1,920
controls, 1,912 passed at 96 bits and eight stressed logistic locations
used 192 bits. Arb results were recorded separately and never substituted
for Lean verdicts.

For 152 accepted interval records, widening to 16, 20 and 24 decimal
places retained 17, 41 and 47 acceptances respectively. These 456 trials
are separate from the main replay.

The [Arb control](campaign_arb.py) independently solves all ordinary and
stress profile requests without passing in the C++ candidate. It shares
the models and mathematical reductions. For both joint words or the
single free word the comparison uses exact binary64 bits. The precision
is the successful Arb stage for a joint fit or the maximum stage used by
the held score tests. Exact shortcuts can be included at the initial
96-bit stage. These are sufficient settings on this run. They do not
determine a minimum, a worst-case bound or a Lean proof of the Arb answer.

Separately, the [box experiment](campaign_precision.py) takes the first
four accepted interval records per configuration and stratum where
available. It excludes exact fits and reflection. Each trial starts from
the original record and rounds non-point endpoints outward to 16, 20 or
24 decimal places. It leaves probe locations, exact points, output words
and pairings fixed. The ordinary U1 grid has 26 decimal places and the
two rectangle coordinates have 60. A wider log interval can require a
wider exponential enclosure than the one transmitted. A failed trial can
therefore reflect lost consistency as well as insufficient score separation.
The pass columns in the CSV count accepted trials out of probed records.

## Timings

Wall seconds per batch on the cloud machine with four shared CPU cores.
The four batches ran concurrently, overlapping the Arb control. Columns
include process startup, Lean imports where applicable and pipe traffic.
The precision column includes a separate Lean invocation. These times
measure whole batches under contention and should not be added together.

| Batch | Requests | Proposals | C++ production | Lean replay | Precision replay |
|---|---:|---:|---:|---:|---:|
| Exact | 2,688 | 2,688 | 0.25 | 253.96 | — |
| Held profiles | 1,920 | 1,018 | 7.56 | 213.55 | 27.54 |
| Joint Weibull, Fréchet, Gumbel | 576 | 247 | 28.88 | 98.25 | 25.29 |
| Joint logistic and log-logistic | 384 | 222 | 4.13 | 225.27 | 14.26 |

The Arb control took 86.45 seconds including a second C++ production run.

## Reproduce

These baseline measurements used the producer at commit `0506a2852`.
The [paired trial](improvements.md#reproduce) shows how to build that
executable separately. Use it for all the baseline producer invocations
below. The current producer can yield different witnesses and totals.

Use the [producer build and Lean setup](README.md#reproduce) from the
repository root. The original run used Python 3.12.14, GCC 14.2.0,
Lean 4.36.0 and python-flint 0.9.0. Only the independent control needs
python-flint. Each worker launches its own Lean process. Reduce `--jobs`
on machines with less memory.

```sh
export LEAN_NUM_THREADS=1 OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
dir=dev/validation/rounding/certificates
out=$(mktemp -d)
python3 -m unittest discover -s "$dir"
nice -n 10 python3 "$dir/campaign.py" /tmp/u-produce "$out" --jobs 4
nice -n 10 python3 "$dir/campaign_arb.py" /tmp/u-produce "$out/arb.jsonl"
python3 "$dir/campaign_compare.py" "$out" "$out/arb.jsonl" "$out/control.csv"
python3 "$dir/campaign_faces.py" "$out/rectangle.jsonl"
diff -u "$dir/campaign.csv" "$out/summary.csv"
diff -u "$dir/control.csv" "$out/control.csv"
```

The default values are `--count 64 --seed 2901` in both drivers and
`--probes 4` in the first. A different run can change the selected records.
Use a fresh directory and check the exit status of each command. The local
JSONL files preserve every request and any rejected baseline certificate.
To replay a rejection, send the request and certificate strings as two
LF-terminated lines to [Verify.lean](Verify.lean). The Arb pass re-runs
the producer without diagnostics. [Comparison](campaign_compare.py) checks
the input multiset by family, stratum and full request before reporting
[control totals](control.csv). It fails on disagreement with an Arb word.
