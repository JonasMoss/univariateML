# U1 portable fit certificates

U1 covers joint normal and joint Weibull fits. Each certificate is plain ASCII
data. A verifier needs the **original request supplied independently**. After
acceptance, use the outcome, words and domain flag from the verified record.
Acceptance says nothing about a result carried separately.

## Framing

One line ends with a mandatory LF, including the last line. Allow at most
65,536 bytes before LF. Use exactly one ASCII space between fields, with
no surrounding whitespace. Literals are case sensitive. All integers are
decimal, with no leading zeros except for `0` itself. Only negative box
endpoints take a minus sign. Reject `-0`, plus signs and extra fields.

A request is `U1 family n x[0] ... x[n-1]`. The family is `normal` or
`weibull`, and `1 ≤ n ≤ 64`. Each observation is a word, the unsigned
integer in [0, 2⁶⁴ − 1] representing the IEEE binary64 bits with sign in bit
63. Preserve order, signed zeros and all nonfinite encodings. Never convert
the word through a decimal floating-point value.

The producer reads one request per line. It echoes the entire request
byte for byte up to LF, appends one space and a payload, then writes LF.
Malformed requests produce the single line `error`. A valid request can
receive `defer` as its payload when no certificate is available.

The verifier reads alternating request and certificate lines. It checks
the exact echo and the mathematical claim. It writes one `accept` or
`reject` line per pair. Malformed or incomplete pairs, `error` and `defer`
always lead to rejection. An empty stream produces no output. Check process
exit and exact answer count before using any results.

For example, this verifier input claims an unbounded normal likelihood
for two observations equal to 1.

```text
U1 normal 2 4607182418800017408 4607182418800017408
U1 normal 2 4607182418800017408 4607182418800017408 unbounded
```

## Payloads

An `ok` claim gives two correctly rounded binary64 words (nearest, ties to
even) followed by a flag stating whether the rounded pair lies in the
parameter domain.

* Normal uses `ok meanWord sdWord flag`, with flag `0` or `1`. A positive
  exact standard deviation can round to zero. The other verifiable normal
  payloads are the single tokens `invalid`, `unbounded` and `overflow`.
  Replay recomputes the fit directly from the observations.
* Weibull uses `ok shapeWord scaleWord 1 z[0] ... z[n-1] a b`. Both output
  words must encode strictly positive finite values. The remaining fields
  give rational witnesses for the checker with fixed `m = 6` and `d = 34`.

Each `z[i]` is a box for log(xᵢ). A box expands to two integers `lo hi`
with `lo ≤ hi` and absolute values below 10⁴⁰. Divide both by 10²⁶ to
obtain the closed interval. Each probe `a` and `b` expands in place to

```text
k weight[0] ... weight[n-1] cutLog cutPower
```

The shape probe is κ = k / 10²⁶ with integer 0 < k < 10⁴⁰. Each weight
is a box for xᵢ^κ. Probe `a` uses the lower rounding cut of the scale word
and `b` uses the upper cut. For that cut c, `cutLog` and `cutPower` are
boxes for log(c) and c^κ. Brackets and field names in the grammar are
notation only.

## Reference codec

[wire.py](wire.py) checks syntax and request identity. It can decode
`defer` for reporting. Decoding alone never verifies a claim. The byte
codec and the verifier's input handling are outside the mathematical
proofs. Run the standalone codec tests from the repository root with

```sh
python3 dev/validation/rounding/certificates/test_wire.py
```
