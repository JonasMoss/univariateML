# U1 portable fit certificates

U1 covers 14 fixed-width fits, eight rational searches, five joint profile
fits, joint Cauchy, Huber and Gompertz, five held-shape rectangles and ten profile fits
with a single free parameter. Each certificate is plain ASCII data.
A verifier needs the **original request supplied independently**. After
acceptance, use the outcome, words and domain flag from the verified record.
Acceptance says nothing about a result carried separately.

## Framing

One line ends with a mandatory LF, including the last line. Allow at most
65,536 bytes before LF. Use exactly one ASCII space between fields, with
no surrounding whitespace. Literals are case sensitive. All integers are
decimal, with no leading zeros except for `0` itself. Negative box
endpoints, probe shifts, binary exponents and Cauchy disk locations take a minus sign. Reject `-0`, plus
signs and extra fields.

A request is `U1 family n x[0] ... x[n-1]`, with `1 ≤ n ≤ 64`. Append
the fixed words after the sample in the order shown. For single-free
Fréchet fits, the threshold always follows the held shape or scale,
including when the threshold is zero. For Student fits with two holds,
the degrees of freedom follow the center or threshold. For F-Pareto,
the minimum follows the two held shapes. The Python codec stores the
holds in wire order as `Request.fixed`, `Request.threshold` and `Request.third`.
The second slot can represent a threshold, degrees of freedom or shape3.
Each word is an unsigned integer in [0, 2⁶⁴ − 1]. Unless marked int64 it
represents IEEE binary64 bits with the sign in bit 63. Preserve order,
signed zeros and all nonfinite encodings. Never convert a word through a
decimal floating-point value. For int64 fields, subtract 2⁶⁴ from words
at least 2⁶³ to recover the signed integer.

| Family token | Observations | Fixed words in order | Returned words in order |
|---|---|---|---|
| `normal` | binary64 | — | mean, sd |
| `normal_mean` | binary64 | sd | mean |
| `normal_sd` | binary64 | mean | sd |
| `halfnormal` | binary64 | — | center, spread |
| `halfnormal_center` | binary64 | spread | center |
| `halfnormal_spread` | binary64 | center | spread |
| `laplace` | binary64 | location | scale |
| `exponential` | binary64 | — | rate |
| `rayleigh` | binary64 | — | scale |
| `poisson` | int64 | — | mean |
| `geometric` | int64 | — | probability |
| `binomial` | int64 | size (int64) | probability |
| `negbinomial` | int64 | size (binary64) | probability |
| `discrete_laplace` | int64 | location (int64) | scale |
| `cauchy_scale` | binary64 | location | scale |
| `hcauchy_scale` | binary64 | threshold | scale |
| `hcauchy` | binary64 | — | threshold, scale |
| `lst_scale` | binary64 | location, df | scale |
| `std_sd` | binary64 | mean, df | sd |
| `ht_scale` | binary64 | threshold, df | scale |
| `ht` | binary64 | df | threshold, scale |
| `fatigue` | binary64 | threshold | shape, scale |
| `weibull` | binary64 | — | shape, scale |
| `frechet` | binary64 | threshold | shape, scale |
| `gumbel` | binary64 | — | location, scale |
| `logistic` | binary64 | — | location, scale |
| `loglogistic` | binary64 | — | shape, scale |
| `cauchy` | binary64 | — | location, scale |
| `huber` | binary64 | cutoff | location, scale |
| `gompertz` | binary64 | — | initial hazard, growth |
| `gb2` | binary64 | shape1, shape3 | shape2, scale |
| `fpareto` | binary64 | shape1, shape3, minimum | shape2, scale |
| `burr` | binary64 | shape1 | shape2, scale |
| `pareto4` | binary64 | shape1, minimum | shape2, scale |
| `invburr` | binary64 | shape1 | shape2, scale |
| `weibull_scale` | binary64 | shape | scale |
| `weibull_shape` | binary64 | scale | shape |
| `gumbel_location` | binary64 | scale | location |
| `gumbel_scale` | binary64 | location | scale |
| `frechet_scale` | binary64 | shape, threshold | scale |
| `frechet_shape` | binary64 | scale, threshold | shape |
| `logistic_location` | binary64 | scale | location |
| `logistic_scale` | binary64 | location | scale |
| `loglogistic_scale` | binary64 | shape | scale |
| `loglogistic_shape` | binary64 | scale | shape |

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

The prefix `ok` introduces one or two correctly rounded binary64 words
(nearest, ties to even) in the table order, followed by a domain flag.
Brackets and field names in the grammar are notation only.

### Exact outcomes

The first 22 rows use `ok first flag` or `ok first second flag`.
A flag of `1` means the rounded parameters lie in the domain. A flag of
`0` records a domain failure, for example a positive sd rounding to zero.
Lean recomputes each outcome from the request. The codec also allows
these single-token alternatives, subject to that same recomputation.

| Token | Families |
|---|---|
| `invalid` | All exact fits |
| `unbounded`, `overflow` | `normal`, `halfnormal`, `normal_sd`, `halfnormal_spread`, `laplace`, `exponential`, all eight rational searches |
| `multiple` | `rayleigh`, `binomial`, `negbinomial` |
| `unattained` | `discrete_laplace`, the seven Student and Cauchy scale searches |

The [rational searches](../native/rational64.md) use the exact binary64
holds. Cauchy fixes df at 1. A free half-law threshold returns the sample
minimum with either zero encoded as positive zero. The original request
still preserves all zero signs. An overflow in either output applies to the
whole pair. The native work limit can produce `defer` even for a legal
request.

### Fixed-cutoff Huber

```text
ok location scale flag core tag[n]
```

The cutoff must be positive and finite. Tags in original input order
denote core (0), left tail (1) and right tail (2). Knots can have more
than one valid label. Lean recomputes the scale equation, checks the
pieces and uniqueness, and rounds both affine expressions. The location
is signed, the scale nonnegative. The flag is 1 exactly when the scale
word is positive. Constant samples give `unbounded`. A nontrivial
maximizing location interval gives `multiple` without coefficient words.

### Joint Gompertz

```text
ok hazard growth flag growth m k
```

The second `growth` is literal. The two words must be nonnegative
and finite. The flag is 1 exactly when both are positive. The integers
satisfy 2¹⁰⁷ ≤ m < 2¹⁰⁸ and −1280 ≤ k ≤ 1024. The growth bracket is
[(m−1) 2ᵏ, (m+2) 2ᵏ]. Lean recomputes the sample maximum and uses
it to scale the exponential bounds at both endpoints. A finite sample
with a negative observation gives `invalid`. A nonnegative constant
sample gives `unbounded`. For nonnegative varying data, n Σx² ≥ 2(Σx)²
gives `unattained` at the exponential boundary.

### Joint Cauchy

For finite data, Lean counts exact numerical equalities in the original
sample, treating both zero encodings alike. The following single-token
outcomes have no output words.

| Token | Condition | Conclusion |
|---|---|---|
| `unbounded` | One atom has more than half the observations | Log likelihood tends to infinity as scale collapses there |
| `multiple` | Two distinct atoms each have half | Several joint maximizers exist |
| `unattained` | One atom has half and at least two other distinct values occur | The supremum is finite and no maximizer exists |

Otherwise a proposed fit uses the disk format.

```text
ok location scale 1 disk m s r U V
ok location scale 1 disk2 e m s r U V
```

In `disk2`, e is a canonical signed integer from −1074 through 1023.
After decoding the decimal grid below, multiply only m and s by 2ᵉ.
The radius and both moment bounds are dimensionless. Lean applies
the original disk test to the restored center and original sample.

Both output words must be finite and scale must be strictly positive.
The last five fields are integers of absolute value below 10⁸⁰. Divide
them by 10⁵⁰ to obtain the disk center (m,s) with s positive, radius r
strictly between 0 and 1, and nonnegative upper bounds U and V on the
first and second moment lengths. The [disk test](../../../research/evaluations/2026-12-21-rounding-frontier/cauchy.md)
requires strictly less than half the sample at each distinct value.
Lean checks that the entire location enclosure lies in the rounding cell.
Alternatively, it checks reflection of the original data about their
exact rational mean and tests that singleton against the location cell.
This includes exact ties. Both routes require the scale enclosure.

### Held-shape scalar pair

For exactly two observations with exact excesses 1/2 then 2, any of the
five asymmetric models can instead use

```text
ok shape2 scale 1 asympair e H t scaleBox
```

The two words must be positive and finite. The signed exponent e is in
[−1074,1023]. Each box consists of two ordered integer endpoints. For H
the absolute integer bound is 10⁵²⁰ exclusive and the divisor is 10²⁰⁰.
For t and scaleBox the bound is 10⁴⁵ exclusive and the divisor is 10⁴⁰.
H encloses shape2 times log 2. The t box encloses the standardized
argument at the smaller observation when A < B, at the larger when A > B,
and contains zero when A = B. The latter case uses exact log scale zero.
The scaleBox encloses the scale divided by 2ᵉ. Lean restores its entire
interval before checking the scale word. See the
[scalar test](stress_shapes.md#scalar-fallback-for-the-other-69-finite-pairs).

### General pair and power overflow

For two distinct positive excesses in either order, the same models also accept

```text
ok shape2 scale 1 asymgeneral e H t scaleBox zLo zHi
ok shape2 scale 1 asymtie H t zLo zHi
ok shape2 scale 1 asymscaled H
```

In `asymgeneral` the fields through scaleBox have the same bounds and divisors as
`asympair`. The last two boxes enclose the logs of the smaller and larger
exact excesses, respectively. Their absolute integer bound is 10⁸⁰
exclusive and the divisor is 10⁶⁰. The log boxes must be separated.
H now encloses shape2 times half the log range. Equal shapes use the
midpoint of the two logs for log scale. Otherwise the choice of t uses
the same smaller or larger observation as before.

The `asymtie` mode uses the same H, t and sorted log boxes. Equal
shapes are required. Lean verifies the usual power enclosure and checks
that the exact product of the excesses equals the square of a positive
rounding cut owned by the proposed scale word. It needs neither a binary
exponent nor a scale enclosure. See the [tie argument](../../../research/transcendence/asymmetric-rounding.md).

For `asymscaled`, H has the same format
and meaning as in `asymgeneral`. From the two exact excesses L < R,
the checker forms d = (R − L)/L. It bounds the log range between
d/(1+d) and d, checks the power cell using twice H divided by this
interval and uses the resulting lower power bound K. For equal shapes
it compares L R with the squared scale cuts, including even ownership
at equality. Otherwise it requires K > 0, e = max(A/B, B/A)/K < 1 and
the whole interval [L(1−e), R/(1−e)] in the proposed scale cell.
No individual log boxes are transmitted.

For two distinct positive excesses the boundary forms use the same H,
t and sorted log boxes as `asymgeneral`.

```text
scalezero shape2 asymboundary H t zLo zHi
scaleoverflow shape2 asymboundary H t zLo zHi
```

Both verify a unique maximum and a correctly rounded positive finite
shape2 word. The first certifies that the exact positive scale rounds
to +0, including the tie at 2⁻¹⁰⁷⁵. The second certifies a scale above
the last finite rounding cut using the sufficient bound scale ≥ 2¹⁰²⁴.
Neither requires an exponential witness or a separate scale word.

The single token `poweroverflow` certifies a unique maximum with shape2
strictly above the last finite binary64 rounding cut. No scale word is
claimed. For any permitted sample size Lean checks finite data, at least
two distinct observations, exact excesses in [2⁻¹⁰⁷⁴, 2¹⁰²⁵] and
positive m = min(A,B). For K = 2¹⁰²⁴ and smallest and largest excesses
L and U, any of these exact rational checks suffices.

- 4096 m K ≤ 1.
- U ≤ 64 L and 6 m K ≤ 1.
- m (U − L) K ≤ L.
- For some observed excess p, the sum over excesses x of
  |x/p − p/x| / 2 times A for x ≥ p or B for x < p is at most n/K.
  Lean searches the observations, so the wire needs no pivot index.

The producer checks domain violations and constant
samples before this outcome. See the [proof](../../../lean/UnivariateML/Family/AsymmetricPairOverflow.lean).

### Repeated excess levels

For the same five models with 3 to 64 observations, use

```text
ok shape2 scale 1 asymlevels x y e H t scaleBox zLo zHi
scalezero shape2 levelsboundary x y H t zLo zHi
scaleoverflow shape2 levelsboundary x y H t zLo zHi
```

The two new fields x and y are original observation words ordered by
increasing value. Each must occur in the request. Every observation must
have one of these two values. The checker counts the values itself,
including equal values with different zero signs. Subtract the threshold
before taking logs. The fields from e or H onward use the same grids as
the general pair. The inverse score t uses the weighted shapes given in
the [derivation](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#two-levels-with-multiplicities).
No counts are trusted from the producer.

### Profile probes for general samples

The five held-shape models also accept the following forms.

```text
ok shape2 scale 1 asymprofile e z[n] c k bottom top bl[n] br[n] tl[n] tr[n] scaleBox
scalezero shape2 profileboundary z[n] c k bottom top bl[n] br[n] tl[n] tr[n]
scaleoverflow shape2 profileboundary z[n] c k bottom top bl[n] br[n] tl[n] tr[n]
```

Use the same log excess and output conventions as `asym2fine` below.
All boxes use divisor 10⁴⁸. The four exponential arrays have exclusive
absolute bound 10⁷⁶ to cover exp(64). All other boxes use 10⁷⁰.
The two local log-scale intervals bottom and top correspond to the
lower and upper endpoints of k. For each, supply the exponentials of
the standardized residuals at its left and right endpoints, in input
order. Each array uses 48 terms with reduction 16 when all its boxes
lie in [10⁻⁶,10⁶] and 64 otherwise. The checker tests the two location
signs at each power, brackets the profile root, and verifies the global
log-scale enclosure c by comparison with bottom. The boundary forms
check the same limits as `asymboundary`. See the
[proof](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#profiling-out-location-for-general-samples).

### Pivoted profiles and large equal shapes

These modes use the same holds and output words as `asymprofile`.

```text
ok shape2 scale 1 asymtail e pivot z[n] c k bottom top bl[n] br[n] tl[n] tr[n] scaleBox
ok shape2 scale 1 asymreflect pivot z[n] mirror[n] c k bottom top bl[n] br[n] tl[n] tr[n]
ok shape2 scale 1 asympivot pivot z[n] c k bottom top bl[n] br[n] tl[n] tr[n]
scalezero shape2 tailboundary pivot z[n] c k bottom top bl[n] br[n] tl[n] tr[n]
scaleoverflow shape2 tailboundary pivot z[n] c k bottom top bl[n] br[n] tl[n] tr[n]
ok shape2 scale 1 asymbalanced e z[n] c k scaleBox
```

The binary exponent e ranges from −1074 to 1023.

| Field | Exclusive absolute integer bound | Divisor |
|---|---:|---:|
| z and balanced c | 10⁸⁰ | 10⁶⁰ |
| Balanced k | 10²⁴⁰ | 10²⁰⁰ |
| Tail c | 10⁷⁰ | 10⁴⁸ |
| Tail k | 10³⁷⁰ | 10⁴⁸ |
| bottom and top | 10³⁸⁰ | 10³⁵⁰ |
| scaleBox and reduced exponentials | 10⁴⁵ | 10⁴⁰ |

In the tail modes pivot is a zero-based sample index. The boxes z
enclose absolute log excesses. Subtract the pivot log from each, using
exact zero at every observation equal to the pivot. The boxes c,
bottom and top are offsets from that same log. Add the pivot log
back to c for the scale check except in `asympivot` and `asymreflect`.

In `asymreflect` the shapes must agree. Each mirror entry is a zero-based
index in the original sample. Lean verifies mirror[mirror[i]] = i and
checks that every paired excess product equals the square of the same
positive scale cut owned by the proposed word. Fixed points are allowed.
The usual tail probes still certify power.

In `asympivot` the verifier computes the pivot excess M exactly from
the observation and threshold words. It checks 2nA < B, where A and B
are the upper and lower shapes. The [location score](../../../lean/UnivariateML/Family/AsymmetricMidpoint.lean)
then forces scale < M. The lower bound M(1 + c.lo) follows from
exp(t) ≥ 1 + t. Require this lower bound strictly above the lower
rounding cut and M at or below the upper cut. No binary exponent or
scale box is transmitted. For 2nB < A the reflected proof gives
M < scale. Require the lower cut at or below M, c.hi < 1, and M strictly
below the upper cut times (1 − c.hi). This uses exp(−t) ≥ 1 − t.
The power and location checks are unchanged.

Each entry in the four arrays is a signed shift j and one box.
For −4096 ≤ j ≤ 4096 verify the reduced exponential at t − j log 2
using reduction 2 and 48 terms, then restore the factor 2ʲ. Shift
4097 requires the zero box and t ≥ 2048 log 2. Shift −4097 requires
the zero box and t ≤ −2048 log 2. In those cases bound the response
between its value at the cutoff and its limit. Use 2304 in place of
2048 when the argument box proves the stronger cutoff. Array order
follows `asymprofile`. For equal shapes reflected pairs can also prove
location signs. At any exact quantile split the checker can apply the
[median gap inequality](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#small-unequal-shapes-and-the-median-gap).

In `asymbalanced` c is absolute. Lean computes all four face arrays
from the rectangle with exact rational exponential bounds (reduction
1, order 6). The `asymbalanced` and `asymtail` modes use reduction 2 and order 48 for the
scale mantissa and restore its binary exponent before checking the word.

### Shifted rectangles with a finite scale or boundary

```text
ok shape2 scale 1 asymshift e z[n] y k d scaleBox
scalezero shape2 hugeboundary z[n] y k d
scaleoverflow shape2 hugeboundary z[n] y k d
```

Use the same holds and finite power word as in `tailboundary`.
The log excesses z, shifted location y and log ratio d use the
balanced location grid above. The power k uses the balanced power
grid. Check d against log(B/A). On each rectangle face multiply
the order-ten exponential enclosure for k(z − y) by the rational
B/A. Check the location and spread signs and the power rounding cell.
Use y − d/k for the scale limit or the finite scale check. In
`asymshift`, e and scaleBox use the same grids, binary restoration
and rounding check as `asymbalanced`. See the
[shifted score proof](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#two-enormous-unequal-shapes).

### Held-shape asymmetric rectangles

For GB2, F-Pareto, Burr, Pareto IV and inverse Burr use

```text
ok shape2 scale 1 mode z[n] c k left[n] right[n] bottom[n] top[n] scaleBox
```

Both returned words must be positive and finite. Each field after
the mode (including its exponent when present) is a box or, where marked `[n]`, exactly n boxes in input order.
Each box contains integers `lo hi` with lo ≤ hi. Divide both endpoints
by the indicated divisor. The mode fixes all four settings for the record.

| Mode | Absolute integer bound (exclusive) | Divisor | Reduction factor | Series length |
|---|---:|---:|---:|---:|
| `asym` | 10⁵⁰ | 10³⁰ | 16 | 32 |
| `asymfine` | 10⁷⁰ | 10⁴⁸ | 64 | 48 |
| `asym2 e` | 10⁵⁰ | 10³⁰ | 16 | 32 |
| `asym2fine e` | 10⁷⁰ | 10⁴⁸ | 16 | 48 |

In `asym2` and `asym2fine`, e has the same limits as in `disk2`. For log excesses
outside [−16,16], Lean checks the log of a normalized mantissa and
adds a verified multiple of log 2. For the final scale only, Lean
uses reduction factor 2 with the same series length as in the table. It checks that `scaleBox`
encloses exp(c − e log 2) and that multiplying the entire box by 2ᵉ
places it within the public scale word's rounding cell.

Each z encloses the log excess over the minimum, which defaults to zero
for the three unshifted models. The boxes c and k enclose log scale and
shape2. For each observation the face boxes enclose exp(k(z − c)) over
the entire face. Fix c at its lower and upper endpoints for left and
right, then k at its lower and upper endpoints for bottom and top.
In the two unscaled modes `scaleBox` encloses exp(c). The [public model checker](../../../lean/UnivariateML/Family/AsymmetricLogisticPublic.lean)
uses the held shapes in the score and checks both output cells.
For equal transformed shapes, Lean can also establish both location
signs by pairing log boxes in opposite sorted order. The left and right
exponential enclosures are still required and checked. Lean may also
bisect the precision interval and bound each location score separately
on the two closed halves using the same exponential enclosures.
On the fixed-precision faces it can bisect the location interval to
depth six. Every part must pass the spread sign check.

For all five rectangles the single token `invalid` certifies a violation
of the strict fitting domain. Holds and data must be finite, shapes
positive and at least one observation at or below the minimum. This
makes no claim about an alternative likelihood defined at the endpoint.

Constant positive excesses give `unbounded` because the power can
diverge at scale equal to the common excess.

All eight standalone producers can return `defer` on unsupported data or inconclusive
bounds. This conveys no statistical outcome.

### Profile witnesses

The five joint profile fits require `ok first second 1` and a witness.
Both words must encode finite values, strictly positive except for a
location. For Weibull, Gumbel, Fréchet and log-logistic the witness can
begin with one optional token, `fine` or `wide`. The first three families
also accept `finewide` to combine the two. Gumbel and logistic also
accept `scaled` alone. This uses the default grids in normalized units.
Each setting selects the rational exponential checker's reduction factor
m and series length d, plus a grid for the entire witness except the two
rectangle coordinates. The coefficient words remain unchanged.

| Token | m | d | Grid denominator D | Exclusive absolute limit B |
|---|---:|---:|---:|---:|
| omitted | 6 | 34 | 10²⁶ | 10⁴⁰ |
| `fine` | 6 | 40 | 10⁴² | 10⁶² |
| `wide` | 16 | 34 | 10²⁶ | 10⁴⁰ |
| `finewide` | 16 | 44 | 10⁴² | 10⁶² |

Each box expands to two integers `lo hi` with `lo ≤ hi` and absolute
values below B. Divide both by D to obtain a closed interval.

For `wide` and `finewide`, a log box extending outside [−16,16] uses
[verified log reduction](../../../lean/UnivariateML/Generic/RationalExp.lean).
Lean extracts an integer exponent from the rational argument, checks a
bound on log 2, and checks the reduced log with m = 2 and the selected d.
The exponential arguments in power and face checks still use the table.

#### Scaled Gumbel and logistic coordinates

For `scaled`, the second word v must encode a positive normal spread.
Clear its 52 fraction bits and decode the resulting power of two s exactly.
The producer works in units of s. [Lean](../../../lean/UnivariateML/Family/ScaledCheck.lean)
restores the following fields after dividing the transmitted integers by
their usual grid denominators.

| Family | Multiply by s | Divide by s |
|---|---|---|
| Gumbel | Both cutLog endpoints and any shift | Each probe k |
| Logistic | Both center endpoints | Both precision endpoints |

Dimensionless exponential boxes stay unchanged. The checker then uses
the original observations and original output words. The token must
precede the first probe or pairing bit and cannot combine with any other
setting. There is no user-supplied exponent or normalized sample.

#### Weibull, Fréchet and Gumbel

Append `z[0] ... z[n-1] a b` for Weibull and Fréchet, or just `a b` for
Gumbel. Each `z[i]` encloses the transformed observation yᵢ. Each probe
`a` and `b` expands in place to

```text
[shift S] k weight[0] ... weight[n-1] cutLog cutPower
```

The optional literal `shift` and signed integer S specify s = S / D,
with 0 < |S| < B. Omit both fields for s = 0. The two probes can
choose different shifts. The probe value is κ = k / D with integer
0 < k < B.

Each weight encloses exp(κ(yᵢ − s)). For the cut value t specified below,
`cutLog` encloses t and `cutPower` encloses exp(κ(t − s)). The shift
multiplies every weight and the cut power by the same positive factor,
preserving the score sign and the cut comparison. The `z` and `cutLog`
boxes always refer to the original unshifted values.

L and U denote the exact lower and upper cuts of the **scale** word
for Weibull and Fréchet, and the **location** word for Gumbel.

| Family | yᵢ | t for a | t for b |
|---|---|---|---|
| Weibull | log(xᵢ) | log(L) | log(U) |
| Fréchet | log(1 / (xᵢ − threshold)) | log(1 / U) | log(1 / L) |
| Gumbel | −xᵢ (exact) | −U | −L |

#### Logistic and log-logistic

For log-logistic only, append `z[0] ... z[n-1] lower upper` enclosing
the logged observations and the logs of the lower and upper scale cuts.
Both families then append

```text
pair cBox kBox left[0] ... left[n-1] right[0] ... right[n-1] bottom[0] ... bottom[n-1] top[0] ... top[n-1]
```

Use denominator 10⁶⁰ and absolute numerators below 10⁸⁰ for `cBox` and
`kBox`. Their coordinates c and k are location and reciprocal scale for
logistic, log scale and shape for log-logistic. The remaining fields use
the selected box grid. Each face supplies one enclosure of exp(k(yᵢ − c))
per observation, where yᵢ is xᵢ or log(xᵢ) respectively. Fix c at its
lower and upper endpoints for left and right, then k at its lower and
upper endpoints for bottom and top.

Use `pair = 0` for the four score inequalities. With `pair = 1`, the
verifier checks symmetry under reversal of the sample. Paired values
must have a common sum for logistic or a common product for log-logistic.
The verifier derives the product exactly from the first and last values.
Symmetry replaces the left and right checks, but both arrays remain
present in the record.

#### Profile fits with one free parameter

The last ten family tokens name the free parameter. Use `ok word 1 cuts`
followed by the fields below. The result must be finite and, except for
location, strictly positive. Use the ordinary 10²⁶ box denominator and
the same `m = 6` and `d = 34` as for joint fits.

```text
[z[0] ... z[n-1] lower upper] eLower[0] ... eLower[n-1] eUpper[0] ... eUpper[n-1]
```

For Weibull, Fréchet and log-logistic the bracketed fields are required.
Each `z[i]` encloses the log observation yᵢ, using log(xᵢ − threshold)
for Fréchet. The `lower` and `upper` boxes enclose the log scale c at the
two rounding cuts. When shape is free they both enclose the log of the
fixed scale. Set k to the shape.

For Gumbel and logistic omit the bracketed fields. The verifier uses
exact yᵢ = xᵢ and location c. Set k to the reciprocal scale.

At the exact lower and upper cuts of the **free** parameter, keep the
other parameter fixed. The corresponding `eLower` and `eUpper` boxes
enclose exp(k(yᵢ − c)) for Weibull, logistic and log-logistic, or
exp(k(c − yᵢ)) for Fréchet and Gumbel.

Only `logistic_location` also permits `ok word 1 reflect` with no further
fields. The verifier checks that reversed pairs have a common sum, that
the fixed scale is positive and finite, and that half the sum rounds to
the claimed location, including nearest-even midpoint ties.

## Reference codec

[wire.py](wire.py) checks syntax and request identity. It can decode
`defer` for reporting. Decoding alone never verifies a claim. The byte
codec and the verifier's input handling are outside the mathematical
proofs. Run the standalone codec tests from the repository root with

```sh
python3 dev/validation/rounding/certificates/test_wire.py
```
