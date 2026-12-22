# Portable certificates across extreme binary64 exponents

[Earlier audit](joint-audit.md) · [Results by seed and family](rescaling.csv) · [Wire format](FORMAT.md) · [Proof inventory](../../../correct-rounding/proof-status.md)

The [native retry](../native/wide64.md) found the correct coefficient
words on 80 extreme inputs. Each sample has the form $2^{-k},a,2^k$
with $1\le a<2$ and $200\le k\le1000$. The portable verifier still
needed evidence about those original words. Sending it the native
solver's normalized observations could silently erase the smallest one.

We use two different changes of units. Neither asks Lean to trust the
native solver's error analysis. Both leave the public rounding cuts alone.

## Positive families

Weibull, fixed-threshold Fréchet and log-logistic need enclosures of
logarithms. A log can have magnitude several hundred even though the
exponential arguments in the final score comparison are small.
Increasing the Taylor reduction factor for the whole certificate would
also increase the size of the rational powers used on every probe.

Instead [RationalExp.reduced_correct](../../../lean/UnivariateML/Generic/RationalExp.lean)
checks a proposed interval $[l,u]$ for $\log x$ with $x$ an exact
positive rational. This includes reciprocal excesses and midpoint cuts.
Choose an integer $e$ and compute $r=x/2^e$ exactly. The difference of
the integer base-two logarithms of the numerator and denominator puts
$r$ between $1/2$ and $2$. Soundness holds for any integer choice.

1. Verify a fixed 52-place enclosure of $\log 2$ by rational exponential
   bounds. The constant is checked by the verifier.
2. Multiply both endpoints by $e$ and take their minimum $L$ and maximum
   $U$. This covers negative exponents too.
3. Verify $l-L\le\log r\le u-U$ by the existing inverse exponential test.
   Adding back $e\log 2$ gives $l\le\log x\le u$.

The third step deliberately **narrows** the residual interval. The lower
endpoint must survive adding the smallest offset and the upper endpoint
must survive adding the largest. Outward subtraction would prove a weaker
claim. The verifier uses this reduction only for log boxes outside
$[-16,16]$ in the two wide settings.

## Real-line families

For Gumbel and logistic, a location can be enormous while the reciprocal
spread is smaller than a single step on the witness grid. The new
`scaled` token expresses the witness in units of the power of two $s$
at the start of the proposed spread's binade. Lean reconstructs $s$
from the proposed positive normal word. No extra exponent is transmitted.

The [typed checkers](../../../lean/UnivariateML/Family/ScaledCheck.lean)
multiply the Gumbel shift and negative location cuts or the logistic
center by $s$. They divide the shape probes or precision interval by
$s$. For example, $k'(x/s-c')=(k'/s)(x-sc')$, so the dimensionless
face exponentials need no change. Lean then reruns the original checks
on the exact original sample, including the original rounding cuts.
An incorrect choice of units still has to pass those checks.

The theorems `gumbel_correct` and `logistic_correct` conclude nearest-even
rounding of both words at one unique global maximum on acceptance.
As before, they cover the typed checkers. The wire decoder, C++ execution
and completeness of the witness search remain outside the proofs.

## What the trials exposed

The first pass recovered 76 of 80. Small fitted shapes made two Weibull
scale comparisons and two log-logistic center comparisons inconclusive.
For small shape on the wide grid, the producer starts its scalar probes
100 grid steps from the estimated root instead of 10,000, retaining
the retries for inconclusive signs. In the wide log-logistic rectangle
it tightens the relative radius from $10^{-21}$ to $10^{-23}$ below
shape 0.01. This matters because the proposed center radius grows as
the reciprocal of shape.

Rescaling every tiny spread also caused a regression on adjacent inputs
near one. In units of the spread the location became too large for the
Gumbel proposal. We now rescale a tiny spread only when the location
is also small. The earlier 1,520 accepted records stayed byte-identical.

The [focused check](check_rescaling.py) recovered all 80 extreme pairs,
16 per family. It also accepted the sample $(1,2,4)$ multiplied by
$2^{-800}$ and $2^{800}$ in every family. All 180 coefficient words
matched independent Arb solves. Lean rejected 15 altered records,
including false coefficient words, omitted scaling and displaced log
boxes. The [paired audit](rescaling.csv) checked 1,597 distinct request and
certificate pairs. Lean accepted all 960 ordinary and 640 stress requests.
Every one of the 3,200 coefficient words matched Arb. Counts include
repeats and provide no
general guarantee of termination or acceptance.

## Reproduce

Use the [current build and Lean environment](README.md#reproduce),
Python 3.11 or later and python-flint 0.9.0. Run from the repository root.
The paired check uses the producer immediately before rescaling as its
baseline and the current verifier for both versions.

```sh
dir=dev/validation/rounding/certificates
nice -n 10 python3 "$dir/check_rescaling.py" /tmp/u-produce
out=$(mktemp -d)
git archive 8ab3443f2 dev/validation/rounding univariateML-cpp/include | tar -x -C "$out"
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -I"$out/univariateML-cpp/include" \
  -isystem /workspace/.univariateML-env/library/BH/include \
  "$out/$dir/produce.cpp" -o "$out/before"
nice -n 10 python3 "$dir/check_joint_audit.py" "$out/before" /tmp/u-produce \
  "$out/results.csv" --jobs 4
diff -u "$dir/rescaling.csv" "$out/results.csv"
```
