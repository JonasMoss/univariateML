# Paired trial of joint fit certificates

[Baseline campaign](campaign.md) · [Wire format](FORMAT.md) · [Proof inventory](../../../correct-rounding/proof-status.md)

## First comparison

All previously accepted records remained accepted. No existing coefficient
word changed. The [ordinary results](ordinary.csv) and [stress results](stress.csv)
record the two seeds separately.

| Samples | Seed | Baseline accepted | Revised accepted | Revised deferred | Revised rejected |
|---|---:|---:|---:|---:|---:|
| Ordinary | 2901 | 295 | 320 | 0 | 0 |
| Ordinary | 7319 | 293 | 317 | 0 | 3 |
| Stress | 2901 | 160 | 189 | 98 | 33 |
| Stress | 7319 | 162 | 190 | 96 | 34 |

Each row has 320 requests. The revised records matched all 1,280 ordinary
and 892 stress coefficient words independently calculated by Arb.
Lean rejected six records with a single shift removed.
All eleven ordinary rectangle failures across both seeds were recovered.
Three previously deferred Weibull requests in the fresh ordinary set
produced a proposal but failed the score bounds. All three have two
nearby observations, with shapes from 66 to 2,670. The original probe
padding of 10⁻²² left at least one residual enclosure straddling zero.

Stress failures remain concentrated in closely spaced data. The original
eight log-logistic rejections per seed remained. Shifting made additional
proposals possible, including 25 and 26 records respectively that Lean
rejected. Never use a proposed word when replay fails.

## What changed

Both producers call the same native fitters. The changes affect how C++
justifies a pair of proposed words. The verifier still uses the original
observations and any Fréchet threshold.

### Centered exponentials

For Weibull, Gumbel and Fréchet, the [producer](produce.cpp) first tests
whether the probe exponentials fit the original interval [−6, 6].
If needed it uses the midrange of the observation and cut boxes as a
common shift on the 10⁻²⁶ grid. It also centers the exponentials during
bisection when the unshifted arguments would exceed the range.

At a probe κ, subtracting s from every transformed observation and cut
multiplies all weights and the cut power by exp(−κs). This factor is
strictly positive. [Lean proves](../../../lean/UnivariateML/Family/WeibullCheck.lean)
that both the score sign and the power mean comparison survive this
change. Each probe may choose its own shift. The original data and cut
logs are still checked, and the score residual uses their original
coordinates. For Gumbel the log coordinates are already available
directly as negatives of observations and location cuts.

The shift is an optional field. The new verifier accepts the original
unshifted syntax. An older verifier cannot read a shifted record.
The original log bounds on Weibull and Fréchet, precision budget, and
strict cut requirements still limit coverage.

### Adaptive logistic rectangles

For logistic and log-logistic fits, [the producer](rectangle.hpp)
computes the rational score signs from the actual proposed face boxes.
If they fail on an unpaired sample, it tries center widths of 110%, 105%,
115%, 95%, 90%, 120%, 85% and 125% of the original, in order, rounded
on the rectangle grid. Each attempt keeps the precision interval and
reported words fixed and recomputes all four faces. If no retry passes,
the original proposal remains available for independent verification.
Exact reflection takes its existing path. The Lean rectangle predicates
are unchanged.

## Method

[The paired driver](check_improvements.py) uses 64 requests per family
from each of the five joint profile configurations. It runs both C++
executables on each request. Seed 2901 was used to develop the changes.
Seed 7319 was selected before testing. No ordinary requests overlap across
seeds. One stress request occurs under both seeds. These are constructed
samples, so the rates describe these cases only.

Each distinct request and record pair is replayed once in the revised
Lean verifier. The driver checks that accepted results stay accepted and
that any two available proposals have identical words. It also checks
that removing a nonzero shift from a single probe breaks the selected
positive controls. A separate Arb calculation solves the fits without
being given either producer's words.

## Reproduce

Start at the repository root with the [current build](README.md#reproduce),
including LEAN_PATH, the revised producer at /tmp/u-produce and
python-flint 0.9.0 available. The following builds the baseline from the
archived sources without changing the working tree. Use fewer jobs if
memory is limited.

```sh
dir=dev/validation/rounding/certificates
out=$(mktemp -d)
git archive 0506a2852 dev/validation/rounding univariateML-cpp/include | tar -x -C "$out"
g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -I"$out/univariateML-cpp/include" \
  -isystem /workspace/.univariateML-env/library/BH/include "$out/$dir/produce.cpp" -o "$out/baseline"
for stratum in ordinary stress; do
  nice -n 10 python3 "$dir/check_improvements.py" "$out/baseline" /tmp/u-produce \
    "$out/$stratum.csv" --jobs 4 --arb --stratum "$stratum" || exit 1
  diff -u "$dir/$stratum.csv" "$out/$stratum.csv" || exit 1
done
```
