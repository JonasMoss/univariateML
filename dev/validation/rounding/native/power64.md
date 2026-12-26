# Pareto and power from native binary64 words

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 pilot](power64.hpp) · [Driver](check_power64.cpp) ·
[Comparison and Lean replay](check_power64.py) · [Recorded witnesses](power64.jsonl)

These two families share one calculation. Their support constraints
point in opposite directions.

| Family | Free endpoint | Shape | Log distance at endpoint $e$ |
| --- | --- | --- | --- |
| Pareto | $b=\min_i x_i$ | $a$ | $\log(x_i/e)$ |
| Power | $\alpha=\max_i x_i$ | $\beta$ | $\log(e/x_i)$ |

The research call `certified64::power::fit(xs, family, hold, fixed)`
accepts `Family::Pareto` or `Family::Power`. Use `Hold::Neither`
(the value of `fixed` is ignored), `Hold::Shape` or `Hold::Endpoint`.
The result in `pair` always orders the endpoint first and the shape
second, including any held word unchanged.

An empty sample, nonpositive or nonfinite data or held value, or a
support violation gives `Invalid`. A held shape makes the extreme
observation optimal even for a singleton. With shape free, the
likelihood is unbounded if every observation equals the endpoint.
A constant sample strictly inside a held endpoint has a finite fit.

## Rounding and replay

Let $S$ be the sum of the log distances. For $S>0$ the optimal shape
is $n/S$. The pilot forms exact rational ratios using the original
significands and exponent differences. For example, the largest
finite word divided by the smallest subnormal exceeds binary64 range.
The [integer log bounds](nbinom_cut.hpp) still apply to this ratio.
The pilot widens nonzero distances by one grid step on each side to
give the independent exponential check slack. It certifies a free
shape only when both reciprocal bounds round to the same positive
finite word. Precision doubles from 128 to 2,048 bits. The pilot
returns `Unresolved` if bounds still disagree or if a log calculation
would require more than 4,096 observations.

The shape fits comfortably in binary64 range whenever this calculation
is attempted. Every positive log distance exceeds $2^{-54}$ since
the ratio of distinct binary64 magnitudes is at least $1+2^{-53}$
in the increasing direction and $\log(1+t)>t/(1+t)$ for $t>0$.
The maximum possible distance is below $2098\log 2$. Thus
$1/(2098\log 2)<n/S<2^{66}$ for $n\le4096$.
This range estimate and the [argument excluding midpoint ties](../transformed.md#pareto-and-power)
are written arguments. Neither bounds the precision required for rounding.

The [Lean checker](../../../lean/UnivariateML/Family/ParetoPowerCheck.lean)
uses the original sample and coefficient words. It verifies the native
log intervals directly by bounding exponentials. Python only converts
the integers into rational literals for replay. The predicates prove
unique optimality and both rounded words on acceptance, or unbounded
likelihood on the coincident endpoint branch with shape free.
These are per-input certificates. The installed fitters, compiled code
and U1 grammar are outside their scope.

## Evidence

Optimized and UBSan builds produced identical results on 292 requests.
The [Python oracle](../transformed_endpoint.py) agreed on 250 finite
pairs (62 joint, 122 with endpoint held and 66 with shape held),
eight unbounded likelihoods and 34 invalid inputs. There were no
deferrals. The driver also tests the work cap and validation order.
Of 184 finite fits requiring logs, 16 needed 256 bits. All others
finished at 128 bits. Arb checked each of the 1,524 emitted log
enclosures and exact fractions checked the aggregated rounding cells.

Lean accepted all 250 finite pairs and all eight unbounded cases.
It rejected 504 perturbations, comprising 312 altered free words,
184 corrupt log vectors and eight incorrect constant endpoints.
Invalid input classifications have only native and Python checks.

## Reproduction

From this directory with python-flint and mpmath installed, run the
following cloud commands or adjust the paths for a local build.
Replace `-O2` with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`
for the UBSan run.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_power64.cpp -o /tmp/power64
python3 check_power64.py /tmp/power64 --output /tmp/power64.jsonl
cmp power64.jsonl /tmp/power64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.ParetoPowerCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_power64.py /tmp/power64 --lean
```

The driver reads one request per line. Supply the family name, the
held name (`b` or `a` for Pareto, `alpha` or `beta` for power)
or `joint`, a hexadecimal held word
(zero for joint) and the observation words. Output contains the status,
two hexadecimal words or dashes, the grid precision and the decimal
integer log bounds in input order. The flat `logs` list in the recorded
JSON lines contains alternating lower and upper numerators with common
denominator $2^{\mathrm{precision}}$.
