# Logarithmic-series rounding from integer counts

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 pilot](lgser64.hpp) · [Driver](check_lgser64.cpp) ·
[Comparison and replay](check_lgser64.py) · [Recorded witnesses](lgser64.jsonl)

Two samples of 21 observations illustrate why the sum must be exact.
Each begins with twenty ones. The two possible last observations map to
the same binary64 value, yet they give different rounded estimates.

| Last observation | Rounded theta word | In domain |
| ---: | --- | --- |
| 10106943542199443 | `3fefffffffffffff` | Yes |
| 10106943542199444 | `3ff0000000000000` | No |

The model mean at the cut $1-2^{-54}$ is $(2^{54}-1)/(54\log 2)$.
The two sample means straddle that value. Both samples have unique
maximizers in the open interval $(0,1)$.

## Calculation

`certified64::lgser::fit(xs)` takes a span of signed 64-bit counts.
An empty sample or a nonpositive count gives `Invalid`. All ones give
`Unattained` because the point mass at one lies at the excluded limit
$\theta\downarrow0$. Otherwise the
[likelihood theorem](../../../lean/UnivariateML/Family/Discrete2.lean)
identifies the unique maximizer by its strictly increasing model mean.

For a rounding cut $c=p/q$ in $(0,1)$ put $u=\log(q/(q-p))$.
The model mean is $p/((q-p)u)$. If $S$ is the exact sum of $n$ counts,
the sign of $S(q-p)u-np$ gives the sign of the fitted parameter minus
the cut. The pilot searches positive binary64 words from $2^{-64}$ to
one, checking both bounding cuts of the selected word. The upper cut
above one needs no logarithm. The lower cut of the search interval is
checked explicitly if its first word wins.

The [integer log bounds](nbinom_cut.hpp) start at 96 fractional bits
and double through 3,072 bits. Each enclosure includes one extra unit
on both sides for independent replay. A comparison that stays unresolved
gives `Unresolved`. Only a `Certified` result carries the coefficient in
`theta.coefficients`. A rounded one has `theta.in_domain == false`.

## Evidence

Optimized and UBSan builds matched the [Python verifier](../score_lgser.py)
on 90 requests. There were 80 finite results, five unattained suprema and
five invalid inputs. Of the finite results, 27 rounded to one. Arb checked
all 133 emitted log enclosures and exact integer comparisons verified
their signs. Each final enclosure used 96 bits.

The [Lean checker](../../../lean/UnivariateML/Family/LogSeriesCheck.lean)
proved unique optimality and nearest-even rounding for all 80 finite
results and verified all five unattained suprema. It rejected 298
alterations of output words, witnesses or outcome. The invalid inputs
have C++ and Python coverage only. The proofs concern accepted inputs
and witnesses. Compiled execution and a uniform precision budget remain
outside their scope. The installed fitter is unchanged.

## Reproduction

From this directory with the rounding validation dependencies, use the
cloud paths below or local equivalents. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_lgser64.cpp -o /tmp/lg64
python3 check_lgser64.py /tmp/lg64 --output /tmp/lgser64.jsonl
cmp lgser64.jsonl /tmp/lgser64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.LogSeriesCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_lgser64.py /tmp/lg64 --lean
```
