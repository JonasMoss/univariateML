# Log-normal and logit-normal coefficients from binary64 observations

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 pilot](logtransform64.hpp) · [Driver](check_logtransform64.cpp) ·
[Comparison and replay](check_logtransform64.py) · [Recorded witnesses](logtransform64.jsonl)

## Six configurations

Call `certified64::logtransform::fit(xs, family, hold, fixed)`. The pilot
accepts `Family::LogNormal` or `Family::LogitNormal`. The default
`Hold::Neither` fits both parameters. Use `Hold::Location` or
`Hold::Scale` with the fixed value to fit the other coefficient. The
result in `pair` always orders the location first and the scale second,
including the unchanged held word.

Observations must be positive and finite. For logit-normal they must
also be strictly below one. Holds must be finite and any held scale
must be positive. Invalid data, empty samples and invalid holds give
`Invalid`. With scale free, a constant sample gives `Unbounded` when
location is free or the common transformed value equals the held
location. Equality in the latter case requires a held zero and an
argument of one, since the exponential of a nonzero algebraic number
is transcendental.

## Correct rounding

For each observation the pilot forms the rational argument $r_i=x_i$
or $r_i=x_i/(1-x_i)$ exactly. It encloses $y_i=\log r_i$ with the
[integer log routine](nbinom_cut.hpp), reversing and negating reciprocal
bounds below one. Bounds on nonzero logs get one extra grid step on each
side to allow independent exponential replay.

The fitted location is the mean of the $y_i$. When its interval includes
zero, a balanced product tree compares $\prod_i r_i$ to one exactly.
Equality gives a location of +0. In contrast, the log-normal sample
$1-2^{-52},1+2^{-52}$ has product $1-2^{-104}$. Its fitted location
is strictly negative. Both fits with free location required a second
precision step on this sample.

For the free scale, keep the location as an interval or exact held
value. Form interval products of each residual with itself and average
the results. The sign check on the lower bound establishes positive
variance. Binary search compares both variance bounds to **squared**
binary64 midpoints, including nearest-even ownership. This avoids
rounding any intermediate logarithm, fitted location or square root
to binary64.

Starting at 128 fractional bits, the pilot doubles precision through
2,048 bits. It defers with `Unresolved` if a free cell is undecided,
if the scale cannot be certified as a positive finite word, or if
a log calculation would require more than 4,096 observations. It
does not change the installed fitters or certify likelihood values.

## Evidence

Optimized and UBSan builds matched the [Arb oracle](../transformed_normal.py)
on 206 requests. The 169 finite fits comprised 49 joint, 65 with location
held and 55 with scale held. Ten cases had unbounded likelihoods and
27 were invalid. There were no deferrals. Arb checked all 1,098 individual
log enclosures. Two fits used 256 bits and the other finite fits used 128.

The [Lean checker](../../../lean/UnivariateML/Family/LogTransformCheck.lean)
replays the original observation and hold words with the native log boxes
and free output words. It accepted 169 finite fits and ten unbounded
cases. It rejected 218 altered free words, 169 reversed log boxes and ten
claims of collapse with scale held. The invalid cases have Python checks
only. The proofs concern individual certificates and leave compiled
execution outside their scope.

## Reproduction

Run from this directory with the validation dependencies. Use the
cloud paths below or their local equivalents. For UBSan replace
`-O2` with `-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_logtransform64.cpp -o /tmp/lt64
python3 check_logtransform64.py /tmp/lt64 --output /tmp/logtransform64.jsonl
cmp logtransform64.jsonl /tmp/logtransform64.jsonl
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build UnivariateML.Family.LogTransformCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_logtransform64.py /tmp/lt64 --lean
```
