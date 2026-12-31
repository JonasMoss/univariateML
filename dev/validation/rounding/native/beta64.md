# Correct rounding for beta shapes

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[C++17 pilot](beta64.hpp) · [Driver](check_beta64.cpp) ·
[Comparison and replay](check_beta64.py) · [Recorded rectangles](beta64.jsonl)

For the sample $0.5$ and the next binary64 number above it, the joint
fit rounds to words `4680000000000000` and `467fffffffffffff`. Both
shapes are about $4.06\times10^{31}$. The first is within one unit of
a rounding midpoint even though the gap between the surrounding binary64
numbers is $2^{53}$. This case requires a narrow rectangle and accurate
logarithms at both corners.

## Interface and proof

Call `certified64::beta::fit(xs, hold, fixed)` with `Hold::Neither`,
`Hold::First` or `Hold::Second`. The result uses public order
`shape1`, `shape2`. A held word is part of the input and remains exact.
The data must be nonempty and strictly between zero and one. A held
shape must be finite and positive. Constant data have unbounded joint
likelihood and a unique optimum with either shape held.

The [two-corner method](https://github.com/JonasMoss/cr-mle/blob/main/BETA.md)
checks the following scores at $(l,v)$ and $(h,w)$, using the sample
means $u$ of $\log x$ and $z$ of $\log(1-x)$.

$$
F(a,b)=\psi(a+b)-\psi(a)+u,\qquad
G(a,b)=\psi(a+b)-\psi(b)+z.
$$

Each free coordinate needs a positive score at the lower corner and
a negative score at the upper corner. The [rectangle theorem](../../../lean/UnivariateML/Family/BetaRectangle.lean)
uses monotonicity in the other coordinate and concavity to enclose the
maximizer. The [proof argument](../../../research/digamma-bounds.md#beta-rectangles)
also covers a singleton held interval.

The proposal uses damped Newton iteration with 90 decimal digits.
Joint half-widths are proportional to reciprocal trigamma so the linear
changes of the two scores agree. Only the resulting rational corners
enter the checks. The native code computes $1-x$ exactly and bounds
logs and digammas on a 256-bit grid with 256 recurrence steps. Both ends
of each interval must round to the same word. No faithful-only return
is accepted.

The [Lean checker](../../../lean/UnivariateML/Family/BetaCheck.lean)
decodes the sample and validates fresh log witnesses, the two corners,
the held coordinate and both rounding cells. For large shapes the replay
uses direct Taylor bounds with 240-bit log witnesses. This avoids the
precision floor from the fixed enclosure of $\log 2$ in range reduction.
The generator, Newton iteration and Boost special functions are outside
the proof.

## Evidence and limits

The optimized and UBSan builds agreed with the [Python verifier](../scores.md#beta)
on 51 requests. Lean accepted 31 finite fits and two joint unbounded
cases. It rejected 95 alterations to words, rectangles and constant
samples. C++ and Python checked 18 invalid requests. A separate comparison
covered 105 samples in all three modes, with 315 matching fits.

The pilot defers on exhausted budgets, including a sample limit of 4096
after validation and joint constant detection, a proposal limit of 80
iterations and a shape ceiling of $10^{45}$ for Newton iterates. The
proof covers accepted individual witnesses. It gives no general
termination or compiled-code guarantee. The installed fitter and U1
format are unchanged.

## Reproduction

From this directory, using the cloud paths or local equivalents, run
the commands below. For UBSan replace `-O2` with
`-O1 -fsanitize=undefined -fno-sanitize-recover=all`.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include \
  -isystem /workspace/.univariateML-env/library/BH/include \
  check_beta64.cpp -o /tmp/b64
python3 check_beta64.py /tmp/b64 --output /tmp/beta64.jsonl
cmp beta64.jsonl /tmp/beta64.jsonl
python3 check_beta64.py /tmp/b64 --campaign
cd ../../../lean
export LEAN_NUM_THREADS=1
lake --packages=/workspace/lean-cloud/packages.json build \
  UnivariateML.Family.BetaRectangle UnivariateML.Family.BetaCheck
lake --packages=/workspace/lean-cloud/packages.json env python3 \
  ../validation/rounding/native/check_beta64.py /tmp/b64 --lean
```
