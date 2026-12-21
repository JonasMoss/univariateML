# Binary64 log-logistic shape and scale

[Issue 95](https://github.com/JonasMoss/univariateML/issues/95) ·
[Arb verifier](llogistic.py) · [Native verifier](native/logistic64.hpp) ·
[Family dossier](../../../univariateML-cpp/include/cppunivariate/distributions/llogis/README.md)

This experiment checks the all-free fit on exact positive finite binary64
observations. Empty or invalid data have no fit. A constant sample has
unbounded likelihood. Otherwise the log observations are nonconstant.
Their logistic log likelihood differs by a parameter-independent Jacobian
term, so [attainment and uniqueness](logistic.md#joint-certificate) transfer
under the bijection to public shape and scale. Package behavior is unchanged.

## Public coordinates

Take O as the upper median of the original observations and
$D=\log(x_{max}/x_{min})$. Compute each signed log ratio using
$\log1p((v-u)/u)$ for $v\ge u>0$, reversing sign when needed.
This retains gaps even when the two individually rounded logarithms
would coincide. Normalize to $y_i=\log(x_i/O)/D$.
Given a joint enclosure of normalized logistic location m and scale s,
test the two public cells on the outward Arb balls

$$
 \beta=1/(Ds),\qquad \alpha=O\exp(Dm).
$$

No binary64 logistic coefficient intervenes. The independent profile
path takes absolute logs at working precision, subtracts the lower
median log, solves the scalar equation and exponentiates the recovered
absolute location. Subtraction can lose about 63 bits near the top
binade with adjacent inputs. Retry from the original words. In the
conditional location iteration an offset containing zero now triggers
the derivative bracket test. The strict bracket inequality still has
to succeed. The [replay fixtures](llogistic.jsonl) include a 64-bit
profile budget that is insufficient on two adjacent values near 2.

The fitted scale lies between the sample endpoints. For shape, let
$t_i=|y_i-m|/s$. At the solution $\sum t_i\tanh(t_i/2)=n$.
Since $0\le t-t\tanh(t/2)\le 2te^{-t}\le 2/e$, we have
$1\le\sum|y_i-m|\le n(1+2/e)s$. Also $s\le1$ by the score.
Thus $1/D\le\beta\le n(1+2/e)/D$. Even adjacent distinct binary64
values have $D>2^{-54}$, and $D<1455$ over the full input domain.

## Exact scale and midpoint exclusion

If every pair of opposite order statistics has the same rational
product P, including the central square for odd n, reflection forces
the unique log location to be $\log(P)/2$. Thus $\alpha=\sqrt P$.
Compare P with **squared cell cuts** on the original dyadics, respecting
cut signs. This works even if the product would overflow or underflow
in double precision. The Arb midpoint only suggests a candidate.

In fact this scale cannot be a rounding tie. Write the product of two
positive binary64 values as an odd integer times a power of two.
The odd integer has at most 106 bits. A midpoint between consecutive
normal values has odd significand at least $2^{53}+1$ after factoring
out powers of two. Its square needs at least 107 bits. For the subnormal
grid, including the transition to the least normal, every input is an
integer multiple of $h=2^{-1074}$. The product is an integer multiple
of $h^2$, whereas the squared midpoint is an odd multiple of $h^2/4$.
For two adjacent observations the geometric mean is strictly below
the arithmetic midpoint, so the lower word always wins. This argument
does not settle general asymmetric scale ties or shape ties.

For two adjacent inputs $a<b$ in $[2^{-200},2^{200}]$, the native
verifier also encloses the unrounded scale. Write $h=(b-a)/2$, $M=a+h$
and $G=\sqrt{ab}$. The binary64 spacing gives
$2^{53}h\le a<b\le 2^{54}h$, even when $b$ begins a new binade. Thus

$$
 h2^{-55}< M-G=\frac{h^2}{M+G}<h2^{-54}.
$$

Since $h$ is a power of two, its predecessor is $h-h2^{-53}$.
Use $a$ plus that predecessor as the two-component center and
$(7/8)h2^{-53}$ as the radius. These components are exactly representable
under the exponent guard. The enclosure contains $G$ strictly and ends
below $M$. Shape still requires the usual contraction and cell checks.

## Native error budget

Call `logistic64::fit_llogis` with a span. Only Certified supplies the
rounded pair in shape, scale order. The [driver](native/check_llogistic64.py)
retries unresolved samples through Arb, including the exact reflection
test. The following hand bounds depend on the [kernel assumptions](native/binary64.md#arithmetic-assumptions-and-hand-bounds)
and [logistic contraction test](logistic.md#native-bounds). The C++ and
Arb implementations have numerical evidence and no formal verification.

* Keep the same guards on n, input exponents, proposal a, S and width
  divided by S. Here S is the proposed scale on the log axis. Width
  uses the high part of the double-double log ratio. The 1.01 margin
  on L includes this rounding. Library log1p and tanh only propose a
  point. Recompute $z_i=a+\log(O/x_i)/S$ from the input pairs, with
  TwoSum gaps and the smaller value as base. Zero gaps give exact zero
  distance. Scalar and masked vector lanes use the same reductions.
* The relative log distance error of $4\cdot10^{-27}$ and distance
  divided by S below 129 give absolute predictor error below
  $6\cdot10^{-25}$ including double-double operations. Since $|T'|\le1/2$,
  allow $5\cdot10^{-25}$ absolute in T and $6\cdot10^{-25}$ in w.
  With $|z|<257$, the reduction bounds give errors below
  $2\cdot10^{-22}$ per mean score entry and $5\cdot10^{-20}$ per
  Hessian entry. Use $(1+M)10^{-21}$ for correction noise. The existing
  defect allowance of $10^{-15}$ covers twice the Hessian entry error
  times $M\le64$ and evaluation of the preconditioned defect.
* At the corrected point $(A,B)=(c_a,1+c_b)$ reconstruct
  $B/S$ and $O\exp(S(a+A/B))$. Require $S\le300$ and absolute computed
  log offset below 290. With correction error E and radius below
  $10^{-8}$, use $1.1E/S$ for shape. Log scale has derivative row norm
  below $1.001S$. Exponentiating the perturbation costs less than
  $1.2SE$ relative since $E<10^{-8}$. Allow another $10^{-25}$ relative
  for reconstruction, including the exponential kernel, double-double
  operations on the bounded offset and final product. For adjacent pairs
  in the range above, substitute the geometric mean enclosure for the
  reconstructed scale and its radius. Both radii
  must fit strictly between the corresponding half gaps.

## Reproduction and observations

From this directory with python-flint 0.9.0 and Python 3.11+ run

```sh
python3 check_llogistic.py
cd native
flags="-std=c++17 -O3 -march=native -fno-fast-math -ffp-contract=off -I../../../../univariateML-cpp/include"
g++ $flags bench_logistic.cpp -o /tmp/logis64
g++ $flags -DPROFILE64_SCALAR bench_logistic.cpp -o /tmp/logis64s
for exe in /tmp/logis64 /tmp/logis64s
do
  python3 check_llogistic64.py "$exe"
  "$exe" llogis bench
done
```

[Joint and profile checks](check_llogistic.py) agreed on all 162 pairs
and excluded 648 neighbouring pairs. All joint checks used one interval
pass at 96 bits. The independent 256-bit profile also checked symmetric
scale words with the exact shortcut disabled.

Before the adjacent-pair change, each native build certified 1064 of
1136 runs directly, counting forward
and reverse orders. These include all 1042 lognormal runs and 12 narrow
or wide stress runs. The 256-bit profile enclosures fit inside the native
bounds. All 72 retries matched the profile, including adjacent values
and exponents outside the native guard. These selected tests give no
population fallback estimate.

With the geometric mean enclosure each build certified 1068 of the same
1136 runs. A separate check swept both lower-word parities and a binade
transition for each exponent from $-200$ through $199$. All 1200 pairs
per build certified. Squaring the enclosure endpoints using exact
fractions brackets the product and the interval stays strictly below
the arithmetic midpoint.

Single-core median microseconds per fit on the AVX-512 host, GCC 14.2.
The [benchmark](native/bench_logistic.cpp) alternates nine batches per
mode on one repeated lognormal sample per size, excluding process startup
and fallback.

| n | AVX proposal | AVX full | Scalar proposal | Scalar full |
|---:|---:|---:|---:|---:|
| 10 | 3.57 | 6.19 | 3.45 | 9.73 |
| 1000 | 234 | 394 | 258 | 848 |
| 10000 | 3538 | 4641 | 2969 | 7499 |

## Lean replay

The [joint rectangle proof](logistic.md#lean-rectangle-replay) checks
the logarithms of the original observations and public scale cuts.
The optional symmetry test checks equal products with an involution
on indices. Five native log-logistic pairs passed, including scale
$\sqrt{6}$ on $(1,2,3,6)$.
