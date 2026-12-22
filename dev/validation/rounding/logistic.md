# Rounding both logistic coefficients

[Issue 95](https://github.com/JonasMoss/univariateML/issues/95) ·
[Arb verifier](logistic.py) · [Native verifier](native/logistic64.hpp) ·
[Contract](README.md)

The target is the all-free logistic MLE for exact binary64 observations,
in public order (location, scale). The package fitter is unchanged.
Empty or nonfinite data are invalid. Constant data have unbounded likelihood.
For any other sample the [family argument](../../../univariateML-cpp/include/cppunivariate/distributions/logis/README.md)
gives attainment and uniqueness. In particular, two distinct observations
suffice. This is a written analysis with numerical checks. Neither verifier
has a formal proof of its implementation.

## Joint certificate

Take the upper sample median O and range D. Write
$y_i=(x_i-O)/D$, $m=(\mu-O)/D$, $s=\sigma/D$, $a=m/s$, $b=1/s$.
The y values span one and have absolute value at most one. Set
$T(z)=\tanh(z/2)$, $w=T'=(1-T^2)/2$. Evaluate at $z_i=a-by_i$.
The negative log likelihood up to a constant is
$-n\log b+2\sum\log(2\cosh(z_i/2))$. Its gradient and Hessian are

$$
 G=(\sum T_i,-\sum y_i T_i-n/b),\qquad
 H=\sum w_i(1,-y_i)^t(1,-y_i)+\operatorname{diag}(0,n/b^2).
$$

Each weight is positive and the last term supplies curvature along b.
For large b even the two endpoints contribute at least b to the cosh
loss. Small b and escape in a at bounded positive b also send the loss
to infinity. Thus every stationary point is the unique global solution.

Start at a dyadic probe from damped Newton. Choose C by taking midpoints
of the enclosed inverse Hessian and check its determinant is positive.
On $X=[-R,R]^2$ require $b>R$. The predictor moves by at most $2R$.
Since $|w'|=|Tw|\le1/4$, widen each summed data entry by $nR/2$ and
evaluate $n/b^2$ on the full interval. With this Hessian enclosure compute

$$
 K=-CG+(I-CH(X))X.
$$

Strict inclusion in the interior of X makes the continuous map
$u\mapsto u-CG(u)$ map the translated box into itself by the integral
mean value formula. A fixed point exists and C is nonsingular. The
solution displacement belongs to K. Map the resulting box through
$(O+D a/b,D/b)$ before testing either binary64 cell. All interval
operations, including normalization, use python-flint Arb outward balls.
Probes alone carry no guarantee. Failed tests can refine the probe or
raise precision. Exhaustion leaves the decision inconclusive.

## Independent profile check

For a given s solve $\sum T((m-y_i)/s)=0$ for $m(s)$ using the
logistic CDF expressed through exp. The sum is strictly increasing,
with its root between the extremes. At a trial m let g be this sum and
$p=\sum w_i$. If $(p-nd/4)d>|g|$, the derivative in displacement
units of s stays large enough to bracket the root within $sd$.
At the conditional solution the remaining equation is

$$
 F(s)=s+\operatorname{mean}(y_iT_i)=0,\qquad
 F'(s)=1+\frac{\sum w_i(y_i-\bar y_w)^2}{ns^2}\ge1,
$$

where $\bar y_w$ is the weighted mean. This follows by implicit
differentiation, giving $m'(s)=(m-\bar y_w)/s$. Thus $|m'|\le1/s$.
Using the trial m in F adds at most $d/2$ error. With
$\rho=|F_{trial}|+d/2<s$, enclose scale within $\rho$ and location
within $sd+\rho/(s-\rho)$ in normalized units. The scalar iteration
shares the input normalization and rounding decisions with the joint
test. Its starting point, score evaluation and error argument are independent.

For either method, identical sums of all sorted opposite pairs imply
exact location at half that sum by reflection and uniqueness. Compare
rational sums on the original inputs, including the middle pair.
This decides midpoint ties even when arbitrarily narrow balls straddle
the cut. Exact zero belongs to +0. A negative nonzero location may round
to −0. A rounded scale of +0 fails the parameter-domain check.

## Native bounds

The C++ pilot takes the proposed binary64 a and positive scale S in
original units as exact constants. Use $z_i=a+(O-x_i)/S$ and new
predictors $A+Bz_i$ around $(0,1)$. For the mean loss the score there
is $(\bar T,\overline{zT}-1)$ and Hessian entries are
$\bar w,\overline{zw},1+\overline{z^2w}$. Use the binary64 approximate
inverse C as an exact matrix. Write M for an upper bound on its infinity
norm and L for an upper bound on $1+\max|z_i|$.

The following hand bounds assume the [binary64 kernel contract](native/binary64.md#arithmetic-assumptions-and-hand-bounds),
including nearest-even, gradual underflow, strict evaluation and explicit
FMA. Both scalar and eight-lane paths use the same error budget.

* Require $n\le2^{24}$, nonzero magnitudes in $[2^{-200},2^{200}]$,
  $2^{-260}\le S\le2^{210}$, $|a|\le128$ and computed $D/S\le128$.
  Then $|z|<257$. TwoSum differences, one double-double reciprocal,
  product and sum cost below $10^{-27}$ absolute by the kernel bounds.
  Exponentials stay normal. Their relative error below $10^{-26}$,
  the predictor error and evaluation of $(e^z-1)/(e^z+1)$ cost below
  $10^{-25}$ absolute in T. The ratio has derivative at most 1/2 in
  log e, and the subtraction error is bounded relative to the sum of
  operand magnitudes. Allow $2\cdot10^{-25}$ absolute in w.
* At most 36 additions along a reduction path cost below
  $10^{-29}$ times the sum of absolute terms. This includes up to 16
  lane steps, three horizontal steps and 17 merges in the vector case.
  Multiplying the errors by 257 or its square and including products
  and division by n gives per-entry errors below $4\cdot10^{-23}$ in G
  and $2\cdot10^{-20}$ in H. Require $M\le64$. The correction
  $c=-CG$ then costs below $N=(1+M)10^{-22}$ per coordinate, including
  double-double operations on terms bounded by $258M$.
* Use $R=2.1(\max|c_{hi}|+N)<10^{-8}$. The Hessian row variation
  is at most $(L^3/4+4)R$ by the predictor shift LR, the outer product
  row bound $L^2$ and the derivative of $B^{-2}$. Bound the defect
  $\|I-CH\|_\infty$ at the probe by 1.01 times its computed high-part
  row norm plus $10^{-15}$, covering the Hessian error multiplied by
  $2M$ and double-double arithmetic. M and L also carry factors 1.01
  for binary64 rounding. Adding $M(L^3/4+4)R$ gives q. Require $q<1/4$.
  Then C is nonsingular and $\|c\|+N+qR<R$ for the computed correction.
  The root differs from that correction by at most $E=1.1(N+qR)$.
* Map back by $(O+S(a+A/B),S/B)$ at the corrected point. The row norms
  divided by S are below 1.001 on the box. Allow $1.1SE$ each plus
  $10^{-26}|O|$ for location. The extra margin covers reconstruction
  with $|a|\le128$ and rounding the bounds. Apply the [shared rounding check](native/certification64.md)
  to both public coefficients. If only location fails, try exact
  TwoSum reflection. Halving the two components is exact under the
  exponent guards and the high part retains ties-to-even ownership.
  Only Certified returns a usable native pair. The [driver](native/check_logistic64.py)
  retries Unresolved with Arb on the original inputs.

## Evidence and reproduction

From this directory with Python 3.11+ and python-flint 0.9.0 run

```sh
python3 check_logistic.py
python3 check_logistic.py --bench
cd native
flags="-std=c++17 -O3 -march=native -fno-fast-math -ffp-contract=off -I../../../../univariateML-cpp/include"
g++ $flags bench_logistic.cpp -o /tmp/logis64
g++ $flags -DPROFILE64_SCALAR bench_logistic.cpp -o /tmp/logis64s
for exe in /tmp/logis64 /tmp/logis64s
do
  python3 check_logistic64.py "$exe"
  "$exe" bench
done
```

[Joint checks](check_logistic.py) agreed with the profile on 157 pairs,
replayed [stored witnesses](logistic.jsonl) and excluded 628 adjacent
wrong pairs. Of these samples 154 passed the first joint test at 96 bits.
For $(-1,0,1+2^{-52})$ cancellation in location required 192 bits.
For $(-1,\pm2^{-1074},1)$ the tiny broken symmetry required 1536 bits.
A 96-bit cap returned inconclusive. With 1000 identical points and one
outlier the normalized inverse scale is about 1001. Curvature in b
relative to a falls to about two parts per million. Arb resolved both
orientations at 96 bits. The native range guard sent both to fallback.

Adding 400 samples around reduction boundaries and checking each order
(forward and reverse) gave 1114 runs per build. Both builds certified
1052 directly, including all 1042 Gaussian runs. Every native enclosure
contained the independent 192-bit profile bounds refined to normalized
scale radius below $2^{-110}$, or the exact reflection center. All
62 retries agreed with the scalar oracle. The two builds share kernels
and the reversed runs share samples. These counts measure test coverage.

Single-core medians on this AVX-512 host with GCC 14.2, in microseconds
per fit, using [nine alternating batches](native/bench_logistic.cpp) on
one repeated Gaussian sample per size, excluding process startup and retry

| n | AVX build proposal | AVX full | Scalar build proposal | Scalar full |
|---:|---:|---:|---:|---:|
| 10 | 2.45 | 3.75 | 3.34 | 7.34 |
| 1000 | 230 | 313 | 224 | 608 |
| 10000 | 3177 | 4682 | 2485 | 6067 |

On a separate 1000-point Gaussian sample the Python joint and profile
medians over seven fits were 10.1 and 114 ms, respectively. The joint
test took one interval pass after proposal and the profile took 16.
These timings describe the prototypes on this machine.

## Transfer to log-logistic

For positive inputs the Jacobian is parameter independent. Apply the
same global argument to log observations. Enclose each log or centered
log ratio from the original dyadic inputs, preserving adjacent values.
Map the joint enclosure to shape $1/\sigma$ and scale $\exp(\mu)$
before any rounding. Equal rational products of opposite pairs prove
exact multiplicative symmetry and give scale as the positive square root
of that product. Compare squared cell cuts directly. The [log-logistic experiment](llogistic.md)
implements these bounds and checks both reconstructed coefficients.

## Lean rectangle replay

The [logistic](../../lean/UnivariateML/Family/LogisticCheck.lean) and
[log-logistic](../../lean/UnivariateML/Family/LogLogisticCheck.lean)
checkers take original binary64 observations, two proposed coefficient
words and rational witnesses. Both prove nearest-even rounding at the same
unique global maximum on acceptance. Rejection is inconclusive. Neither
checker proves native execution, witness generation or eventual acceptance.

Write $c$ for location, $k=1/\sigma$ for precision and $y_i$ for the
observation or its logarithm. With $\psi(t)=1-2/(1+\exp t)$, the
[two scores](../../lean/UnivariateML/Family/LogisticRoot.lean) vanish at
the global maximum.

$$
F(c,k)=\sum_i\psi(k(y_i-c)),\qquad
G(c,k)=\sum_i((y_i-c)\psi(k(y_i-c))-1/k).
$$

The [rectangle theorem](../../lean/UnivariateML/Family/LogisticBracket.lean)
uses $F\ge0$ on the left and $F\le0$ on the right, with $G\le0$ on
the bottom and $G\ge0$ on the top. Each inequality covers a whole side.
The [portable producer](certificates/rectangle.hpp) evaluates these four
signs on rational bounds. If an unpaired rectangle fails, it tries
alternative center widths at fixed precision bounds and recomputes
the exponential boxes. The [paired trial](certificates/improvements.md)
checks the selected rectangles against the unchanged Lean predicates.

At fixed precision, $F$ decreases strictly in location. Along its zeros,
$G$ increases strictly in precision. To see this, compare arguments $u_i$
and $v_i$ at two such zeros. Sum the nonnegative products
$(u_i-v_i)(\psi(u_i)-\psi(v_i))$. The location terms cancel because both
location scores vanish. The reciprocal precision term gives strictness.
Thus the horizontal sides bracket the maximizing precision, after which
the vertical sides bracket its location.

[Interval arithmetic](../../lean/UnivariateML/Family/LogisticInterval.lean)
checks the supplied exponential bounds over each side with a scaled Taylor
remainder. A [pairing](../../lean/UnivariateML/Family/LogisticSymmetry.lean)
can replace the vertical tests. The checker requires the partner map to
be its own inverse, so duplicates retain their multiplicities.

* Constant pair sums give an exact logistic center. The checker tests
  both midpoint ownership bits and assigns exact zero to positive zero.
  Reciprocal precision endpoints bound the public scale in reverse order.
* Constant positive pair products $q$ give log location $\log(q)/2$.
  Lean verifies its enclosure and the observation logs. Public shape is
  precision. Lean checks the log location against logarithms of the
  original scale cuts, so the intermediate location is never rounded.

After the [Lean build](README.md), run from the repository root with
Boost headers available. Set `BOOST_INCLUDE` to their directory if needed.

```sh
g++ -O3 -std=c++17 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include \
  ${BOOST_INCLUDE:+-isystem "$BOOST_INCLUDE"} dev/validation/rounding/native/bench_logistic.cpp -o /tmp/logpair
export LEAN_NUM_THREADS=1
export LEAN_PATH="$(cd dev/lean && lake --packages=/workspace/lean-cloud/packages.json env printenv LEAN_PATH)"
python3 dev/validation/rounding/check_logistic_pair.py /tmp/logpair
```

The [driver](check_logistic_pair.py) proposes rectangles with four
Newton steps at 90 decimal digits. Lean checks the witnesses with
reduction factor 6 and 34 Taylor terms. Six logistic and five log-logistic
native pairs passed. The logistic samples include the two adjacent pairs
starting at 1 and its successor. Their exact centers are midpoints whose
even neighbors lie on opposite sides. The log-logistic samples include
$(1,2,3,6)$ with scale $\sqrt{6}$. All 111 negative checks failed
acceptance, including neighboring words, negative zero for an exact zero,
malformed pairings, invalid data and corrupted bounds.
