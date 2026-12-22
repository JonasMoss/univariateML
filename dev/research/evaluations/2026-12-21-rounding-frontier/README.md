# Beyond exponential families: six routes to correctly rounded fits

[Roadmap](../../../correct-rounding/roadmap.md) · [88-family survey](../2026-12-21-rounding-survey.md) · [Issue 90](https://github.com/JonasMoss/univariateML/issues/90)

The [rescaling trial](../../../validation/rounding/certificates/rescaling.md)
completed a specific set of 1,600 requests across five joint fits. The
[native inventory](../../../correct-rounding/coverage.md) now covers 37
configurations across 21 families. This follow-up looks at **which
comparisons the likelihood permits**, including masks that become much
easier once a threshold or shape is fixed. All observations and holds
below are finite binary words interpreted exactly. Counts are integers.

## What the six pilots establish

The [eight C++ searches](../../../validation/rounding/native/rational64.md) matched Python on 206 requests. The
[proof inventory](../../../correct-rounding/proof-status.md) records which
statements Lean checks. Run the [validation commands](../../../validation/rounding/README.md#research-pilots)
to reproduce the tests.

| Fit | Result | Remaining work |
|---|---|---|
| [Student scale](../../../lean/UnivariateML/Family/StudentScaleCheck.lean) | Lean proves nearest-even scale or public SD for positive collapse exponent. Fourteen executable checks exercise seven configurations. | The [word dispatcher](../../../lean/UnivariateML/Family/PortableRational.lean) now handles support and free endpoints. Prove the native arithmetic correspondence. |
| [Birnbaum–Saunders](../../../lean/UnivariateML/Family/FatigueSearch.lean) | Lean proves both rounded words from positive nonconstant rational excesses. The [Python checker](../../../validation/rounding/fatigue.py) can also replay two candidates directly. | U1 replay handles exact threshold subtraction and degenerate samples. Verify the native cleared-denominator arithmetic. |
| [Fixed-cutoff Huber](huber-joint.md) | C++ constructs a split. Lean verifies its exact quadratic, both words, flat intervals and divergence. | Prove the split search complete. |
| [Joint Cauchy](cauchy.md) | Exact three-level solution and rational disk test for larger supports. Lean verifies global score sufficiency and both output cells for positive-radius disks with rational center and moment bounds. | The C++ disk producer supports exact reflection at zero. Cover other exact roots in the same word interface. |
| [Asymmetric logistic](../../../lean/UnivariateML/Family/AsymmetricLogisticBracket.lean) | Lean verifies the four full faces and both public words for [five held-shape models](asymmetric.md). | The [combined test](../../../validation/rounding/certificates/stress_six.md#adjacent-words-at-extreme-exponents) covers 60 held-shape fits. The [held-shape sweep](../../../validation/rounding/certificates/stress_shapes.md) certifies 168 pairs and seven power overflows. The general sweep adds 212 finite positive pairs, 56 power overflows and 26 verified scale boundary outcomes. |
| [Joint Gompertz](../../joint-profiles.md#joint-gompertz-replay-without-arb) | Lean verifies scaled bounds, both cells and boundary outcomes for the C++ producer. | Test more near-boundary growth brackets. |

## 1. Rational scores across scale families

**First implementation choice.** Given a known location $m$, put
$r_i=(x_i-m)^2$. At a positive public scale cut $s$ evaluate

$$
S(s)=(1+\nu)\sum_i\frac{r_i}{r_i+B s^2}-n.
$$

| Fit | Holds or reduction | B |
|---|---|---|
| Cauchy | Hold location, set ν = 1 | 1 |
| Half-Cauchy | Hold the threshold or fit it at the minimum, ν = 1 | 1 |
| Location-scale Student | Hold location and df | ν |
| Standardized Student | Hold mean and ν > 2, round public SD | ν − 2 |
| Half-Student | Hold ν and either hold the threshold or fit it at the minimum | ν |

For the half laws enforce support. At a fixed spread the likelihood
increases as the free threshold approaches the minimum. This accounts
for seven scale configurations and also suggests two endpoint-only
fits when spread is held. See [half-Cauchy](../../../lean/UnivariateML/Family/J3HalfCauchy.lean)
and [half-Student](../../../lean/UnivariateML/Family/StudentHalf.lean).

With $k$ zero residuals the limit at zero is $\nu(n-k)-k$. A positive
limit gives a unique root since the score decreases strictly to $-n$.
A negative limit gives an unbounded likelihood as scale vanishes.
Equality gives a finite unattained supremum. For a root, the sign at a
cut tells us which way to move. Equality invokes nearest-even parity.
The [prototype](exact_cuts.py) checks the answer again using the product
rule on $P(z)=\prod_i(r_i+z)$ at $z=Bs^2$. The sign is that of
$n\nu P-(1+\nu)zP'$.

The same search can dispatch other decreasing rational scores. For
[Yule–Simon](../../../lean/UnivariateML/Family/Discrete2.lean) the score is
$n-\sum_i\sum_{j=1}^{x_i}\rho/(\rho+j)$, with all ones escaping to
infinite shape. For Lomax with shape κ held the rate score in log rate
is $(1+\kappa)\sum_i(1+\lambda x_i)^{-1}-n\kappa$. Respect each
domain and classify the boundary first. Both denominator growth and
the cost of large counts argue for fast interval signs with an exact
fallback.

## 2. Algebraic elimination for joint fits

### Birnbaum–Saunders with threshold held

**First new joint proof choice.** For nonconstant positive excesses
$t_i=x_i-\mu$ let $A,H$ be their arithmetic and harmonic means.
[Fatigue.scale_root_signs and jointMLE](../../../lean/UnivariateML/Family/Fatigue.lean)
give the scale $b$ and the unique joint maximum. For every $s>0$,

$$
F(s)=(s-H)^2+H(A-H)+(H-s)n/\sum_i(t_i+s)^{-1}
$$

has the sign of $b-s$. Thus scale cuts are rational tests. The public
shape satisfies $\alpha^2=A/b+b/H-2$. Substituting a rounded scale
could spoil the last bit of shape. Instead, for $c\ge0$, the sign of
$\alpha-c$ is the sign of

$$
Q(b)=b^2-2mb+AH,\qquad m=H(2+c^2)/2.
$$

If $D=m^2-AH<0$ the answer is positive. Otherwise both roots
$r_\pm=m\pm\sqrt D$ are positive. Multiply $F(r_\pm)$ by the positive
sum of reciprocals. Since $Q(r_\pm)=0$, its first two terms combine
to $Hc^2r_\pm$. Rationalize each reciprocal using the conjugate root.
Writing

$$
d_i=t_i^2+2mt_i+AH,\quad P=\sum_i(t_i+m)/d_i,\quad V=\sum_i 1/d_i,
$$

the two scaled scores are $u\pm v\sqrt D$ where

$$
u=Hc^2(mP-DV)+n(H-m),\qquad v=Hc^2(P-mV)-n.
$$

Their product has the sign of $(b-r_-)(b-r_+)=Q(b)$. **One rational
comparison of $u^2-Dv^2$ decides the shape cut**, including equality.
Each comparison takes a linear number of rational operations. Operand
sizes can still grow. Constant excesses give an unbounded joint likelihood.
The argument requires a held threshold.

### Cauchy with exactly three distinct levels

Write $A<B<C$ for the levels and $h,j,k$ for their counts, all strictly
below $n/2$. In the upper half-plane of location plus imaginary scale use
$w=d(z-A)/(C-z)$ with $d=(C-B)/(B-A)$. The levels map to $0,1,\infty$.
Substitution into the likelihood gives, up to a positive constant,
$\frac{y^n}{(x^2+y^2)^h((x-1)^2+y^2)^j}$ for $w=x+iy$.
Solving the two score equations and mapping back gives

$$
x=\frac{n-2h}{2k},\quad y^2=\frac{nx(1-x)}{n-2k},\quad D=(x+d)^2+y^2,
$$

$$
\hat m=C-\frac{d(C-A)(x+d)}D,\qquad
\hat s^2=\left(\frac{d(C-A)}D\right)^2y^2.
$$

The count inequalities ensure $0<x<1$. The transformed location and
scale scores force $h/(x^2+y^2)=n(1-x)/(2y^2)$ and
$j/((x-1)^2+y^2)=nx/(2y^2)$, hence the displayed solution is the
only stationary point. [Cauchy.jointMLE](../../../lean/UnivariateML/Family/Cauchy.lean)
supplies attainment in this regime, so the interior maximizer must be
that point. Only rational and squared cuts remain. The equal-half case
and larger atoms require a separate classification.

## 3. Piecewise quadratic loss

For [Huber](../../../lean/UnivariateML/Family/Huber.lean) with fixed
positive cutoff ε, sort the data and propose a contiguous quadratic core
of size $m>0$, mean $a$ and sum of squared deviations $V$. Write $L,R$
for the two tails, $d=|R|-|L|$, and $T$ for the sum of absolute
deviations from $a$ over the tails. The clipped location score gives

$$
\mu=a+\epsilon\sigma d/m.
$$

Substitute into the scale score. The core's extra $m(\mu-a)^2$ cancels
the term $-\epsilon\sigma d(\mu-a)$ from the tails, leaving

$$
n\sigma^2-\epsilon T\sigma-V=0.
$$

For nonconstant data the positive root is unique. Membership in each
piece and comparisons with either public cut are affine tests in that
root. A knot can belong to two pieces. Count distinct solutions independently of
the number of successful splits.

An empty core requires equal tail counts. Let $T$ be the sum of the
upper half minus the sum of the lower half. The scale is $\epsilon T/n$
and the location interval runs from the lower median plus
$\epsilon\sigma$ to the upper median minus $\epsilon\sigma$, if ordered.
Equality gives a singleton. The inverse-coordinate concavity and interval
results are already in Lean. An exact implementation must retain the
whole maximizing interval. Estimating ε changes the problem.

## 4. Endpoints and sets of maximizers

Start with uniform and discrete uniform joint and each singly held fit.
The relevant free endpoints are observed extrema. A compatible zero
width gives a point mass for the discrete model and an unbounded
continuous likelihood. Pareto and power with known shape similarly
use the observed minimum and maximum respectively.

For continuous and discrete Laplace return the full median interval
or integer medians. Absolute deviation is constant across that set, so
one endpoint suffices to compute the common scale. For
[triangular with both endpoints held](../../../lean/UnivariateML/Family/Triangular.lean),
compare the rational likelihood products at candidate observations.
On [0,1] the sample {1/4, 3/4} gives two winning modes. These examples
motivate a portable representation of sets before adding more solvers.

## 5. Transfer the likelihood geometry

Inverse Weibull is the threshold-zero Fréchet model. Pareto III with a
held minimum uses log-logistic on **strictly positive exact excesses**.
Check endpoint observations separately. A rounded subtraction can erase
a distinction between two excesses.

For a larger transfer let $t=k(\log(x-\mu)-c)$ with $c$ log scale and
$k$ positive. A fixed pair $A,B>0$ gives the response

$$
\psi(t)=\frac{A e^t-B}{1+e^t}.
$$

This is the derivative of $(A+B)\log(1+e^t)-Bt$. It is strictly
increasing, with opposite signs at the two tails. The log likelihood
in precision and intercept is strictly concave for nonconstant data.
The [general rectangle theorem](../../../lean/UnivariateML/Generic/ScoreBracket.lean)
uses the location and spread scores without evaluating gamma
normalizers. In GB2 and F-Pareto use (shape1, shape3), in Burr and
Pareto IV use (shape1, 1), and in inverse Burr use (1, shape1).
Hold those shapes and any threshold. The reflection shortcut requires
equal A and B.

## 6. Boundary and competing-peak profiles

[Gompertz](../../../lean/UnivariateML/Family/J5Gompertz.lean) is a good
test of deciding an escape exactly before invoking transcendental bounds.
For nonconstant nonnegative data the sign of
$2(\sum x_i)^2-n\sum x_i^2$ selects a unique interior fit when
positive and the exponential boundary otherwise. Cancellation near
that boundary is the numerical challenge. Kumaraswamy has an
[existing interval pilot](../../../validation/rounding/check_kumar.py)
and needs portable bounds on nested logarithms and exponentials.
Joint Lomax needs a comparison of all stationary candidates and the
limiting model. A single local certificate cannot resolve
[issue 103](https://github.com/JonasMoss/univariateML/issues/103).

## New numerical checks in Lean

[ProfilePilotChecks](../../../validation/rounding/ProfilePilotChecks.lean)
exercises two distinct arguments.

* For the asymmetric logistic loss with shapes 2 and 1 on transformed data
  −1 and 1, the [checker](../../../lean/UnivariateML/Family/AsymmetricLogisticCheck.lean)
  encloses the location in [0.75, 0.765] and the precision in [1.33, 1.36].
  Swapping the shapes fails the same test. A separate theorem converts a
  sufficiently narrow rectangle into output words.
* For Gompertz, write $I$ for integrated exposure and $D=bI$.
  Differentiating $D$ gives the numerator
  $(b\sum x_i+n)D-nb\sum x_i e^{b x_i}$, equal to the profile
  score times $bD>0$. The [checker](../../../lean/UnivariateML/Family/GompertzCheck.lean)
  bounds the numerator at both endpoints using Taylor enclosures.
  The score decreases strictly and the initial hazard $n/I$ decreases,
  so one growth bracket controls both coefficients. On [1, 2] the
  nearest-even pair in hazard, growth order is
  `3fa781ce52e1adc1`, `40020719ad61e77d`. Changing either word by
  one ulp fails the check. The boundary sample [0, 1, 1, 4] fails the
  strict interior test.

## Reproduce the small experiments

Run in this directory with Python 3.11 and mpmath 1.3.0. Leave assertions
enabled. These checks exercise the mathematical reductions independently
of the package fitter.

```sh
python3 exact_cuts.py
python3 active_sets.py
```

* Student scale used 112 cases, with 104 strict decisions, two ties of
  opposite parity, one underflow, one overflow and four boundary outcomes.
* Birnbaum–Saunders gave 83 rounded pairs matching 110-digit bisection.
  This is a high-precision cross-check. On excesses (1,16) the exact
  comparison tests also give equality at shape 3/2 and scale 4.
* Three-level Cauchy gave exact zero in both rational scores on 3,885
  combinations of levels and counts.
* Huber used 1,724 nonconstant sample and cutoff combinations. Exact
  membership tests found 129 flat intervals, 30 singleton all-tail
  boundaries and 212 cases with overlapping splits. The last count
  overlaps the other categories. Score residuals at floating-point
  representatives were below $10^{-11}$.
