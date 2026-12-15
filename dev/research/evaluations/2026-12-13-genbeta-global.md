# Global likelihood for generalized beta at a fixed endpoint

2026-12-13 · [Guide](2026-12-13-genbeta-guide.md) ·
[Finite-sample classification](2026-11-25-genbeta-limits-math-report.md#1-held-endpoint-nonconstant-data)

## Model and assertions

In the [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
write $(p,q,a,b)$ for `shape1`, `shape2`, `shape3` and `scale`.
Throughout, $b$ is **held**. Use $Y=\log(b/X)>0$, rate $\lambda=pa$
and $f(t)=\log(1-e^{-t})$. The log Jacobian is common to all fits.
The density on this scale is
$$
 g(y)=\lambda e^{-\lambda y}
 \frac{\Gamma(q+p)}{\Gamma(q)\Gamma(1+p)}
 \exp\{(q-1)f(ay)\}.                                      \tag{1}
$$
Allow all three shapes free, or hold $q$ or $p$ fixed. With $p$ free
include the gamma face at $a=0$ of shape $q$ and rate $\lambda$, and at
$a=\infty$ include $c+\mathrm{Exp}(\lambda)$ for $c\ge0$ if $q$ is free,
only $c=0$ if $q$ is held. Use the full right-hand density at $c$.
There are no required faces if $p$ is held. These are the likelihood
comparisons for **nonconstant** data. The earlier classification also
discusses weak limits with atoms. A mixed law need not be included as
a maximizer of the original likelihood.

For iid samples from any such fixed truth the extended maximum exists
almost surely for $n\ge2$, equals the open-model supremum and can be
selected measurably. For $n\ge4$ the maximizing law is almost surely
unique. These claims allow duplicate representations of an exponential.
All competitors within $o(n)$ total log likelihood of truth or better
obey the following consistency conclusions.

* At a finite regular point the parameters converge to truth.
* At a gamma truth with $q_0\ne1$, $a\to0$ and $(\lambda,q)$ converge
  to the true rate and shape. See the [gamma proof](2026-12-13-genbeta-gamma.md).
* At a shifted exponential truth with $c_0>0$, $a\to\infty$,
  $\lambda\to\lambda_0$ and $(\log q)/a\to c_0$ on finite trials.
  Use the shift itself on the limiting face.
  See the [power proof](2026-12-13-genbeta-power.md).
* At unshifted exponential truth, $\lambda\to\lambda_0$. Along bounded
  powers $q\to1$. Along diverging powers $(\log q)_+/a\to0$ on finite
  trials and $c\to0$ on the face. In particular a fixed $q\ne1$
  forces divergence. With $p$ fixed, $a\to\lambda_0/p$.
  The [free-shape](2026-12-13-genbeta-ridge.md) and
  [fixed-shape](2026-12-13-genbeta-held.md) laws differ.

Here and below use almost sure convergence for almost sure slack and
convergence in probability for stochastic slack, by subsequence extraction.
All claims are for the mathematical maximum over the stated parameter set.

## Existence and almost sure uniqueness

Every listed face product is approachable. At the gamma face let
$a\downarrow0$ at fixed $\lambda,q$. At a positive shift let
$a\to\infty$, $q=e^{ac}/a$ at fixed rate, so even an observation at
$c$ has vanishing penalty. At shift zero keep $q$ fixed. These assertions
follow from (1) and the gamma ratio asymptotics. Products zero below
a positive shift are automatic by the exponential penalty.
The [escape classification](2026-11-25-genbeta-limits-math-report.md#1-held-endpoint-nonconstant-data)
shows that each maximizing sequence has a subsequence giving a finite
maximum or a listed face with the supremal value. Alternatively the bounds
below apply on fixed nonconstant data with the empirical minimum in
place of the left support point. Measurability follows by compact
exhaustions of the finite and gamma parameters, taking the first box
attaining the countable supremum if attained there, and comparing to the
explicit shifted-exponential optimum. Choose any measurable maximizer on
a compact box by the continuous maximum theorem.

For clarity the following argument deals with possible finite-sample
ties among these laws. On each compact parameter box the maximum log
likelihood is locally Lipschitz in the positive observations, by the
uniform data derivative bound there. Take a countable exhaustion in
each family. For a free shift the best exponential uses the sample
minimum and reciprocal mean excess. Its value is smooth on each strict
ordering of the sample. Include it in the comparisons, or the corresponding
smooth unshifted optimum when $q$ is held. Apply Rademacher's theorem
on these orderings to the maximum over every pair of boxes or optimized
face values, including identical pairs. The exceptional set is Lebesgue
null. At a tie of global winners the two smooth objectives touch a common
differentiable envelope, so have identical sample derivatives. Here use
fixed winning parameters in the boxes and the optimized value for the
shifted exponential. We can ignore the minimum. On the other observations
the derivatives are evaluations of
$$
 -\lambda+(q-1)\frac{a}{e^{ay}-1}
$$
or the version with $1/y$ replacing the fraction at the gamma,
or simply $-\lambda$ at the exponential.

Three distinct positive arguments suffice. For two positive powers,
clear the two denominators in the difference. The result is an exponential
polynomial with at most four terms of exponents $0,a,a',a+a'$,
vanishing also at zero. Unless identically zero it has at most three
distinct real roots by repeated division by the lowest exponential
and Rolle's theorem. For one gamma and one positive power the result is
a linear polynomial plus $e^{ay}$ times a linear polynomial, also
zero at zero. Its second derivative has at most one root unless
identically zero, giving the same conclusion. The remaining comparisons
are immediate (a constant is obtained by setting $q=1$).
Identical derivatives identify $\lambda$ at infinity, $q-1$ by the
residue at zero and, if nonzero, $a$ by the constant term there.
A positive shift cannot tie a full-support law with identical derivative
since it strictly increases its exponential log likelihood by
$n\lambda\min Y_i$. Thus the law is unique. This argument asserts
almost sure uniqueness for samples with a joint density, leaving
exceptional data and all ties of equivalent parameterizations intact.

## Confinement and consistency

Let $P_n$ denote the empirical measure and $P$ the true law. Work on
the strong-law event for the integrable quantities below. All stated
truths have finite positive moments of every order and integrable
$|\log Y|^k$ for each finite $k$. Also $P_n\log g_0\to P\log g_0$
for the true density. Let $\mu=PY$, $c_0$ the left support point,
and $m_n=\min_i Y_i\to c_0$.

### Bounded powers

Write $h_a(y)=\log((1-e^{-ay})/a)$ with $h_0(y)=\log y$.
On each compact power interval including zero,
$\log y-ay\le h_a(y)\le\log y$. Thus $P_n h_a\to P h_a$
uniformly by monotonicity, a finite partition and continuity.
The normalized log likelihood per observation is
$$
 -\lambda P_nY+(q-1)P_n h_a
 -\log\int_0^\infty e^{-\lambda y+(q-1)h_a(y)}\,dy.            \tag{2}
$$
This includes the gamma case. Along any sequence $a\to a_*<\infty$
and $\lambda+q\to\infty$, pass to a subsequence with
$\lambda/(\lambda+q)\to v$. The function $-vy+(1-v)h_{a_*}(y)$
is nonconstant on the support, by strict concavity of $h_{a_*}$
or linearity when $v=1$. Some compact subinterval of $(0,\infty)$
has this function strictly above its expectation throughout.
Restricting the normalizer integral there and dividing (2) by
$\lambda+q$ gives strictly negative limsup. For fixed nonconstant
data, strict concavity ensures an interval above the empirical mean
even if all observed function values coincide.

With $\lambda,q$ bounded, approach to $q=0$ or $\lambda=0$ makes the
normalizer diverge by Fatou, at zero or infinity respectively.
Otherwise take positive limiting parameters. The integral is continuous
by domination (near zero use $h_a(y)=\log y+O(y)$ and at infinity use
a positive lower bound on $\lambda$ and $h_a(y)\ge h_a(1)$ for $y\ge1$).
Hence the limiting criterion is the population log likelihood, strictly
below truth unless the laws agree by relative entropy. The preceding
identification argument gives precisely the bounded-power conclusions,
including when $p$ is held.

### Diverging powers

Set $r=-P_n f(aY)$, $\bar y=P_nY$. Along **any** $a\to\infty$,
$r\to0$ by domination by $-f(AY)$ at fixed $A$, the LLN and then
$A\to\infty$. Also $-(\log r)/a\to c_0$. For the upper limit use a
positive fraction of observations below $c_0+\epsilon$ and
$-f(t)\ge e^{-t}$. For the lower limit use $r\to0$ if $c_0=0$
and $r\le 2e^{-ac_0}$ eventually otherwise.

Use the [uniform elimination bound](2026-11-25-genbeta-limits-math-report.md#1-held-endpoint-nonconstant-data).
Indeed $\psi(x)\le\log x$ by Jensen applied to a gamma variable.
Integrating from $q$ to $q+p$ and maximizing $p\log(q+p)-qr$
gives the following upper bound for (1) in average log units,
$$
 \log\lambda+r+
 p\log p-p-\log\Gamma(1+p)
 -\lambda\left(\bar y+\frac{\log r-r}{a}\right).
$$
The middle three terms involving $p$ have sum bounded above on
$(0,\infty)$ by Stirling and continuity and tend to zero as $p\to0$.
The parentheses tend to $\mu-c_0>0$. Thus competitive $\lambda$
remain compact in $(0,\infty)$, ruling out fixed $p$. For
$\lambda\to\lambda_*$ the upper limit is at most
$\log\lambda_*-\lambda_*(\mu-c_0)$, the population log likelihood
of $c_0+\mathrm{Exp}(\lambda_*)$. The same bound applies directly
to shifted-exponential trials since any feasible shift is at most $m_n$.
Again equality with truth requires that law and rate.

To recover the shift along finite competitors, when $q$ remains bounded
the log gamma ratio in (1) is bounded above by
$p\log(q+p)-\log\Gamma(1+p)$ with limsup at most zero, and the data
correction is at most $r$. This excludes $c_0>0$. When $q\to\infty$,
the log ratio is $p\log q+o(1)$ by the digamma asymptotic. Put $D=qr$.
Relative to the limiting exponential comparison the remaining terms are
$p\log D-D+o(1)$. On $D\ge1$ they are bounded above by
$-(1-p)D+o(1)$. On $D<1$ both main terms are nonpositive. Competition
therefore forces $D\to0$ and $\log D/a\to0$, as required.
The identical large-power argument for fixed data uses $\min y_i$
in place of $c_0$.

## Regular interiors

The global result upgrades the existing local analysis for the three
held-endpoint masks considered here at regular finite truths. If $q\ne1$,
the scores in $(\lambda,q,a)$ are, up to constants,
$-y,f(ay),(q-1)y/(e^{ay}-1)$. Their linear independence modulo constants
follows first at infinity and then at zero. In a compact interior box
log derivatives through order three have an envelope $C(1+y+|\log y|)$
by (1) and the removable singularity of $\log((1-e^{-t})/t)$ at zero.
The density has uniform exponential tails and is bounded by $Cy^{q_{\min}-1}$
near zero. Differentiating normalization twice gives centered scores and
expected Hessian minus their covariance. Use the corresponding full-rank
restriction for held $q$ or held $p$. When only $p$ is held and $q=1$,
the remaining scores are $-py$ and $f(ay)$ up to constants, still independent.
Thus the uniform local Hessian LLN, global consistency and the score CLT
give eventual finite attainment and the joint root-$n$ Gaussian limit
with inverse free-coordinate information. Apply the smooth inverse
$p=\lambda/a$ when reporting that coefficient. The [Lean proof added on 15 December](../asymptotics-coverage/pointwise-tools.md#regular-coordinate-fits)
gives attainment and uniqueness with probability tending to one and the
same Gaussian limit for all three regular masks. It uses four slopes
for the full-rank case and a separate confinement argument with $p$ held.
The stronger almost sure eventual statement here remains written.
