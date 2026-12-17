# Double Pareto at Pareto and power truth

Written proof, 13 December 2026. This covers the four moving-endpoint
rows for the [double Pareto](../../../univariateML-cpp/include/cppunivariate/distributions/dblpareto/README.md)
at one-sided truth. The [joint estimator law](../../lean/Asymptotics/Families/DPKnotDecision.lean)
is formalized for the closed knot profiles. The theorem `face_law` uses
the original observations, with sample size $N=n+1$. Theorems
`iid_agree` and `any_iid_law` apply to the standardized signed log sample.
[Profile identities](../../lean/Asymptotics/Families/DPKnotProfile.lean)
connect the scores to the finite likelihood at each knot. The reduction
to knots is separate. At an opposite-face win the surviving rate ratio
has a fallback of one, an event of vanishing probability.
The raw-scale conversion and positivity at each later rank below remain
written arguments.

**Result.** Two sums of independent exponential spacings determine the
winning sample knot. The same random knot wins whether the surviving
rate is known or fitted, with probability tending to one for fits to
the same data. The first knot gives an unattained one-sided supremum.
The second knot has limiting probability zero. Every subsequent fixed
knot has positive limiting probability and gives a finite fit.

## Orientation and estimator

Let $b_0>0$ be the true endpoint, $b$ the fitted public scale,
$\alpha$ the left log rate and $\beta$ the right log rate. Write
$\lambda>0$ for the true surviving rate. In the table $a$ denotes the
rate that goes to infinity at the true face and $r$ the surviving rate,
both **in the original parameterization**. Any held rate is fixed at
$\lambda$. Scale is always free.

| Truth | Held | Sign $s$ | $a$ | $r$ | Knot order in the raw sample |
|---|---|---:|---|---|---|
| Pareto, atlas 1 | none | $+1$ | $\alpha$ | $\beta$ | increasing |
| Pareto, atlas 1 | right rate | $+1$ | $\alpha$ | $\beta$ | increasing |
| Power, atlas 2 | none | $-1$ | $\beta$ | $\alpha$ | decreasing |
| Power, atlas 2 | left rate | $-1$ | $\beta$ | $\alpha$ | decreasing |

For iid observations $X_i$ from the indicated law set
$$
 Y_i=s\lambda\log(X_i/b_0),\quad h=s\lambda\log(b/b_0),\quad
 u=a/\lambda,\quad v=r/\lambda .
$$
Then $Y_i$ are standard exponentials. In particular, the power row uses
$\Pr(X\le x)=(x/b_0)^\lambda$ for $0<x\le b_0$. After dropping a
data-dependent constant, the total log likelihood is
$$
 \ell=n\log\frac{uv}{u+v}-uL-vR,\qquad
 L=\sum_i(h-Y_i)_+,\qquad R=\sum_i(Y_i-h)_+ .                  \tag{1}
$$
Here $v=1$ if held. We use sums for $L,R$ throughout.

Use the exact global comparison in the [existence proof](2026-11-25-dblpareto-math-report.md#all-eight-masks).
For $n\ge2$ the observations are distinct almost surely. The candidate
kinks are $h=Y_{(m+1)}$, $0\le m\le n-1$, ordered on this signed axis.
Take the closed profile, with infinite free rates allowed at zero
corresponding distance. The endpoint contact value is the supremum
along the diverging-rate path. A winning face alone supplies no finite
MLE. The matching face $u=\infty$ is optimized at $m=0$. The opposite
face $v=\infty$ can compete only when $v$ is free, at $m=n-1$.
Select any measurable maximizing knot, for example the first in case
of ties. Write $\widehat m$ for its index and $\ell_0$ for the matching
face value, optimizing its surviving rate when free.

## Joint law

Let $E_0,E_1,\ldots$ be independent standard exponentials. Define
$$
 B_m=\sum_{k=1}^m E_k,\qquad
 A_m=\sum_{k=1}^m k E_k,\qquad
 D_m=B_m-2\sqrt{A_m},\qquad
 M=\arg\max_{m\ge0} D_m.                                      \tag{2}
$$
Empty sums give $D_0=0$. Almost surely $M$ exists and is unique.
For either mask on either side,
$$
 \left(\widehat m,\ n s\lambda\log(\widehat b/b_0),
        \frac{n\lambda}{\widehat a},
        \sup\ell-\ell_0\right)
 \ \Longrightarrow
 \left(M,\ E_0+B_M,\ \sqrt{A_M},\ D_M\right).                  \tag{3}
$$
An infinite rate has inverse zero. In raw units the scale limit is
$n(\widehat b-b_0)\Rightarrow s b_0(E_0+B_M)/\lambda$.
When the surviving rate is free, append
$$
 \sqrt n(\widehat r/\lambda-1)\Rightarrow G,\qquad
 G\sim N(0,1)
$$
independently of the entire sequence in (2) and of $E_0$.
Use any finite fallback for this last statistic on the opposite face,
whose probability tends to zero. With both masks fitted to the same
data the limits in (3) are shared.

For the gain over the true law, write $\ell_{\rm true}=-\sum_i Y_i$
with the same additive constant removed as in (1). Then jointly
$$
 \sup\ell-\ell_{\rm true}\ \Rightarrow
 E_0+D_M+
 \begin{cases}
  G^2/2,& r\text{ free},\\
  0,& r\text{ held}.
 \end{cases}
$$

The probability of a tie tends to zero. The indicators of a matching
face and a finite MLE converge jointly to $\mathbf1_{\{M=0\}}$ and
$\mathbf1_{\{M>0\}}$, respectively. Both events have positive
probability. Conditional limits follow by restricting the display to
the corresponding event. In particular, on a finite win
$\widehat a/(n\lambda)\Rightarrow 1/\sqrt{A_M}$, while on the matching
face the signed endpoint error retains the unselected first-arrival
law $E_0$. Selection is independent of that first arrival. The endpoint
error itself also includes $B_M$ on a finite win.

## Proof

### 1. Exact profiles and a common coupling

At any knot put $Q=(\sqrt L+\sqrt R)^2$. If both rates are free then
$$
 \widehat u^{-1}=\frac{L+\sqrt{LR}}n,\qquad
 \widehat v^{-1}=\frac{R+\sqrt{LR}}n,\qquad
 \ell_F=-n-n\log(Q/n).                                      \tag{4}
$$
If $v=1$ is held, write $x=1/\widehat u$. The corresponding formulas are
$$
 \frac{x^2}{1+x}=L/n,\qquad x\ge0,\qquad
 \ell_H=-R-n\left(\log(1+x)+\frac{x}{1+x}\right).             \tag{5}
$$
These follow from the conditional rate equations in (1), with their
continuous profile values at zero distances. They give the exhaustive
comparison because profiling over at least one free rate makes the
profile strictly convex inside each sample gap, and it improves toward
the range from outside.

Use the same spacings from (2) for every sample size by setting
$$
 Y_{(m+1)}=\frac{E_0}{n}+\sum_{k=1}^m\frac{E_k}{n-k}.
$$
This is the exponential order-statistic representation, obtained by
taking the minimum and applying memorylessness to the remaining
observations successively. Only the law at each $n$ is needed.
The gap at step $k$ contributes $k$ copies to the left distance sum
if $k\le m$, and $n-k$ copies to the right sum if $k>m$. Thus
$$
 L_m=\sum_{k=1}^m\frac{kE_k}{n-k},\qquad
 R_m=\sum_{k=m+1}^{n-1} E_k=R_0-B_m,\qquad R_0=B_{n-1}.        \tag{6}
$$
For fixed $m$, almost surely $nL_m\to A_m$, $R_m/n\to1$ and
$nY_{(m+1)}\to E_0+B_m$. Hence
$$
 Q_m-Q_0=L_m+2\sqrt{L_mR_m}-B_m\longrightarrow -D_m .
$$
Since $Q_0/n\to1$, (4) gives $\ell_F(m)-\ell_F(0)\to D_m$.
In (5), $nx=\sqrt{nL_m(1+x)}\to\sqrt{A_m}$, giving the same
gain limit. Both formulas imply $n/\widehat u\to\sqrt{A_m}$
at the fixed knot.

### 2. No distant knot can win

Work on the probability-one event where $B_m/m\to1$. Summation by
parts gives $A_m=mB_m-\sum_{k=1}^{m-1}B_k$, hence $A_m/m^2\to1/2$.
Thus $D_m/m\to1-\sqrt2<0$. To exclude ties with an earlier index,
condition on the spacings through $m-1$. As a function of $E_m>0$,
$D_m$ is strictly convex and takes a specified value at most twice.
Countably many comparisons show that $M$ is unique almost surely.

It remains to rule out winning sample indices $m=m_n\to\infty$.
Along a subsequence let $m/n\to\rho\in[0,1]$.

* If $\rho=0$, the bounds $A_m/n\le L_m\le A_m/(n-m)$ give
  $nL_m/m^2\to1/2$, while $R_m/n\to1$. Thus
  $(Q_m-Q_0)/m\to\sqrt2-1>0$. For the held-rate fit $x\to0$ and
  $nx/m\to1/\sqrt2$, so $(\ell_H(m)-\ell_H(0))/m\to1-\sqrt2<0$.
* If $0<\rho<1$, (6) gives
  $R_m/n\to1-\rho$ and
  $L_m/n\to\int_0^\rho u/(1-u)\,du=-\log(1-\rho)-\rho$.
  Indeed $\max_{k\le n}|B_k-k|/n\to0$ by the strong law, so summation
  by parts against the bounded increasing weights $k/(n-k)$ up to $m$
  reduces the second limit to a Riemann sum. Put $y=-\log(1-\rho)>0$.
  Then
  $$
   Q_m/n\to\left(\sqrt{y-1+e^{-y}}+e^{-y/2}\right)^2>1
  $$
  because $y-2+2e^{-y/2}>0$ by differentiation.
* If $\rho=1$, monotonicity of $L_m$ and the preceding integral
  at every fixed fraction below one imply $L_m/n\to\infty$.

In the last two cases the free profile per observation has limsup
strictly less than $-1$, by (4). It bounds the held profile above.
Both profiles at zero divided by $n$ tend to $-1$. This excludes every
diverging sequence of competitive indices for either mask, including
the opposite face. Hence all maximizing indices are eventually bounded
on this coupling. Fixed-index convergence and the unique maximum of
(2) now force both profiles to have the same sole winning index $M$
eventually. This proves (3) and the selection assertions apart from
the positive probabilities below.

### 3. Surviving rate

At the selected knot in (4), $R_M=R_0-B_M$ and
$\sqrt{L_MR_M}\to\sqrt{A_M}$ almost surely on the coupling.
Consequently
$$
 \sqrt n(\widehat v-1)=-\frac{R_0-n}{\sqrt n}+o_p(1).
$$
The centered sum has the usual Gaussian limit jointly independent
of any fixed initial block of the $E_k$, since deleting that block
costs $o_p(1)$ after scaling and leaves an independent sum.
The edge variables can be approximated by maximizing only through
a fixed $K$, with error probability at most $\Pr(M>K)\to0$.
This proves the claimed joint independence. The scale conversion
uses $\widehat b=b_0\exp(s\widehat h/\lambda)$.

Finally $\sum_i Y_i=E_0+R_0$ by the spacing representation. The
matching face with held rate gains exactly $E_0$ over the true law.
Freeing the surviving rate on that face gains an additional
$R_0-n-n\log(R_0/n)=(R_0-n)^2/(2n)+o_p(1)$, proving the stated
gain formula with the same Gaussian as in the rate limit.

### 4. Which ranks occur

For $m\ge1$ the sign of $D_m-D_{m-1}$ is the sign of
$\sqrt{A_m}+\sqrt{A_{m-1}}-2m$, by rationalizing the difference.
Comparing a positive winning index with both neighbors therefore gives
$$
 M<\sqrt{A_M}<M+1\qquad(M>0).
$$
For $M=1$ a gain over index zero would require $\sqrt{A_1}>2$.
This rules out that index.

Fix $1<c<2$. With positive probability $B_j\le cj$ for every $j$.
Indeed the walk with increments $E_k-c$ has negative drift, hence
almost surely finite supremum. A sufficiently long initial run with
all $E_k<c/2$ supplies enough margin that the independent future
supremum stays within it with positive probability. On this event put
$b=B_j$. Then
$$
 A_j=\sum_{i=0}^{j-1}(b-B_i)
 \ \ge\ \sum_{i=0}^{j-1}(b-ci)_+
 \ \ge\ \frac{b^2}{2c}+\frac b2 .                           \tag{7}
$$
The last inequality is the trapezoidal upper bound on the integral
of the convex function $(b-cx)_+$ over $[0,j]$, with its endpoint
correction. It implies $D_j<0$ for every $j>0$, so $M=0$ has
positive probability.

For any fixed $m\ge2$, first take $m<\sqrt{E_1}<m+1/4$ and take
$E_2,\ldots,E_m$ positive and small enough that
$\sqrt{A_m}<m+1/2$. This event has positive probability. The first
gain is positive and all gains through $m$ strictly increase by the
neighbor test. Independently impose the preceding walk bound on the
spacings after $m$. For their first $j$ terms let $b=B_{m+j}-B_m$.
By (7),
$$
 A_{m+j}\ge A_m+mb+\frac{b^2}{2c}+\frac b2
           > (\sqrt{A_m}+b/2)^2 .
$$
Thus every later gain is strictly smaller than $D_m$. This proves
$\Pr(M=m)>0$ for all $m\ge2$.

### Truncating the limiting comparison

For any nonnegative integer $K$,
$$
 \Pr(M>K)\le (2/e)^{K+1}.
$$
Indeed $M=m>0$ forces $B_m>2\sqrt{A_m}>2m$ by the gain over
zero and the neighbor comparison. Since $\mathbb E\exp(E_1/2)=2$,
$\exp(B_j/2-j\log 2)$ is a nonnegative martingale starting at one.
If $M>K$ it crosses $(e/2)^{K+1}$.
The maximal inequality on each finite horizon and passage to the
limit give the bound. At $K=100$ it is less than $4\cdot10^{-14}$.
This controls truncation of the limiting random optimization only.
It gives no finite-sample approximation error or floating-point
certificate.
