# Growing CMB with free odds and dispersion

[Law inventory](README.md) · [Count closures](counts.md#unbounded-ideal-size) ·
[Held odds](cmb-held.md)

This is a written result for iid counts and the ideal **unbounded**
integer size $D$ of the Conway–Maxwell–binomial model. The
[dossier](../../../univariateML-cpp/include/cppunivariate/distributions/cmb/README.md)
caps size at $10^7$. Each truth here has infinite support. With a fixed
cap the sample eventually exceeds it almost surely.

Let $w=p/(1-p)$, $b=\log w+\nu\log D$, $t=1/D$, and define
$$
 F(k)=\log(k!),\quad H(k)=k(k-1)/2,\quad
 A_D(k)=-\sum_{j=0}^{k-1}\log(1-j/D).
$$
For $k\le D$ the unnormalized log masses are
$$
 bk-\nu(F(k)+A_D(k)).
$$
At $D=\infty$ set $t=A_\infty=0$. These are CMP laws for $\nu>0$
and geometric laws for $\nu=0,b<0$. At finite $D$ the dispersion
can have either sign. The free odds make $b$ unrestricted. Use the
likelihood of the actual masses at every included boundary. Let
$M=\max_i X_i$ and let $L$ denote total log likelihood.

## Result

Take as truth the infinite-size law with $b=b_0$, $\nu=\nu_0$.
The following limits apply to **every** measurable global maximizing
choice in the closure. Define statistics arbitrarily on exceptional
events of vanishing probability.

* **Positive dispersion.** In coordinates $(b,\nu,t)$ take
  $T=(X,-F(X),-\nu_0 H(X))$, $I=\operatorname{Cov}_0(T)$ and
  $G\sim N(0,I)$. Then
  $$
    \sqrt n(\hat b-b_0,\hat\nu-\nu_0,1/\widehat D)
    \ \Rightarrow\ V=\arg\max_{v_t\ge0}
       \{G^\top v-v^\top I v/2\}.
  $$
  Put $a=(b,\nu)$, $R=G_t-I_{ta}I_{aa}^{-1}G_a$ and
  $J=I_{tt}-I_{ta}I_{aa}^{-1}I_{at}$. Then $V_t=R_+/J$.
  Jointly, the indicator of selecting the infinite design tends to
  $\mathbf1_{\{R<0\}}$, and twice the gain over the best infinite
  design tends to $R_+^2/J$. Thus the ordinary supremum is unattained
  with limiting probability one half. On finite selection,
  $\widehat D/\sqrt n$ and $n^{\nu_0/2}\hat w$ have conditional limits
  $1/V_t$ and $e^{b_0}V_t^{\nu_0}$ given $R>0$. Dropping the second
  score and coordinate gives the same result with positive dispersion
  held, consistent with the
  [existing fixed-dispersion result](../../lean/Asymptotics/Families/CMBGrowingLimit.lean).
* **Geometric truth.** Write $\lambda=e^{b_0}<1$ and $\nu_0=0$.
  With probability tending to one the unique maximum has
  $\widehat D=M$ and finite coefficients. For $T=(X,-F(X))$,
  $I=\operatorname{Cov}_0(T)$, $G\sim N(0,I)$,
  $$
    \sqrt n(\hat b-b_0,\hat\nu)\Rightarrow V=I^{-1}G,\qquad
    \frac{\sqrt n}{\log M}(\log\hat w-b_0)\Rightarrow -V_\nu .
  $$
  The fitted dispersion can have either sign with equal limiting
  probabilities. Jointly the gain over the specified truth satisfies
  $$
   L_{\max}-L_{\rm true}
      =-n\log(1-\lambda^{M+1})+\tfrac12 G_n^\top I^{-1}G_n+o_P(1),
   \qquad G_n=n^{-1/2}\sum_i(T_i-E_0T).
  $$
  The first term retains the phase of the integer maximum. Specifically
  for $m_n=\lfloor\log_{1/\lambda}n\rfloor$ on any subsequence where
  $n\lambda^{m_n}\to c$, one has
  $$
    (M-m_n,G_n)\Rightarrow (K,G),\qquad
    P(K\le j)=\exp(-c\lambda^{j+1}),\quad j\in\mathbb Z,
  $$
  with independence. The first gain term then tends to $c\lambda^{K+1}$.
  In the joint statement $V$ uses this same $G$.

## Confinement by the first two ratios

Both truths have finite entropy and exponential tails. By the
[countable likelihood argument](levy.md#counts), almost surely every
fit at least as good as truth, or within $o(n)$ of it from below,
converges in total variation to truth. This is simultaneous by
the empirical relative entropy bound. Consequently $D\ge M\to\infty$
and only ordinary full-support trials on $0,\ldots,D$ or the
infinite-size CMP and geometric laws are competitive. Indeed all
other boundary laws in the [classification](counts.md) miss at
least one of the first three cells eventually observed. For $D\ge2$
the first two consecutive mass ratios are
$$
 e^b,\qquad e^b((1-1/D)/2)^\nu .
$$
Thus $b\to b_0$, $\nu\to\nu_0$. The same conclusion holds for
sequences from the ordinary model. Its supremum dominates every
closure likelihood by coordinatewise convergence on the sample.
This argument also applies with fixed compatible odds.

## Positive dispersion and the design mesh

Near $\nu_0>0$ all normalizing sums are dominated by
$\sum_k e^{Ck}/(k!)^{\nu_0/2}$. Compactify the design by including
$t=0$ with the CMP density. On a small compact box in $(b,\nu)$
the likelihood is continuous on this closed design set for $D\ge M$,
so confinement gives attainment eventually almost surely. A countable
compact exhaustion or the first maximizing design in an enumeration
and strict concavity at each design give measurable choices. Strict
concavity follows since the first three cells distinguish the two
sufficient statistics. The same reasoning gives the face optimum.

To control even extremely large competing designs, define
$B(k)=\sum_{j<k}j^2/2$ and an auxiliary family on all counts with
$A_D$ replaced by $tH+t^2B$. For $k\le D$,
$$
 0\le A_D(k)-tH(k)-t^2B(k)\le C t^3 k^4 .
$$
For $k\le D/2$ use the logarithm series. For larger $k$ use
$A_D(k)\le D\int_0^{k/D}-\log(1-x)\,dx\le k^2/D$
by the increasing integrand and $\log(1-u)\le-u$.
The auxiliary and actual log normalizers differ by at most $C't^3$
uniformly. Use the same bound on the summands by the Lipschitz
property of $e^{-x}$ for $x\ge0$, sum against the factorial envelope,
and bound its omitted tail beyond $D$ by a third moment divided by
$D^3$. Both normalizers are at least one. Thus uniformly for all
feasible $t$ in the box,
$$
 |L-L_{\rm aux}|\le O_P(1)\,n t^3 .                              \tag{1}
$$
There is equality of the likelihoods at zero.

The auxiliary log likelihood has three derivatives from the right
with integrable polynomial bounds, including the normalizer by the
same factorial envelope. Its score at truth is $T-E_0T$, and its
expected Hessian is $-I$. The covariance is positive definite since
the three functions are independent modulo constants by their
different growth orders. On shrinking neighborhoods the Hessian
divided by $n$ converges uniformly to $-I$ by the LLN and the third
derivative bound. Confinement, (1) and the quadratic upper bound
$O_P(\sqrt n)\|d\|-c n\|d\|^2$ in displacement $d$ now give
root-$n$ tightness. The cubic error is absorbed into the negative
quadratic. On bounded root-$n$ windows the auxiliary quadratic
expansion has uniform $o_P(1)$ error also for the true likelihood.

Every fixed $v_t>0$ is approximable by taking the nearest integer to
$\sqrt n/v_t$ as design, since $M=O_P(\log n)$. Zero itself is
available. Strict quadratic separation gives the projected limit
and the gain on comparing with the restricted quadratic. For the
exact decision, let $\tilde a$ maximize at $t=0$. Its normalized
auxiliary inward score is the sample version of $R$ plus $o_P(1)$
by Taylor expansion of the nuisance score. If this score is negative,
the tangent inequality at $(\tilde a,0)$ and the negative Hessian
bound penalize every positive $t$ by at least $c n t^2$ locally.
This dominates (1) uniformly on shrinking neighborhoods. If the
normalized score exceeds any fixed positive margin, the quadratic
gain is strictly positive with probability tending to one on that
event. Let the margin decrease to zero. The nondegenerate score
limit has no atom there. This proves the joint decision, and
$\log w=b-\nu\log D$ gives the two original-scale statements.

## Geometric truth and the random support

Here the inverse-design score vanishes. Conditioning a trial on
$X\le M$ bounds its likelihood from above and avoids any assumption
that a small **negative** dispersion gives globally controlled tails
at arbitrarily large designs.

For $D\ge M$ including infinity, use the two-vector
$T_D=(k,-F(k)-A_D(k))$ on $0,\ldots,M$. Write $L_D^c$ for the
conditional log likelihood. We allow all nearby $(b,\nu)$ in this
finite exponential family for an upper bound, even at $D=\infty$.
At $\theta_0=(b_0,0)$ it has the same truncated geometric base
for every design. Uniformly over $D\ge M$,
$$
 n^{-1/2}\nabla L_D^c(\theta_0)=G_n+o_P(1),\qquad
 -n^{-1}\nabla^2 L_D^c(\theta_0)=I+o_P(1).                     \tag{2}
$$
To see the score assertion write $p_k=(1-\lambda)\lambda^k$
and $N_k$ for observed frequencies in **counts**. Then
$$
 E\sum_k k^2|N_k-np_k|/\sqrt n\le\sum_k k^2\sqrt{p_k}<\infty .
$$
Since $A_D(k)\le k^2/D$ on the observed range, the corresponding
centered contribution is $O_P(1/M)$. Replacing full by truncated
centering costs $O_P(\sqrt n(1+M^2)\lambda^{M+1})=o_P(1)$,
including the centering correction to $A_D$. Here
$P(M\le j)=(1-\lambda^{j+1})^n$ implies $M-m_n=O_P(1)$ and
$n\lambda^{M+1}$ and its reciprocal are tight. Geometric domination
gives the covariance assertion, using $A_D(k)\le k$ and convergence
at each fixed $k$. Positive definiteness follows from cells 0, 1, 2.

On any bounded root-$n$ window the conditional tilt on $0,\ldots,M$
is uniformly $o_P(1)$ in log units since $M=O_P(\log n)$.
Thus (2) holds there for the Hessian as well. Consequently
$$
 L_D^c(\theta_0+v/\sqrt n)-L_D^c(\theta_0)
   =v^\top G_n-v^\top I v/2+o_P(1)                             \tag{3}
$$
uniformly in design and bounded $v$. On a sufficiently large fixed
sphere the gain is negative with arbitrarily high probability.
By concavity on the full finite conditional family this excludes
all exterior points from competition with the common base. That
base is feasible at $D=M$ without a conditioning penalty.

For $D>M$ the missing penalty is decisive. Uniformly on such a
bounded window the weight at $M+1$ is
$\lambda^{M+1}(1+o_P(1))$ and the sum through $M$ is
$(1-\lambda)^{-1}+o_P(1)$. Therefore
$$
 L_D^c-L_D\ \ge\
 n\log(1+(1-\lambda+o_P(1))\lambda^{M+1}).
$$
The right side is bounded away from zero in probability in the
sense of a tight reciprocal. By (3) the largest conditional gain
at any design exceeds the attainable gain at $D=M$ by at most
$o_P(1)$ uniformly. This proves the exact size decision even against
the infinite faces. At $M$ the conditional likelihood is the actual
one and strict concavity on the localized ball gives a unique finite
optimum. The score expansion proves the joint Gaussian law and value.

Finally, given $M\le m_n+j$ the observations are iid geometric
truncated at $m_n+j$. Their centered score mean changes by
$o(n^{-1/2})$ by the same tail bound, covariance converges and
third moments are bounded. The triangular CLT therefore gives the
same Gaussian limit conditionally for every fixed $j$. Multiplying
by the exact maximum probability proves joint convergence and
independence of the integer limit. The gain and odds formulas follow
by substitution.
