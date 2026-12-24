# Regular submodels at a single truth

This is a mathematical result on paper. The [Lean pointwise theorem](README.md)
and [efficiency result](efficiency.md) already give a useful stronger-hypothesis
version. The one-sided proof and dense-direction variant below are separate.

The [one-sided extension](one-sided.md) weakens the radial bound and absorbs a population correction in the rate proof.

## Application theorem

Let $X_1,\ldots,X_n$ be IID from $P=p\,d\mu$. Fit a family of specified
finite nonnegative density versions $q_h$, each integrating to one, with
$q_0=p$. The fit set $D\subseteq\mathbb R^k$ contains a ball about zero.
Use zero as the true increment and write
$$
 S=\{p>0\},\quad a_h=2(\sqrt{q_h/p}-1)\text{ on }S,\qquad
 L_n(h)=\sum_i\log(q_h(X_i)/p(X_i)).
$$
Set $\log 0=-\infty$. Work on the probability-one event of sampling in $S$.
Use standard Borel data, Borel $D$ and jointly Borel versions, with completed
probabilities or outer bounds for suprema. All local assumptions concern
only the fitted branch. Other competitors can use arbitrary labels if
the exterior comparison below includes them.

**Local checks.** On some ball about zero require

1. For $P$-almost every $x$, $a_h(x)=h^\top s(x)+o_x(\|h\|)$ as
   $h\to0$, with measurable $s$. The matrix $I=Pss^\top$ is positive definite.
2. Simultaneously on that ball, $|a_h|\le \|h\|F$ on a common full
   $P$-measure set, with $PF^2<\infty$.
3. The class $\{\sqrt{q_h}|_S\}$ there is VC-subgraph of finite dimension.
4. $Q_{tv}(S^c)=o(t^2)$ as $t\downarrow0$ for each $v$ in a fixed
   countable dense subset of $\mathbb R^k$ containing zero. Common support
   gives this for free. No envelope off $S$ is required.

**Localization and fit.** For some sufficiently small fixed $b>0$ assume
there is $\eta>0$ such that with probability tending to one
$$
 \sup_{h\in D,\ \|h\|>b} L_n(h)\le-\eta .
$$
Here $b$ can be any radius at most the local coercivity radius constructed
below. Separation for every fixed radius suffices. Only a fixed loss in
**total** log likelihood is needed. For an exact fit strict negativity suffices.
A measurable fit is feasible with probability tending to one and loses
$o_P(1)$ in total log likelihood against all trials in $D$.

**Conclusion.** With $Z_n=n^{-1/2}\sum_i s(X_i)\Rightarrow N(0,I)$,
$$
 \boxed{\sqrt n\,\hat h_n=I^{-1}Z_n+o_P(1)},\qquad
 2L_n(\hat h_n)=Z_n^\top I^{-1}Z_n+o_P(1)\Rightarrow\chi^2_k .
$$
The covariance of the limiting parameter law is $I^{-1}$. All conclusions
are pointwise. The theorem assumes a fit. If sample likelihood is upper
semicontinuous on the closed local ball almost surely, it attains its
maximum there. Exterior exclusion makes that maximum global with probability
tending to one. Joint Borel measurability and compact sections then allow
measurable selection on the patch, with fallback on failure.

## What a parent has to supply

A parent is optional. One can borrow any subset of the checks independently.
For a representation $q_h=p_{f(h)}$, let $f(0)=\theta_0$. Equality of
actual log likelihood ratios on one common sampling event suffices after
a data transformation with verified law. All comparisons are on the
restricted fitted set.

* **Exterior.** A uniform parent exclusion for trials Hellinger distance
  at least $\rho$ from truth suffices if $\inf_{\|h\|>b}H(P,Q_h)\ge\rho>0$.
  Alternatively, confine competitive parent trials to a compact set and
  exclude compact subsets away from the parent truth. A recovery map on
  the child image continuous at that truth is then sufficient. Indeed
  every image trial near truth must have $\|h\|\le b$, and the compact
  remainder outside a suitable open neighborhood is separated. One can
  instead verify exterior exclusion on the child alone. If consistency
  is known, discard this entire check.
* **Complexity.** A VC bound on any class containing the local restricted
  roots suffices. Restriction, fixed data composition and multiplication
  by a fixed positive function preserve the bound. No complexity bound
  on distant competitors follows or is needed here.
* **Tangent.** A particularly convenient certificate uses ambient
  coordinates in $\mathbb R^d$, possibly constrained. Suppose
  $f(h)=\theta_0+Jh+o(\|h\|)$ and for almost every true observation the
  ambient doubled root ratio has first-order expansion $z^\top s_A+o_x(\|z\|)$
  along the image displacements $z=f(h)-\theta_0$, with bound
  $F_A(x)\|z\|$, $PF_A^2<\infty$. Then $s=J^\top s_A$ and $F=C F_A$
  on a smaller ball. Only $P(J^\top s_A)(J^\top s_A)^\top\succ0$ matters.
  If $s_A\in L^2(P)$ this reads
  $I=J^\top I_AJ$ with $I_A=P s_A s_A^\top$, possibly singular.
  Even ambient score coordinates are optional if the restricted expansion
  is easier. Check leakage along the actual paths $f(tv)$.
* **Limits of the conclusion.** The child need not cover the parent,
  maximize over it, or have a global inverse. The ambient truth may be on
  a boundary, the parent information singular, and the parent maximum
  nonexistent. The child needs two-sided local directions for the stated
  unconstrained limit. An arbitrary measurable selection of versions that
  agree only separately almost surely can change a sample maximum.

For instance take $N(a+b,1)$ with parent coordinates $(a,b)$ at zero.
The information matrix consists entirely of ones. The slice $(h,0)$ has
information one. The equally injective slice $(h,-h)$ has zero information.
For a genuinely nonsmooth parent take $N(a+|b|,1)$ with the same first
slice. No ambient derivative at zero is available.

## Weaker theorem and proof

The proof uses a one-sided upper bound for random trials and an ordinary
expansion only for fixed competitors. It does not require a two-sided
uniform quadratic expansion. Write $\mathbb G_n=\sqrt n(P_n-P)$.

Keep pointwise differentiability on $S$, $Ps=0$, $s\in L^2(P)$ and
$I\succ0$. Replace local checks 2–4 by the following two statements.

* For $R_h=a_h-h^\top s$ and some $r_0,C>0$,
  $E^*\sup_{\|h\|\le r}\mathbb G_nR_h\le Cr$ for $0<r\le r_0$
  and all sufficiently large $n$. For each fixed $M$,
  $\sqrt n\sup_{\|h\|\le M/\sqrt n}\mathbb G_nR_h=o_P(1)$.
  Both suprema include zero and need only upper fluctuations.
* For each $v$ in the dense set,
  $L_n(v/\sqrt n)=v^\top Z_n-v^\top I v/2+o_P(1)$.

Replace the global fit and localization assumptions, if desired, by
$\Pr(\|\hat h_n\|\le b,\ \hat h_n\in D)\to1$ and comparison with
each of these fixed competitors up to $o_P(1)$ separately, including truth.
For an ordinary global near-fit the displayed exterior condition implies
capture by comparison with truth.

### 1. Upper curvature without uniform DQM

Write $H^2=\int(\sqrt{q_h}-\sqrt p)^2d\mu$ and
$k(u)=u-2\log(1+u/2)$ on $u\ge-2$, with $k(-2)=+\infty$.
Normalization gives $Pa_h=-H^2$ and
$$
 L_n(h)=\sqrt n\,h^\top Z_n+\sqrt n\,\mathbb G_nR_h
           -nH^2-nP_n k(a_h).
$$
Both penalties are nonnegative. Each supplies a quarter of the information.
For every $\epsilon>0$ there is a fixed $b_\epsilon>0$ such that, with
probability tending to one, simultaneously for $\|h\|\le b_\epsilon$,
$$
 H^2+P_n k(a_h)\ge \tfrac12 h^\top I h-\epsilon\|h\|^2. \tag{1}
$$
Indeed $H^2\ge Pa_h^2/4$ and $k(u)/u^2\to1/4$. Choose $T$ so that
$P[\|s\|^2;\|s\|>T]$ is small. For fixed $\gamma>0$ take the set where
$\|s\|\le T$ and $|R_h|\le\gamma\|h\|$ for every $0<\|h\|\le b_\epsilon$.
By pointwise differentiability its omitted score second moment can be
made arbitrarily small by first taking $T$ large and then the radius small.
These uniform sets are universally measurable by projection. On this set
$a_h^2\ge(h^\top s)^2-2T\gamma\|h\|^2$ and
$k(a_h)\ge(1/4-\gamma)a_h^2$ after shrinking the radius. Discard the
complement in both nonnegative integrals. Apply the LLN to the finitely
many truncated score products. Taking $\gamma$ sufficiently small after
$T$ proves (1).

### 2. Rate and maximization

Take $\epsilon=\lambda_{\min}(I)/4$ in (1) and fix
$b\le\min(b_\epsilon,r_0/2)$ inside the feasible ball. On the shell
$r/2<\|h\|\le r$ intersected with this ball, the penalty is at least
$c n r^2$ for some $c>0$. The expected supremum of the two stochastic
terms is at most $C'\sqrt n r$ by Cauchy–Schwarz and the first process
bound. Since the bound over the entire radius-$r$ ball includes zero,
Markov bounds the chance of offsetting half the penalty by
$O(1/(\sqrt n r))$. Sum for $r=2^{j+1}M/\sqrt n$, $j\ge0$, through the
first shell covering $b$. The sum is $O(1/M)$. Comparison to truth and
capture give $\sqrt n\hat h_n=O_P(1)$.

On every fixed bounded set of $u$, reapply (1) with arbitrarily small
$\epsilon$ and use the second process bound. Uniformly there,
$$
 L_n(u/\sqrt n)\le Q_n(u)+o_P(1),\qquad
 Q_n(u)=u^\top Z_n-u^\top Iu/2 .
$$
The maximum of $Q_n$ is at $u_n^*=I^{-1}Z_n=O_P(1)$. A finite mesh
from the dense set in a sufficiently large fixed ball approximates this
maximum within $\|I\|$ times half the squared mesh size. The finitely many
fixed comparisons and expansions give the corresponding lower bound at
the fit. Send the mesh size to zero and ball radius to infinity.
Since $Q_n(u_n^*)-Q_n(u)=\|I^{1/2}(u-u_n^*)\|^2/2$, the parameter
and gain conclusions follow.

### 3. Why the application checks suffice

For each of the fixed rays, dominated convergence gives
$P(a_{tv}-tv^\top s)^2=o(t^2)$. The leakage hypothesis and
$H^2=Pa_h^2/4+Q_h(S^c)$ give
$H^2(P,Q_{tv})=t^2v^\top I v/4+o(t^2)$.
Divide $Pa_{tv}=-H^2$ by $t$ to get $v^\top Ps=0$ and use density.
At $t=n^{-1/2}$ the centered sum of the residual is $o_P(1)$ by variance.
The sample maximum of $|a_{tv}|$ tends to zero in probability by the
square-integrable envelope and $nP(F>c\sqrt n)\to0$. The sum of squares
tends to $v^\top I v$ by the LLN for $(v^\top s)^2$ and the residual
second moment bound. Thus the sum of $k(a_{tv})$ tends to $v^\top I v/4$.
This proves each fixed expansion, including the contribution of the mean.

For completeness, the empirical bound uses only the following relative
entropy calculation. Let $G=F+\|s\|$ and
$U_r=\sup_{\|h\|\le r}|R_h|$. Then $\|U_r\|_{P,2}=o(r)$ by dominated
convergence. For any empirical measure $M$, the radius-$r$ residual class
has $L^2(M)$ covering numbers at scale $t r\|G\|_{M,2}$ at most
$(A/t)^V$, $0<t<1$. Indeed the root-ratio class is VC-subgraph by a
fixed pointwise increasing transformation, with envelope $rF$. Use the
VC covering inequality for it and a Euclidean net for the linear part.
Multiply the net sizes and adjust constants. This avoids assuming that
differences of jointly indexed VC classes are VC.

Conditional Rademacher chaining from zero integrates this entropy only
up to the empirical radius $\|U_r\|_{P_n,2}$. With
$B=r\|G\|_{P_n,2}$ and $D=\|U_r\|_{P_n,2}\le B$ the bound is
$$
 C\int_0^D\sqrt{\log(AB/u)}\,du\le C'\sqrt{BD}
$$
with zero interpreted by continuity. Symmetrization and Cauchy–Schwarz
therefore bound $E^*\sup|\mathbb G_n R_h|$ by
$C''\sqrt{r\|G\|_{P,2}\|U_r\|_{P,2}}=o(r)$ uniformly in $n$.
The finite-VC hypothesis can be exchanged for this covering inequality
or the weaker process conditions above. Standard inputs are the VC
covering and symmetrization inequalities (van der Vaart and Wellner,
*Weak Convergence and Empirical Processes*, 1996, Theorems 2.6.7 and
2.3.1) and the sub-Gaussian entropy integral for Rademacher sums.

## Stress tests

### A genuinely weaker case. Every ray works, joint DQM fails

Take $P=N_2(0,I_2)$ and add a separate atom $*$ of true probability zero.
On a small closed disk use
$$
 q_h=(1-\lambda(h))\varphi_2(\cdot-h)+\lambda(h)\delta_*,
 \qquad
 \lambda(h)=h_1^2\left(1-\frac{|h_2-h_1^2|}{h_1^4}\right)_+
$$
with zero leakage at $h_1=0$. Use Lebesgue measure plus the atom.
Every fixed ray eventually misses the thin curved strip. On $S$ the
extra factor differs from one by $O(\|h\|^2)$, so the score is $x$.
The on-support root-ratio envelope is bounded by a constant times
$(1+\|x\|)e^{c\|x\|}$ for fixed small $c$, which is square integrable.
The log root ratios are affine in $x$, hence VC-subgraph. Exterior
separation follows by bounding the gain above by the Gaussian gain.
All sections are continuous and a maximum exists.

On $(t,t^2)$ the root at the atom equals $|t|$. All directional
derivatives along straight rays there are zero, so no Fréchet derivative
in $L^2(\mu)$ exists. Nevertheless the ordinary MLE equals the unrestricted
sample mean with probability tending to one. Conditional on its first
coordinate $m$, the chance of landing in the strip is at most
$2m^4\sqrt{n/(2\pi)}$, averaging to $O(n^{-3/2})$. Outside the strip
and inside the disk the Gaussian optimum suffers zero penalty. The
usual Gaussian limit and gain follow. A uniform two-sided LAN expansion
would be false along $h=(1/\sqrt n,1/n)$, where the additional total
log penalty tends to $-1$.

### Drop leakage control entirely. The limit covariance changes

With the same extra atom take $q_t=(1-\kappa t^2)\varphi(\cdot-t)+
\kappa t^2\delta_*$ for $\kappa>0$ on a small closed interval. The
on-support score is $x$, the Gram information is one and the root
class on support is VC. The log gain is
$$
 nt\bar X-nt^2/2+n\log(1-\kappa t^2).
$$
It is strictly concave with an interior optimum with high probability.
The score equation gives $\sqrt n\hat t\Rightarrow
N(0,(1+2\kappa)^{-2})$ and twice the gain tends to
$\chi^2_1/(1+2\kappa)$. Even perfect on-support regularity misses this
loss. A dense collection of good rays is sufficient, not claimed necessary.

### Drop recovery. Even an exact global fit escapes

In bivariate Gaussian location restrict the mean to the injective curve
$f(t)=(t,t^2)/(1+t^4)$, $t\in\mathbb R$, at $t=0$. The image is compact
because the limit at both ends is already attained at zero. Thus an exact
maximum exists. The derivative at zero is $(1,0)$ and local regularity
is standard. Write $Z=\sqrt n\bar X$. On the fixed positive probability
event $|Z_1|<1$, $2<Z_2<3$, the trial $t=n^{1/4}/\sqrt{Z_2}$ has
$\sqrt n f(t)=(o(1),Z_2+o(1))$. Its gain is $Z_2^2/2+o(1)$.
On any fixed compact parameter interval containing zero, competitive
trials must satisfy $\|f(t)\|\le2\|Z\|/\sqrt n$, hence $t=O(n^{-1/2})$
by compactness, identification and local rank. Their gains are at most
$Z_1^2/2+o(1)$ uniformly on the event. Every global maximizer therefore
escapes every fixed bounded interval on these events for large $n$.
The fitted law remains Hellinger consistent. A smooth injective
immersion at truth cannot replace the exterior check.

### Other failed simplifications

* **DQM plus VC without uniformity.** The [moving two-dimensional bump](../ordinary-stress.md#4-cell-control-alone-fails-even-with-an-ordinary-norm-derivative)
  is semialgebraic on its local domain (the bump stays inside the square
  and its normalizer is polynomial there). It has finite VC complexity
  and DQM. A data-selected bump breaks Wilks. Conversely the
  [half-bin construction](../ordinary-stress.md#3-central-control-alone-fails-even-with-one-continuous-parameter)
  has even a uniform Taylor bound and breaks Wilks when complexity is dropped.
* **Wrong slack.** In Gaussian location, $\bar X+c/\sqrt n$ loses only
  $c^2/(2n)$ on the mean scale. Its root-$n$ limit is shifted by $c$.
* **Wrong branch.** Restrict Gaussian location to $[0,\infty)$ at zero.
  The scaled MLE is $\max(Z,0)$ even though the ambient model is regular.
* **Wrong versions.** On uniform data, change the uniform density indexed
  by $t$ at $x=t$ to a fixed value above one. Each fixed likelihood agrees
  almost surely with the original. Choosing $t=X_1$ changes the maximum.
* **Wrong parent comparison.** In bivariate Gaussian location the gain
  lost by restricting the mean to the first axis is exactly $Z_2^2/2$
  at zero. It is not $o_P(1)$. An unrestricted parent MLE limit therefore
  cannot simply be applied to the child fit.

## Revisiting the two blocked reductions

These are paper applications. The [28-route ledger](inclusions.csv)
tracks existing Lean reductions, so its two blocked entries remain unchanged.

### Burr inside GB2

Use $Y=\log X$. In the [GB2 log law](../../../lean/Asymptotics/Families/GB2LogLaw.lean)
the parameters are log scale $v$, power $a$ and shapes $p,q$. For
$z=a(y-v)$ and $b(z)=\log(1+e^z)$ the log density is
$\log a-\log B(p,q)+pz-(p+q)b(z)$. Set $p=1,q=k$.
Since $B(1,k)=1/k$, the result is exactly the
[Burr criterion](../../../lean/Asymptotics/Families/BurrModel.lean)
$\log a+\log k+z-(1+k)b(z)$. The physical-data Jacobian cancels.

* **Global.** In reported positive coordinates the embedding is
  $(k,a,s)\mapsto(a,1,k,s)$ with $s=e^v$. Use
  [GB2.confines](../../../lean/Asymptotics/Families/GB2Regular.lean)
  to get a compact containing truth. For each fixed distance from truth
  its closed exterior within that compact is separated by
  [GB2.compact_excludes](../../../lean/Asymptotics/Families/GB2LocalDerivatives.lean).
  Combine the margins. The embedding preserves Euclidean distances,
  including on any further coordinate hold. A closed ball small enough
  to have positive coordinates supplies attainment.
* **Local.** On a small compact box of positive $k,a$ and bounded $v$,
  the density is bounded above by $Ce^{-c|y|}$ uniformly (use $b(z)\ge z$
  on the right and $b(z)\ge0$ on the left). Log derivatives grow at
  most linearly. The squared gradient of the square root has an integrable
  common bound $C'(1+y^2)e^{-c|y|}$. Divide by the true density for the
  squared ratio envelope. The class is definable in the real exponential
  field, hence VC-subgraph by the o-minimal VC theorem. Support is fixed.
* **Rank.** With $d=1-(1+k)/(1+e^{-z})$, the scores in $(k,a,v)$ are
  $1/k-b(z),\ 1/a+(y-v)d,\ -ad$. A vanishing linear combination vanishes
  everywhere by continuity. The left tail first forces the power
  coefficient to vanish, the right tail then eliminates the shape
  coefficient, and the remaining scale score is nonzero.
  The smooth scale conversion preserves rank. The information is the
  corresponding ordered principal block of GB2 information, taken
  **before** inversion.

This route uses the global GB2 inequalities even though the Burr optimum
can lose a nonvanishing amount against a four-parameter GB2 fit.

### Cauchy at Student degrees of freedom one

The [restricted Student result](../../../lean/Asymptotics/Families/StudentHeld.lean)
requires $\nu>1$ at truth. With $\nu=1$ held, the slice density is
$s/[\pi(s^2+(x-m)^2)]$, $s>0$. The parent boundary is irrelevant
to the two free directions.

* **Global.** Choose $d>0$ so every interval of length $2d$ has true
  probability less than $1/4$. Uniform empirical CDF convergence gives
  simultaneous empirical mass at most $1/3$ eventually. For $s<d$, bound
  the log density by $-\log\pi-\log s$ inside $[m-d,m+d]$ and
  $-\log\pi+\log s-2\log d$ outside. The mean is at most
  $C+\tfrac13\log s$. Large scale is excluded by $-\log(\pi s)$.
  With scale bounded above and below, take a fixed bounded interval of
  truth mass above $1/2$. On it the log density tends uniformly to
  $-\infty$ as $|m|\to\infty$, and elsewhere is bounded above.
  The true log density is integrable. These three bounds give compact
  confinement with a fixed mean margin. On a compact box, log ratios are
  uniformly bounded with bounded parameter derivatives. A finite-net LLN
  and strict KL separation by identification give exterior exclusion.
* **Local.** On this box the root ratios and both log derivatives are
  bounded, and the class is semialgebraic. With $z=(x-m)/s$ the scores
  are $2z/[s(1+z^2)]$ and $(z^2-1)/[s(1+z^2)]$. They are independent
  as functions by parity. Substituting $z=\tan U$ with $U$ uniform on
  $(-\pi/2,\pi/2)$ gives information $I_2/(2s^2)$, so the joint
  limit covariance is $2s^2 I_2$. Either coordinate hold works too.

The larger Student model allowing **all** $\nu>0$ illustrates why parent
attainment would be excessive. For distinct data with $n>1$, center at
one observation and send $s\downarrow0$ at fixed $0<\nu<1/(n-1)$.
The product is asymptotic to a positive constant times
$s^{-1+(n-1)\nu}$, which diverges. This example enlarges the repository's
restricted Student domain. It says nothing adverse about the Cauchy slice.

### Other routes and stopping rule

The coordinate holds, smooth symmetric restrictions, fixed-shape ties,
reciprocals and fixed thresholds in the ledger all admit the same checklist.
For a moving cusp verify the radial envelope separately (see [moving
powers](power.md)). For positive GPD truth with nonpositive competitors
retain the existing localization argument before using Lomax. The
shape-one **free** GED boundary needs a cone conclusion. A shared moment
calculation does not establish a submodel inclusion. Leave the four short
independent routes alone unless counting all adapters shows a saving.

For Lean, test the GB2 route first with the existing held-coordinate
machinery and the two global lemmas above. Introduce the weaker empirical
theorem only if an application needs it. The thin-strip example shows a
strict mathematical gain but does not establish a production code saving.
