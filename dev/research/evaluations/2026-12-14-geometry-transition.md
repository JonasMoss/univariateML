# Power-beta through the critical exponent

Written proof, 14 December 2026. This extends the
[fixed-shape Gaussian results](2026-12-02-asymp-pbcrit-report.md)
and addresses the [nonuniform Wald interval](2026-12-03-asymp-pivot-report.md#non-uniformity-and-the-two-boundary-regimes).
The triangular-array experiment, joint fit, uniform coverage and local
minimax result below concern mathematical likelihoods. These extensions
have not been formalized in Lean.

**Main finding.** A single normalization gives a Gaussian experiment
all the way down from a compact regular range to *any shrinking band*
below two. It works with known shape and also with shape estimated
on a fixed compact interval inside $(1,\infty)$. At every approach
to two, the endpoint and shape become asymptotically independent in
the normalized experiment. At a fixed shape strictly above two they
retain nonzero dependence. Both fits achieve the local minimax bound
for capped squared log-endpoint error under their respective models.

## The model and the interval

Take $n$ iid observations from
$$
 p_{b,\alpha}(x)=\frac{\alpha}{b}(1-x/b)^{\alpha-1}
                 \mathbf 1_{\{0<x<b\}},\qquad b>0,\quad\alpha>1 .
$$
For $n\ge2$ and $q>1$ set
$$
 s_n(q)=n^{-1/q},\qquad
 J_n(q)=q\int_{s_n(q)}^1 d^{q-3}\,dd
       =\log n\,g\left(\frac{q-2}{q}\log n\right),\qquad
 r_n(q)=\sqrt{nJ_n(q)},
 \quad g(z)=\int_0^1 e^{-zu}\,du.                              \tag{1}
$$
Compute $g(0)=1$ and $g(z)=-\operatorname{expm1}(-z)/z$ otherwise.
The lower cutoff is the natural extreme scale. The formula gives
effective information for the log endpoint. At and below two its
ordinary score has infinite variance.

Fix $1<L<2<A<U<\infty$ and **any** deterministic $\varepsilon_n\downarrow0$.
The truth set is $b>0$, $2-\varepsilon_n\le\alpha\le A$ for large $n$.
Maximize over all positive endpoints. Either hold shape at truth or
estimate it over $[L,U]$, irrespective of $n$. This restriction matters.
If fitted shapes below one are allowed, the likelihood is unbounded
as the endpoint decreases to the maximum observation.

**Uniform coverage theorem.** For the global maximizer form the following
half-width on the log scale, with $z$ the standard normal $1-\gamma/2$
quantile for fixed $0<\gamma<1$.
$$
 w_n=\begin{cases}
       z/r_n(\alpha) & \text{known shape},\\
       z(\widehat\alpha-1)/r_n(\widehat\alpha)
                                    &\text{estimated shape}.
     \end{cases}
$$
Then
$$
 \sup_{b>0,\ 2-\varepsilon_n\le\alpha\le A}
 \left|P_{b,\alpha}^n\{b\in[\widehat b e^{-w_n},\widehat b e^{w_n}]\}
                      -(1-\gamma)\right|\longrightarrow0.       \tag{2}
$$
For both fits one can also invert the profile likelihood ratio for
$b$ with the usual $\chi^2_1$ cutoff and obtain the same uniform
coverage. The set over which coverage is asserted need not be known
to compute either procedure. There is no claim for a fixed interval
of shapes below two, for a different model with additional nuisance
parameters, or for a numerical selection rule.

In particular if $\alpha=2+c/\log n+o(1/\log n)$ then
$$
 J_n(\alpha)/\log n\longrightarrow g(c/2).
$$
For either fit $\sqrt{n\log n}\log(\widehat b/b)$ converges in
distribution to $N(0,1/g(c/2))$. For $c>0$ a regular known-shape
normal interval using $\alpha/(\alpha-2)$ in place of $J_n$ has
limiting coverage $2\Phi(z\sqrt{1-e^{-c/2}})-1$.
This tends to zero as $c\downarrow0$.

## Local experiment and metric

Consider any sequence in the truth set with $\alpha\to a\in[2,A]$.
Suppress subscripts on $b,\alpha,s,J,r$, using (1) at truth.
For $u=(h,v)$ set $P_{n,u}=P_{b\exp(h/r),\alpha+v/\sqrt n}$ for one
observation. For known shape take only $v=0$. Define
$$
 j_a=\begin{cases} a/(a-2)&a>2,\\ +\infty&a=2,\end{cases}
 \qquad
 I_a=\begin{pmatrix}
 1&-1/((a-1)\sqrt{j_a})\\
 -1/((a-1)\sqrt{j_a})&1/a^2
 \end{pmatrix}.
$$
Use $1/\sqrt\infty=0$. This matrix has determinant
$1/[a^2(a-1)^2]$. In the known-shape restriction use only the
upper left entry. For $D_i=1-X_i/b$ define the normalized score
$$
 \Delta_n=\left(
  \frac1r\sum_i\left(\frac{\alpha-1}{D_i}-\alpha\right),
  \frac1{\sqrt n}\sum_i\left(\frac1\alpha+\log D_i\right)
 \right)^T .
$$

**Experiment theorem.** Under truth, $\Delta_n\Rightarrow N(0,I_a)$.
For the total log likelihood $\ell_n(u)$, uniformly on compact local sets,
$$
 \ell_n(u)-\ell_n(0)
   =u^T\Delta_n-\tfrac12 u^TI_a u+o_P(1).                     \tag{3}
$$
All these trials are simultaneously feasible with probability tending
to one. The gradient and Hessian of the remainder are also $o_P(1)$.
On any fixed compact set of $u$, the experiments converge in Le Cam
distance to observation of $N(I_a u,I_a)$. In particular, with
$H^2(P,Q)=1-\int\sqrt{pq}$, uniformly on compact sets of pairs,
$$
 nH^2(P_{n,u},P_{n,w})=\tfrac18 (u-w)^T I_a(u-w)+o(1).          \tag{4}
$$
This describes the changing metric at statistical resolution. It does
not determine the metric at arbitrary smaller or larger displacements.

For any measurable global maximizing choice, the joint estimator obeys
$$
 (r\log(\widehat b/b),\sqrt n(\widehat\alpha-\alpha))^T
     = I_a^{-1}\Delta_n+o_P(1).                               \tag{5}
$$
With known shape the first component is $\Delta_{n,1}+o_P(1)$.
The global maximizer is unique with probability tending to one.

## 1. The scale separates from the nearest observation

Write $z_n=(\alpha-2)\log n/\alpha$. Then $J\to j_a$. At $a=2$
this follows also by integrating over every fixed $[\delta,1]$
and then letting $\delta\downarrow0$. Crucially
$$
 R^2:=(rs)^2=J s^{2-\alpha}=\log n\,g(-z_n)\longrightarrow\infty.
$$
Indeed $g(-z_n)\ge1$ when $z_n\ge0$. Otherwise
$g(-z_n)\ge (1-e^{-1})/(1+|z_n|)$ and $|z_n|=o(\log n)$.
Under truth $D$ has density $\alpha d^{\alpha-1}$ on $(0,1)$, so
$P\{\min_i D_i<\delta s\}\le\delta^\alpha$ for $0<\delta<1$.
It follows that $r\min_i D_i\to\infty$ in probability. This is
exactly the clearance needed at every bounded local trial.

## 2. The normalized scores

Use $S=(\alpha-1)/D-\alpha$, $T=1/\alpha+\log D$. Direct
integration gives $ES=ET=0$, $ET^2=1/\alpha^2$ and
$E(ST)=-1/(\alpha-1)$. Omit the part $D<s$ of $S$ for the CLT.
Its total expected absolute contribution after scaling is at most
$Cn s^{\alpha-1}/r=C/R$. For the retained score,
$$
 E[S^2\mathbf 1_{D\ge s}]
      = J-\alpha^2 s^{\alpha-2}(1-s)^2 .
$$
The error divided by $J$ is $O(R^{-2})$. Centering has vanishing
effect on the normalized sum, and truncating $E(ST)$ costs at most
$Cs^{\alpha-1}(1+|\log s|)$. Each retained endpoint summand after
scaling is bounded by $C/R$. The shape summands satisfy Lindeberg
by bounded fourth moments of $\log D$. Thus the vector triangular
array CLT gives the asserted limit.

## 3. Uniform likelihood expansion

Scale observations by $b$ and put $Y_i=X_i/b$. Use $t=\log(b'/b)$
and trial shape $q$. Apart from a constant the log likelihood is
$$
 n\log q-nt+(q-1)\sum_i\log(1-Y_i e^{-t})
 \qquad(t>\log\max_iY_i).
$$
Let $m(t)$ and $k(t)$ be sample averages of
$Y_i e^{-t}/(1-Y_i e^{-t})$ and $Y_i e^{-t}/(1-Y_i e^{-t})^2$
respectively. Per observation the score and Hessian in $(t,q)$ are
$$
 \begin{pmatrix}(q-1)m(t)-1\\1/q+\overline{\log(1-Y e^{-t})}\end{pmatrix},
 \qquad
 \begin{pmatrix}-(q-1)k(t)&m(t)\\m(t)&-1/q^2\end{pmatrix}.      \tag{6}
$$
We have $m(0)-1/(\alpha-1)=o_P(1)$ by the LLN for a triangular
array with uniformly integrable summands, since $\alpha$ is bounded
away from one.

For $(\alpha-1)k(0)$ first retain $D\ge s$. A summand then has
mean $J-\alpha s^{\alpha-2}(1-s)$ and lies in $[0,C/s^2]$.
Consequently the variance of the truncated average divided by $J^2$
is at most $C/(ns^2J)=C/R^2$. For $\delta s\le D<s$ the expected
number of terms is at most one, each contributing at most
$C/(\delta^2R^2)$ after division by $nJ$. The region below $\delta s$
can be discarded with probability cost at most $\delta^\alpha$.
Taking $n$ large then $\delta$ small gives $(\alpha-1)k(0)/J\to1$
in probability.

Uniformly for $|t|\le C/r$, $1-Y_i e^{-t}=D_i(1+o_P(1))$
simultaneously in $i$ by clearance. Thus $m(t)$ and $k(t)$ differ
from their values at zero by relative $o_P(1)$. Substitution in
(6) with $t=h/r$ and $q=\alpha+v/\sqrt n$ gives uniform convergence
of the total local Hessian to $-I_a$. Integrating proves (3) and
the gradient claim.

## 4. From likelihood convergence to experiment convergence

This step accounts for changing supports. Under any bounded local
reference $w$, recenter (3) at its parameters. They also have shape
tending to $a$, with a possibly enlarged shrinking band and upper
bound. The scale ratio tends to one since
$$
 |\partial_q\log J_n(q)|\le 2\log n/q^2                         \tag{7}
$$
by the integral for $g$. For converging local pairs the likelihood
ratio on the reference support therefore converges under $P_{n,w}^n$
to the lognormal ratio of the indicated normal shifts. The ratios
have expectations at most one. Their square roots are uniformly
integrable, so the product affinity converges to
$\exp(-(u-w)^TI_a(u-w)/8)$ at the limiting pair. Singular parts of
the alternatives contribute zero to affinity. Taking the $n$th
root gives (4), including uniformity by compact subsequences.

Here are details for convergence in Le Cam distance, the maximum of the
two deficiencies in total variation. First take a finite parameter set.
Use a reference in that set with largest endpoint coordinate $h$.
All sample laws are absolutely continuous relative to this reference.
The likelihood ratio vector under it converges jointly by (3) to that
in the Gaussian experiment. Each component and limit has mean one.
Couple the vectors with almost sure convergence by the Skorokhod
representation theorem. Nonnegativity and equality of means give
componentwise $L^1$ convergence. Lift this coupling to the observations
by sampling conditionally given the vectors under the respective
references, possible on these standard Borel spaces. Conditioning the
resulting coupling in either direction gives a Markov kernel. At each
parameter its error in total variation is bounded by the coupled
$L^1$ difference of the corresponding ratios, by weighting the common
reference coupling in the two ways. This proves both finite deficiencies
vanish.

For a compact set take finite Euclidean nets. Equation (4), the product
affinity identity and $\|P-Q\|_{\rm TV}\le\sqrt{2}H(P,Q)$ bound the
asymptotic variation within a net cell by a constant times its diameter,
also for the normal shifts. Apply the finite kernels, use contraction
in total variation and let the mesh tend to zero.

## 5. The global estimator

For each $q>1$ the endpoint score in (6) decreases strictly from
infinity to $-1$. Its root $t(q)$ is the unique global optimum at
that shape, continuous in $q$ and measurable in the data. At known
shape the normalized endpoint score at $h=\pm C$ equals
$\Delta_{n,1}\mp C+o_P(1)$ by (3). Opposite signs with arbitrarily
high probability for large $C$ localize the root. Substitution in
the score proves the scalar version of (5).

For free shape the profile is continuous on $[L,U]$, so a maximum
exists and, for example, the smallest maximizing shape is measurable
by comparing suprema on closed subintervals. We give the global
argument since the local quadratic alone cannot certify a global fit.

Couple $Y_i=1-V_i^{1/\alpha}$ using a single sequence of independent
standard uniforms $V_i$. Almost surely $\max_i Y_i\to1$, the empirical
laws converge weakly to the law with $b=1$, shape $a$, and the
average log likelihood at truth tends to its finite population value
by the strong law for $\log V_i$. For weak convergence one may use
uniform convergence of the transforms on $[0,1]$. Feasibility bounds
$t$ below and the average log likelihood is at most $\log U-t$, so
all maximizers are eventually confined to a fixed compact box.
The single log density in these coordinates, extended by $-\infty$
at and beyond the upper endpoint, is jointly upper semicontinuous
on $0\le y\le1$ and the box, using its right limit at zero. It is
bounded above there. Along any convergent sequence of maximizers,
apply Portmanteau to the empirical law times the point mass at the
trial parameters. The expected log density at the limit must be at
least that of truth. Relative entropy forces equality of laws. The
upper endpoint and then the shape are identifiable, giving
$(\widehat t,\widehat q)\to(0,a)$ for all maximizing choices.

The following curvature argument excludes other competitive roots.
Along every $q\to a$, $t(q)\to0$ almost surely on the same coupling.
Indeed for each fixed $t>0$ the limiting $m(t)$ is strictly less
than $1/(a-1)$ by comparison to the mean at zero. Use rational $t$
and the lower feasibility bound. Along these roots,
$$
 \liminf k(t(q))\ \ge\ E_a[Y/(1-Y)^2]=j_a/(a-1).
$$
This follows by restricting first to $Y\le1-\delta$ at continuity
points of the limiting law and then letting $\delta\downarrow0$.
For the **average** profile $F_n(q)$, implicit differentiation in (6)
gives
$$
 F_n''(q)=-1/q^2+\frac{m(t(q))^2}{(q-1)k(t(q))}.
$$
Since $m(t(q))=1/(q-1)$, the limiting upper bound is
$-1/a^2+1/((a-1)^2j_a)=-1/[a^2(a-1)^2]<0$.
This applies uniformly on the segment spanning truth and all
maximizing shapes, by contradiction along subsequences on each
coupling path. It proves eventual uniqueness there.

At $q=\alpha$, $F_n'(\alpha)$ differs from the shape score average
at $t=0$ by $\int_0^{t(\alpha)} m(t)\,dt=O_P(1/r)$, since $m$ is
decreasing with both endpoint values tight. Thus
$F_n'(\alpha)=O_P(n^{-1/2})$. The profile optimum is eventually
interior. The curvature bound and mean value theorem give
$\sqrt n(\widehat q-\alpha)=O_P(1)$. The endpoint score sign argument
now works uniformly for bounded local shape changes by (3), giving
$r\widehat t=O_P(1)$. The two score equations in (3) prove (5).

## 6. Coverage

The endpoint variance of the normalized Gaussian limit is
$(I_a^{-1})_{11}=(a-1)^2$. Equation (7) and root-$n$ shape tightness
give $r_n(\widehat\alpha)/r_n(\alpha)\to1$ in probability. This proves
the interval claim along the chosen sequence. For the profile likelihood
ratio at the true endpoint the constrained maximizing shape is
$-1/\overline{\log D}$ clipped to $[L,U]$, hence root-$n$ tight.
Taking the difference of quadratic maxima in (3) with $h$ free and
$h=0$ gives twice the gain
$$
 \frac{(\Delta_{n,1}-(I_a)_{12}\Delta_{n,2}/(I_a)_{22})^2}
 {(I_a)_{11}-(I_a)_{12}^2/(I_a)_{22}}+o_P(1)
 \ \Rightarrow\ \chi^2_1 .
$$
With known shape use $\Delta_{n,1}^2+o_P(1)$. All trials have been
analyzed after exact scale normalization, with no restriction on $b$.
Every sequence of truths in (2) has a subsequence with $\alpha\to a$
as used throughout. A sequence violating either uniform claim would
therefore contradict the corresponding continuous limiting law.

The full band in (2) still excludes any fixed fractional exponent
strictly below two eventually. There $rs$ remains bounded and the
clearance argument fails. The [Poisson endpoint analysis](2026-12-02-asymp-monotone-report.md)
describes the different fixed-shape problem.

## 7. A local decision bound

Fix a converging sequence of truths as in the experiment theorem.
Take $d=1$ for the held-shape experiment and $d=2$ otherwise.
For a positive endpoint estimator $B_n$ consider its maximal risk on
$K_M=[-M,M]^d$ for capped squared log-endpoint error,
$$
 R_n(B_n,M)=\sup_{u\in K_M}
   E_{P_{n,u}^n}\,L_C\!\left(r\log(B_n/b)-h\right),
 \qquad L_C(x)=\min\{x^2,C\},\qquad 0<C<\infty .
$$
The box consists of local alternatives at the chosen base truth.
It can extend beyond the stated coverage band. Its shapes remain in
the fitting interval for large $n$. If $Z$ is standard normal and
$\sigma_a=1$ with known shape, $\sigma_a=a-1$ with estimated shape,
then
$$
 \lim_{M\to\infty}\liminf_{n\to\infty}\inf_{B_n}R_n(B_n,M)
 =E L_C(\sigma_a Z)
 =\lim_{M\to\infty}\limsup_{n\to\infty}R_n(\widehat b,M).
$$
The infimum may include randomized estimators. For the upper bound,
apply (5) at the local truths. The rate ratio tends to one by (7),
so compact subsequences and bounded continuity give the displayed
risk for the MLE even at fixed $M$.

For the lower bound, the experiment comparison in section 4 transports
any sample rule for the local action $r\log(B_n/b)$ to a randomized
Gaussian rule with at most $o(1)$ excess risk uniformly at fixed $M$,
since the loss is bounded. In the Gaussian experiment observe
$y=u+W$, $W\sim N(0,I_a^{-1})$. Write $\varphi$ for the density of
$W$. The risk averaged over a uniform prior on $K_M$ is bounded below,
for $0<D<M$, by
$$
 (1-D/M)^d
 \left[E L_C(W_1)-C\,P\{\|W\|_\infty>D\}\right].
$$
Indeed restrict the integral over observations to $y\in K_{M-D}$.
For each action $t$ there, extending the integral
$\int_{K_M}L_C(t-u_1)\varphi(y-u)\,du$ to the entire space costs
at most the displayed tail error. The extended integral is minimized
at $t=y_1$, since centered intervals of a given width maximize
Gaussian mass and the loss is the integral of the tail indicators
$\mathbf1_{\{|t-u_1|>\sqrt s\}}$ for $0<s<C$. The bound also holds
after randomizing. Take $M\to\infty$ then $D\to\infty$.
This proves the claim for each cap. Uncapped second-moment convergence
of the MLE would require a separate tail argument.
