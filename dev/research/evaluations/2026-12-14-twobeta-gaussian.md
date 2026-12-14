# Two moving beta endpoints through Gaussian transitions

Written proof, 14 December 2026. This extends the
[one-endpoint transition](2026-12-14-geometry-transition.md) to two
moving endpoints and two nuisance shapes. It also provides a global
comparison for the [fractional regimes](2026-12-14-twobeta-poisson.md).
The results concern exact mathematical fits, without Lean or numerical
certification.

**Result.** Both endpoint exponents can approach two at arbitrary
and unrelated speeds from either side. Each has its own continuous
normalization. With both shapes estimated, Wald intervals and profile
likelihood sets have uniform asymptotic coverage down to any shrinking
band below two. For shapes bounded away from two on the lower side the
same Gaussian calibration is not asserted.

## Model and scope

Take $n$ iid observations from the [nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md)
on $[\ell_0,r_0]$ of width $w_0=r_0-\ell_0>0$. In proof coordinates
normalize the observations to $X=(X^{\rm raw}-\ell_0)/w_0$ and set
$Y_1=X$, $Y_2=1-X$. Their true shapes are $p=(p_1,p_2)$, with
$D=p_1+p_2-1$ and $C=1/B(p_1,p_2)$. Write $q=(q_1,q_2)$ for the
fitted shapes. Use outward endpoint changes
$$
 h_1=(\ell_0-\ell)/w_0,\quad h_2=(r-r_0)/w_0,\quad W=1+h_1+h_2.
$$
For $h_j>-\min_iY_{ij}$, the average log likelihood, dropping the
true scale constant, is
$$
 F_n(h,q)=-\log B(q_1,q_2)-D_q\log W
       +\sum_{j=1}^2(q_j-1)\overline{\log(Y_j+h_j)},
 \quad D_q=q_1+q_2-1 .                                         \tag{1}
$$
Use $-\infty$ on infeasible trials including contacts. Fit both endpoints
freely and both shapes in **a fixed box** $[L,U]^2$, $1<L<U<\infty$.
The same arguments allow any subset of coordinates held at truth.
A box bounded away from one is a substantive restriction. With all
four coefficients unrestricted the likelihood is unbounded, as
in the [local beta analysis](2026-12-13-beta-edges.md).

For the global comparison take true shapes in any compact subset of
$(L,U)^2$. For the two-endpoint Gaussian result fix
$1<L<2<A<U<\infty$ and any $\varepsilon_n\downarrow0$, and take
$$
 p_j\in[2-\varepsilon_n,A],\quad j=1,2,\qquad
 -\infty<\ell_0<r_0<\infty.                                    \tag{2}
$$
Only sufficiently large $n$ matter. We argue along sequences with
$p_j\to a_j$ and write $D_a=a_1+a_2-1$. The normalized problem has
no other dependence on the true endpoints.

## Scores and normalization

At truth the one-observation scores are
$$
 S_j=(p_j-1)/Y_j-D,\qquad T_j=\log Y_j-E_p\log Y_j .
$$
Use $S_j$ for $h_j$ and $T_j$ for $q_j$. Let $k=3-j$ and
$K(p)=\nabla^2\log B(p_1,p_2)$, the covariance of the shape scores.
The information entries are
$$
 \begin{aligned}
 I_{h_j h_j}&=D p_k/(p_j-2) \quad (p_j>2),&
 I_{h_1 h_2}&=-D,\\
 I_{h_j q_i}&=1-\mathbf1_{\{j=i\}}D/(p_j-1),&
 I_{q_i q_j}&=K(p)_{ij}.                                      \tag{3}
 \end{aligned}
$$
The diagonal endpoint second moment is infinite for $p_j\le2$.
Indeed $E_p(1/Y_j)=D/(p_j-1)$ and for $p_j>2$,
$E_p(1/Y_j^2)=D(D-1)/[(p_j-1)(p_j-2)]$, by beta integrals.
Use $1/(Y_1Y_2)=1/Y_1+1/Y_2$ for the cross term. Differentiation
of the first inverse moment in each shape gives the mixed entries.
All needed log factors are integrable against the inverse first
moments locally uniformly for shapes above one. The finite
information block is positive definite. A linear dependence modulo
constants among the reciprocal and log terms forces vanishing pole
coefficients, then vanishing log coefficients at each endpoint.

Use the following effective information and rates for $n\ge2$.
$$
 \begin{aligned}
 s_j&=n^{-1/p_j},\qquad
 J_j=D p_k\int_{s_j}^1 y^{p_j-3}\,dy
     =\frac{D p_k}{p_j}\log n\,g\!\left(\frac{p_j-2}{p_j}\log n\right),
       \qquad r_j=\sqrt{nJ_j},\\
 g(z)&=\int_0^1 e^{-zu}\,du
      =-\operatorname{expm1}(-z)/z\quad(z\ne0),\qquad g(0)=1.     \tag{4}
 \end{aligned}
$$
For $p_j\ne2$ the expression is
$J_j=D p_k(1-n^{-(p_j-2)/p_j})/(p_j-2)$. At $p_j=2$ it is
$C\log n/2$. The factor $p_k$ comes from the **opposite** shape.
For $a_j>2$, $J_j\to D_a a_k/(a_j-2)$. For $a_j=2$,
$J_j\to\infty$. In particular for $(p_j-2)\log n\to c_j$ finite,
$$
 J_j/\log n\to \tfrac12 D_a a_k\,g(c_j/2).                    \tag{5}
$$

## Global comparison

This part applies to **all** limiting shapes $a_1,a_2>1$ in the
interior of the fitting box, including two fractional edges.

**Lemma.** For every nonconstant sample a maximum exists and a
measurable maximizing choice is available, provided the held
coordinates are compatible with a strictly feasible trial. Along
the stated truth sequences all global maximizers are consistent
in normalized coordinates. With probability tending to one the
average log likelihood is strictly concave throughout the feasible
part of a small fixed ball about truth. Consequently there is a
unique global maximum with probability tending to one. Any feasible
stationary point in that ball in the free coordinates then agrees
with it. The ball can be chosen uniformly over compact truth patches.

**Confinement.** The fitted density is bounded by $C_0/W$ uniformly
in shapes by the ordinary beta formula on the fitted interval, since
both exponents are above one. Also $W$ exceeds the sample range.
On each finite upper level set, these inequalities bound the width
above and away from zero, and bound both endpoints by feasibility.
The density is jointly continuous up to and outside contacts with
value zero there. This proves existence. For measurability one may
maximize the product density on a countable exhaustion by compact
boxes with width bounded away from zero. Use continuous maxima and
measurable compact maximizers on each box, selecting the first box
attaining the supremum. Use arbitrary fallbacks for exceptional data.

Under truth the empirical laws on $[0,1]$ converge weakly in probability
to the beta law with shapes $a$. This follows, for example, by bounded
variance on a countable dense family of continuous functions and
convergence of the beta densities in $L^1$. The range tends to one.
At truth, $F_n(0,p)$ converges to the limiting expected log density
by uniform second moments of the log distances. Along any subsequence
pass to a further one where these convergences hold almost surely.
Every competing trial is then confined eventually to a common compact
box by the preceding bounds. For any converging subsequence of
maximizers apply upper semicontinuous Portmanteau to the empirical law
times the point mass at the trial parameters. The log density is
bounded above on this box, permitting $-\infty$ at and beyond support
boundaries. The limiting expected log density must match that at truth
by relative entropy. Support identifies both endpoints and log powers
identify both shapes. This proves consistency simultaneously for all
maximizers. All arguments also apply when coordinates are held.

**Uniform local curvature.** Consider any deterministic sequence of
empirical laws converging weakly to the limiting beta law, and any
feasible trials with $h\to0$, $q\to a$. Write
$m_{j,l}(h_j)=\overline{(Y_j+h_j)^{-l}}$. By differentiation the
negative Hessian of (1) has blocks
$$
 \begin{aligned}
 B_{h_j h_i}&=\mathbf1_{\{i=j\}}(q_j-1)m_{j,2}-D_q/W^2,\\
 B_{h_j q_i}&=1/W-\mathbf1_{\{i=j\}}m_{j,1},\qquad B_{qq}=K(q).
                                                                  \tag{6}
 \end{aligned}
$$
Pass to a subsequence where $m_{j,2}\to M_j\in(0,\infty]$.
By restricting first to $Y_j\ge\delta$ and taking $\delta\downarrow0$,
$M_j\ge E_a(1/Y_j^2)$. The omitted part of $m_{j,1}$ is bounded
by $\sqrt{m_{j,2}}$ times the square root of the empirical fraction
with $Y_j<\delta$. The fraction tends to $P_a(Y_j<\delta)$.
Hence if $M_j$ is finite then $m_{j,1}\to E_a(1/Y_j)$, while if
$M_j=\infty$ then $m_{j,1}/\sqrt{m_{j,2}}\to0$.

Divide the row and column of each divergent endpoint in (6) by
$\sqrt{m_{j,2}}$. The limit is block diagonal. Such endpoints have
positive diagonal entries $a_j-1$. The remaining block is the
positive definite finite information (3) at $a$, restricted to
shapes and endpoints with finite $M_j$, plus nonnegative diagonal
increments $(a_j-1)(M_j-E_a(1/Y_j^2))$. Thus the original negative
Hessian is eventually positive definite along every such sequence.

In particular there is a deterministic neighborhood of the limiting
empirical law in the weak topology and of $(0,a)$ in parameter
space where (6) is positive definite on feasible trials. Otherwise
a sequence violating it would contradict the preceding argument.
Compactness gives a uniform version by taking subsequences of
the true shapes. The intersection of a ball with the feasible set
and any held slice is convex. Strict concavity there and consistency
prove the lemma, also for restricted likelihood comparisons.

## Gaussian block

Take any subset $G$ of endpoints with limits $a_j\ge2$, possibly
empty. Hold endpoints outside $G$ at truth for this lemma. Their
shape limits may be anywhere in $(L,U)$, including $(1,2)$.
Both shapes may be free. If some shapes are held, delete their
coordinates throughout.

Set $u_j=r_j h_j$ for $j\in G$, $v=\sqrt n(q-p)$, and $z=(u,v)$.
Use the normalized score and local total log gain
$$
 Z_n=\left(\left(\sum_i S_j(X_i)/r_j\right)_{j\in G},
                    \sum_i T(X_i)/\sqrt n\right),
 \qquad \Lambda_n(z)=n(F_n(h,q)-F_n(0,p)).
$$
Vectors are columns. Define $M_n(p)$ from (3) restricted to this
block by replacing each endpoint diagonal by $J_j$, then dividing
each endpoint row and column by $\sqrt{J_j}$. Let $M$ be its limit.
Every endpoint with $a_j=2$ has a unit diagonal and zero off-diagonal
entries in $M$. The remaining block is the ordinary information at
$a$ with endpoint scores scaled to unit variance, so $M$ is positive
definite.

**Lemma.** Under truth the score satisfies $Z_n\Rightarrow N(0,M)$.
Every compact set of $z$ is simultaneously feasible with probability
tending to one. On such sets,
$$
 \Lambda_n(z)=z^TZ_n-\tfrac12 z^TMz+o_P(1)                     \tag{7}
$$
uniformly through two derivatives. On each compact set the local
experiments converge in Le Cam distance to observation of $N(Mz,M)$.

**Proof.** For each $j\in G$, put $R_j=r_js_j$ and
$\zeta_j=(p_j-2)\log n/p_j$. Then
$$
 R_j^2=J_j s_j^{2-p_j}=(Dp_k/p_j)\log n\,g(-\zeta_j)\to\infty.
$$
For nonnegative $\zeta_j$ the factor $g(-\zeta_j)$ is at least
one. Otherwise $|\zeta_j|=o(\log n)$ and
$g(-\zeta_j)\ge(1-e^{-1})/(1+|\zeta_j|)$. For $0<\delta<1$ the
probability that any distance $Y_{ij}$ is below $\delta s_j$ is
at most $C_1\delta^{p_j}$ by direct integration, with a uniform
constant. Thus $r_j\min_i Y_{ij}\to\infty$ in probability.
In particular $Y_{ij}+h_j=Y_{ij}(1+o_P(1))$ uniformly in observations
and bounded local trials.

Truncate each $S_j$ to $Y_j\ge s_j$. The total discarded expected
absolute contribution after scaling is at most
$C_2 n s_j^{p_j-1}/r_j=C_2/R_j$. Each retained scaled summand
is bounded by $C_3/R_j$. For the diagonal variance and curvature
we need
$$
 \frac{E_p[S_j^2\mathbf1_{\{Y_j\ge s_j\}}]}{J_j}\to1,\qquad
 \frac{(p_j-1)E_p[Y_j^{-2}\mathbf1_{\{Y_j\ge s_j\}}]-D}{J_j}
                  \to1 .                                       \tag{8}
$$
For $a_j>2$ these follow by dominated convergence and (3). For
$a_j=2$ use
$$
 E_p[Y_j^{-2}\mathbf1_{\{Y_j\ge s_j\}}]
     = C\int_{s_j}^1 y^{p_j-3}\,dy+O(1).
$$
Indeed $(1-y)^{p_k-1}-1=O(y)$ near zero uniformly, and first inverse
moments are bounded. Both $(p_j-1)^2 C/(Dp_k)$ and
$(p_j-1)C/(Dp_k)$ tend to one since $1/B(2,a_k)=a_k(a_k+1)$.
Now $J_j\to\infty$, giving (8). The cross moments of distinct scores
with at most one inverse factor at each edge converge by domination
using shapes uniformly above one. This includes the product of the
two endpoint scores, and their products with the shape scores.
The summed normalized covariance after centering thus converges to
$M$. Bounded fourth moments of the log distances give Lindeberg for
the shapes. The scaled endpoint summands vanish uniformly, so the
vector triangular-array CLT and the discarded-part estimate prove
the score limit.

For (6) at truth the empirical first inverse moments converge in
probability to their limiting expectations by uniform integrability.
For the second inverse moment truncate as in (8). Since each retained
term is bounded by $1/s_j^2$ and has mean $O(J_j)$, its empirical
average divided by $J_j$ has variance $O(1/R_j^2)$. Between
$\delta s_j$ and $s_j$ the count is tight by the mass bound and
each contribution to this normalized average is at most
$1/(\delta R_j)^2$. Discard the remaining event at probability cost
$C_1\delta^{p_j}$, taking $n$ large and then $\delta$ small. Thus
$$
 ((p_j-1)m_{j,2}(0)-D)/J_j\to1
$$
in probability. Clearance gives relative $o_P(1)$ changes of both
empirical moments uniformly on bounded local sets. The local negative
Hessian therefore converges uniformly to $M$. Integration proves (7).

For clarity about changing support, write $P_{n,z}$ for a single law
at local parameter $z$. Recenter (7) at any bounded local reference
$z'$. The new true width differs by a factor $1+o(1)$ and the new
rates have ratios tending to one. Indeed on the shape box
$\|\nabla_p\log J_j\|\le C_4(1+\log n)$ by (4) and
$|g'/g|\le1$. Thus along convergent local pairs the likelihood ratio
on the reference support converges to the Gaussian shift ratio.
Its expectation is at most one, so the square roots are uniformly
integrable. Taking $n$th roots of the product affinities gives,
uniformly on compact pairs, for $H^2(P,Q)=1-\int\sqrt{dP\,dQ}$,
$$
 nH^2(P_{n,z},P_{n,z'})=\tfrac18(z-z')^TM(z-z')+o(1).           \tag{9}
$$
On each finite net use a common dominating reference with the largest
outward shift in each coordinate and unchanged shapes, adding this
trial if necessary. Under it the likelihood ratio vector converges
jointly by (7) with all component means equal to one in the sample
and limit. The [finite coupling and net proof](2026-12-14-geometry-transition.md#4-from-likelihood-convergence-to-experiment-convergence)
applies verbatim using (9), giving the claimed experiment convergence.

## Uniform coverage

Return to (2), taking $G=\{1,2\}$ and both shapes free. Let hats
denote a measurable global maximizing choice. Jointly,
$$
 \widehat z=(r_1\widehat h_1,r_2\widehat h_2,
                \sqrt n(\widehat q-p))^T
        =M^{-1}Z_n+o_P(1)\ \Rightarrow\ N(0,M^{-1}).           \tag{10}
$$
Indeed the sphere $\|z\|=K$ is feasible with high probability.
By (7) and positive definiteness the gain is negative everywhere
on it with probability arbitrarily close to one for sufficiently
large fixed $K$. All global maxima lie in the concavity ball with
high probability. A maximum beyond the sphere would give a
nonnegative value on it by concavity along the segment from truth.
Thus $\widehat z$ is tight. The shape constraints are eventually
inactive with high probability. Now solve the score equation using
the uniform gradient expansion. The same proof works on every
coordinate restriction at truth with the corresponding principal
submatrix of $M$.

In physical units put $\widehat w=\widehat r-\widehat\ell$,
where $\widehat r$ is the fitted right endpoint, and let
$V_n=M_n(\widehat q)^{-1}$ with (4) evaluated at the estimated
shapes. If the estimated information matrix is not positive definite,
return the whole parameter space. Otherwise, for a standard normal
$1-\gamma/2$ quantile $z_*$, use the marginal intervals centered
at the fitted coordinates with half-widths
$$
 z_*\,\widehat w\,\frac{\sqrt{(V_n)_{h_j h_j}}}{r_j(\widehat q)}
 \quad\text{for endpoint }j,\qquad
 z_*\,\frac{\sqrt{(V_n)_{q_j q_j}}}{\sqrt n}
 \quad\text{for shape }j .
$$
Here $r_j(q)$ denotes the function in (4). For a joint Wald set
form the vector of candidate errors with outward endpoint signs,
using $(\ell-\widehat\ell,\widehat r-r)/\widehat w$ multiplied
componentwise by the estimated endpoint rates and
$\sqrt n(\widehat q-q)$ for shapes. On any chosen coordinates
use its quadratic form with the inverse of the corresponding
principal submatrix of $V_n$ and the $\chi^2$ cutoff of that dimension.

For any one of these procedures, or inversion of the profile
likelihood ratio for any fixed subset of coordinates, the resulting
set $C_n$ for the target $\tau$ satisfies
$$
 \sup_{\text{truths in (2)}}
 \big|P^n\{\tau\in C_n\}-(1-\gamma)\big|\longrightarrow0
 \qquad(0<\gamma<1).
$$
For the Wald sets use $\widehat w/w_0\to1$, (10), and the derivative
bound after (8) giving $r_j(\widehat q)/r_j(p)\to1$ and
$M_n(\widehat q)\to M$ in probability. For profile likelihood
compare twice the unrestricted minus restricted total log likelihood
to the $\chi^2$ quantile with degrees of freedom equal to the number
of tested coordinates. Equations (7) and (10) for both fits reduce
the statistic to the difference of twice the corresponding Gaussian
quadratic maxima up to $o_P(1)$. After whitening, this is squared
projection onto the orthogonal complement of the restricted linear
space, with the indicated limiting law. Each calculation applies
along every subsequence with converging shapes. Compactness of the
shape range and exact normalization of the endpoints yield uniformity.
No procedure needs to estimate a regime label or the band width
$\varepsilon_n$. A fixed fractional limit below two requires the
[Poisson analysis](2026-12-14-twobeta-poisson.md).
