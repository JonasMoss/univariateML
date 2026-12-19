# A stationary score scan on the generalized beta ridge

Written proof, 13 December 2026. The result concerns a fixed upper
endpoint $b$ in the [generalized beta](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
and the truth $q=1$. It supplies the central score maximum, including
the optimizing power, its sign of departure in $q$, and the joint
regular score. The [ridge theorem](2026-12-13-genbeta-ridge.md)
uses this result after reducing the profile and excluding the outer
power ranges. Lean verifies [the scan bounds needed for selection](../asymptotics-coverage/ridge.md),
the stationary kernel constants and the [full-window Gumbel height](../asymptotics-coverage/extremes.md).
The Lean proof uses finite signed comparisons and local cosine bounds.
The [joint estimator law](../asymptotics-coverage/marks.md) is now
proved directly in Lean. The strong coupling and the full claim about
all near-maximizers in this note remain written results.

## Statement

Let $\lambda_0$ be the true product of shape1 and shape3. Put
$Y_i=\lambda_0\log(b/X_i)$, iid standard exponentials. In these units
$a$ is shape3 divided by $\lambda_0$ and the rate parameter is
$\lambda=pa$ with truth one. Use natural logarithms and write
$$
 f(x)=\log(1-e^{-x}),\quad I=2\zeta(3),\quad L=\log n,\quad
 J_n=[C\log L,L-C\log L],
$$
with any fixed $C>4$. Define, for $a=e^t$,
$$
 X_n(t)=\sqrt{\frac{a}{nI}}\sum_{i=1}^n
     \{f(aY_i)-E f(aY_i)\},\qquad
 Z_n=\frac1{\sqrt n}\sum_{i=1}^n(1-Y_i).                      \tag{1}
$$
At $(\lambda,q)=(1,1)$ and fixed $a$ the centered summand is the score
for **increasing** $q$. Indeed the log density in $Y$ depends on $q$ through
$(q-1)f(aY)-\log B(\lambda/a,q)$.

**Theorem.** Put
$$
 \kappa^2=\frac{\zeta(2)}{\zeta(3)}-\frac54,\qquad
 b_L=\log(L\kappa/\pi),\qquad
 M_n=\max_{t\in J_n}X_n(t)^2/2.
$$
For any measurable $\widehat t\in J_n$ attaining $M_n$ up to $o_p(1)$,
$$
 \left(M_n-b_L,\ \widehat t/L,\ \operatorname{sign}X_n(\widehat t),\ Z_n\right)
 \ \Longrightarrow\ (G,U,\varepsilon,Z).                      \tag{2}
$$
The four limiting variables are independent. They are standard
Gumbel with CDF $\exp(-e^{-x})$, uniform on $(0,1)$, a fair sign
and standard normal, respectively. The same holds replacing $M_n$
by the value at $\widehat t$. There is **no** iterated logarithm
correction beyond $\log L$ in the centering for this half square.

More strongly, for any nonnegative $r_n=o_p(1)$, with probability
tending to one all points of
$$
 \mathcal A_n=\{t\in J_n:X_n(t)^2/2\ge M_n-r_n\}
$$
have the same sign of $X_n$, and
$\operatorname{diam}(\mathcal A_n)=o_p(1/\sqrt{\log L})$.
Thus their powers have ratio tending to one uniformly. These
conclusions apply also to near-maximizers of a criterion differing
from $X_n^2/2$ by a common random constant and uniform $o_p(1)$
on $J_n$.

## 1. Simultaneous Gaussian approximation

We use the following form of the **Komlós–Major–Tusnády empirical
distribution theorem** (Komlós, Major and Tusnády, *An approximation
of partial sums of independent RV's, and the sample DF. I*, 1975,
and Bretagnolle and Massart, *Hungarian constructions from the
nonasymptotic viewpoint*, 1989). For an iid uniform sample with
empirical CDF $F_n^U$ there is a coupling with a standard Brownian
bridge $\mathbb B_n$ such that
$$
 \sup_{0\le u\le1}
 \left|\sqrt n(F_n^U(u)-u)-\mathbb B_n(u)\right|
              =O_p(\log n/\sqrt n).
$$
Only this single-sample-size statement is used. The bridges need
not be the same across $n$. Below we derive the Gaussian extreme
law directly.

Apply the theorem to $1-e^{-Y_i}$. Write $W$ for white noise on
$(0,\infty)$ with Lebesgue control, and $W(h)=\int h(y)\,dW(y)$
for $h\in L^2$. Suppress the dependence on $n$. We can represent
the coupled bridge integral for a function $g(Y)$ as
$$
 \mathcal B(g)=W(e^{-y/2}g(y))-E[g(Y)]\,W(e^{-y/2}).
$$
Indeed the bridge is the centered Gaussian integral on the subspace
of mean-zero functions of the uniform variable. Adjoin an independent
standard normal in the constant direction and use the exponential
quantile transformation. In particular
$Z^0=W(e^{-y/2}(1-y))$ is standard normal.

We claim the coupling gives
$$
 \sup_{t\in J_n}|X_n(t)-\sqrt{a/I}\,\mathcal B(f(a\,\cdot))|
 = O_p(L^{2-C/2}+L/n),\qquad
 Z_n-Z^0=O_p(L^2/\sqrt n).                                   \tag{3}
$$
The singularity of $f$ prohibits applying the bridge bound by
parts on the entire interval without truncation. Clamp $Y$ from
below at $\epsilon=n^{-3}$ in $f(aY)$, and from above at $3L$ in
$1-Y$. The two clamped functions are monotone with total variation
$O(L)$ uniformly for $a\ge1$. Integration by parts against the
empirical process and the bridge costs $O_p(L^2/\sqrt n)$ before the
$\sqrt{a/I}$ normalization. Now $a\le n/L^C$. The clamps change no
observation with probability $1-O(n^{-2})$. Since
$0<xf'(x)=x/(e^x-1)\le1$, the lower clamp changes the function by
at most $\log(\epsilon/y)$ on $0<y<\epsilon$, and its expectation
by at most $\epsilon$. The upper clamp costs $e^{-3L}$ in expectation.
The corresponding changes in the centered empirical sums normalized
as in (1) are negligible at the rates in (3).

The Gaussian change for the lower clamp has standard deviation
$O(\sqrt{a\epsilon})=O(1/n)$ after normalization, since
$\int_0^\epsilon\log^2(\epsilon/y)\,dy=2\epsilon$. The same bound
holds for its $t$ derivative, by differentiating $\sqrt a$ and
using the bound on $xf'(x)$. The expected supremum is therefore
$O((1+L)/n)$ by integrating the expected absolute derivative from
the left endpoint. This argument uses the absolutely continuous
version obtained by integrating the $L^2$ derivative of the
deterministic kernel and applying stochastic Fubini. For the upper
clamp the Gaussian error has standard deviation $O(n^{-3/2})$.
This proves (3).

Next put $k_t(y)=\sqrt{a/I}\, f(ay)$. The stationary approximation
is $W(k_t)$. The difference due to the factor $e^{-y/2}$ has
standard deviation $O(1/a)$ because $1-e^{-y/2}\le y/2$ and
$x f(x)$ is square-integrable. The bridge centering term has
standard deviation $O(1/\sqrt a)$ by integrability of $f$. Both
bounds hold also for the $t$ derivative by replacing $f(x)$ with
$f(x)/2+xf'(x)$. Integrating these derivative bounds from
$C\log L$ to infinity gives a uniform $O_p(L^{-C/2})$ error.
Finally
$$
 \left|\operatorname{Cov}(W(k_t),Z^0)\right|
   =|\langle k_t,e^{-y/2}(1-y)\rangle|=O(1/\sqrt a).
$$
Replace the white noise coordinate $Z^0$ by an independent standard
normal in the process $W(k_t)$ only. The resulting process $X(t)$
has the same law as $W(k_t)$, is independent of $Z^0$, and the
change is uniformly $O_p(L^{-C/2})$. We have proved
$$
 \sup_{t\in J_n}|X_n(t)-X(t)|=o_p(1/\sqrt{\log L}),\qquad
 Z_n-Z^0=o_p(1).                                               \tag{4}
$$

## 2. The stationary process and its constants

Changing variables $y=e^v$ in the white noise integral gives
$$
 X(t)\ \stackrel{\rm law}{=}\ \int_{\mathbb R} h(v+t)\,dW_1(v),
 \qquad h(v)=e^{v/2} f(e^v)/\sqrt I ,
$$
with $W_1$ white noise on the real line. This is a centered stationary
Gaussian process. The variance is one since
$$
 \int_0^\infty f(x)^2\,dx
 =\int_0^1\frac{\log^2 u}{1-u}\,du=2\zeta(3)
$$
by $u=1-e^{-x}$ and the geometric series. Its derivative variance is
$$
 \begin{aligned}
 \|h'\|_2^2
 &=I^{-1}\int_0^\infty\{f(x)/2+xf'(x)\}^2\,dx\\
 &= I^{-1}\int_0^\infty x^2/(e^x-1)^2\,dx-1/4
 =\kappa^2>0 .
 \end{aligned}
$$
Here integration by parts gives $\int xff'=-I/2$, and the last
integral is $2\sum_{j\ge2}(j-1)/j^3=2(\zeta(2)-\zeta(3))$.

Every fixed derivative of $h$ is $O((1+|v|)e^{v/2})$ at
$-\infty$ and decreases faster than exponentially at $+\infty$.
This follows from $f(x)=\log x+O(x)$ with an analytic correction
at zero, and the exponential series at infinity. Thus $X$ has
smooth versions by the integrated derivative argument in step 1.
Its correlation function $r(t)=\langle h,h(\cdot+t)\rangle$
tends to zero at infinity by approximation by compactly supported
functions. We have $|r(t)|<1$ for $t\ne0$, since otherwise $|h|$
would be periodic. At zero,
$$
 r(t)=1-\kappa^2 t^2/2+O(t^4),\qquad
 r'(t)=-\kappa^2t+O(t^3).                                    \tag{5}
$$

## 3. High excursions on one block

For fixed $x\in\mathbb R$ take
$$
 u=u_L(x)=\sqrt{2(b_L+x)},\qquad B=(\log L)^2 .
$$
On $[0,B]$ let $N_\sigma$ count upcrossings of $u$ by $\sigma X$
for $\sigma\in\{+1,-1\}$, and $N=N_++N_-$. We show
$$
 E N_\sigma=B\frac{\kappa}{2\pi} e^{-u^2/2}
            =\frac{B}{2L}e^{-x},\qquad
 E[N(N-1)]=o(B/L).                                            \tag{6}
$$

Here are details of the crossing arguments. For any fixed finite
block and level, with probability one there are no tangencies.
On $\sup|X''|\le K$, a tangency implies that some point of a mesh
of spacing $d$ lies within $Kd^2$ of the level in value. The
probability bound from the marginal densities tends to zero as
$d\downarrow0$, then let $K\uparrow\infty$. Endpoint hits have
probability zero too. Hence the level hits are isolated and finite
on the compact block. Counting below-to-above transitions on
successive dyadic refinements gives increasing counts converging
to the upcrossing count almost surely. For a mesh interval of
length $d$, the transition probability divided by $d$ tends to
$\phi(u)E[(X'(0))_+]$, where $\phi$ is the standard normal density
and $v_+=\max(v,0)$. Indeed the joint density of
$X(0)$ and $(X(d)-X(0))/d$ tends to that of independent normals
of variances $1,\kappa^2$. For positive increment quotient $z$ the
starting value must be in $[u-dz,u]$. After division by $d$ the
integrand in $z$ is bounded by $C_1 z e^{-c z^2}$ for small $d$
by uniform nonsingularity. Monotone convergence of the counts
now gives the first identity in (6) for either sign, and the
formula works for any finite interval length.

For the second bound, at separation $w>0$ set
$P=\sigma X'(0)$, $Q=\tau X'(w)$ and
$V=(\sigma X(0),\tau X(w))$. Write
$$
 H_{\sigma\tau}(w)
 =p_V(u,u)\, E[P_+ Q_+\mid V=(u,u)] .
$$
Then
$$
 E[N(N-1)]
 \ \le\ 2B \sum_{\sigma,\tau}\int_0^B H_{\sigma\tau}(w)\,dw .  \tag{7}
$$
To see this, the measures
$(2\eta)^{-1}\mathbf 1_{\{|\sigma X-u|<\eta\}}(\sigma X')_+\,dt$
converge weakly to the counting measures of upcrossings as
$\eta\downarrow0$, by local monotonicity at every hit. Integrate
the product of two such measures over ordered pairs with separation
greater than $\delta>0$. Weak convergence on this open set gives
a lower bound on the limit inferior by the corresponding count.
Fatou's lemma gives the same inequality in expectation. On
$\delta\le w\le B$ the value covariance is uniformly nonsingular,
so conditioning on the values and taking $\eta\downarrow0$ gives
the density times conditional expectation above, by bounded
convergence. The Gaussian conditional means and covariances are
continuous and bounded there for values in a fixed neighborhood of
$(u,u)$. Sum over signs, account for both time orders, and let
$\delta\downarrow0$. The two signs cannot hit the positive level
at the same time. This proves (7).

For fixed small $w_0>0$ there is a $\rho<1$ bounding $|r(w)|$
for $w\ge w_0$. The bivariate density at equal levels is
$$
 p_V(u,u)=\frac{\exp\{-u^2/(1+\sigma\tau r(w))\}}
                     {2\pi\sqrt{1-r(w)^2}}.
$$
On $[w_0,B]$ the conditional means are $O(u)$ and the variances
are bounded. The integral of $H_{\sigma\tau}$ there is
$O(B(1+u^2)e^{-u^2/(1+\rho)})=o(1/L)$.

For $0<w<w_0$ and like signs, by Gaussian regression the conditional
means are opposite, $-ur'(w)/(1+r(w))$ and its negative. Both
conditional variances are
$\kappa^2-r'(w)^2/(1-r(w)^2)=O(w^2)$ by (5).
Since $P_+Q_+\le(P+Q)^2/4$, the conditional product expectation
is $O(w^2)$. The density is bounded by
$C_2 w^{-1}\exp(-u^2/2-c u^2 w^2)$, so the integral is
$O(e^{-u^2/2}/u^2)=o(1/L)$. For opposite signs the means are
$O(u/w)$ and the variances bounded. The integrand is then bounded by
$C_3 w^{-1}(1+u^2/w^2)\exp(-c u^2/w^2)$.
Its integral is $o(1/L)$ by taking $w_0$ small enough, with $c>0$
fixed from (5). This proves (6).

The probability of already exceeding $u$ in absolute value at the
left endpoint is $O(1/(Lu))$. Using (6), the probability of an
exceedance by a given sign anywhere in the block is therefore
$\frac{B}{2L}e^{-x}(1+o(1))$. The probability of exceedances by
both signs, or of two distinct excursions of $|X|$ above $u$, is
$o(B/L)$. These estimates hold also if $x$ is replaced by $x+o(1)$.

## 4. Independent blocks and the winning marks

Put $R=20\log L$. Pack $J_n$ from the left with blocks of length
$B$ separated by gaps of length $3R$, discarding any final fragment.
Their number $m$ is asymptotic to $L/B$. The omitted intervals
in $[0,L]$ have total length $o(L)$ and number $O(m)$. By the
expected crossing count and the endpoint bound, with probability
tending to one none of them reaches $u_L(x)$ in absolute value
for any one fixed $x$. For that same level, with probability
tending to one no block endpoint reaches it, and every retained
block has at most one excursion above it in absolute value, by (6).

In the white noise representation take $W_1$ independent of $Z^0$,
as furnished by the coordinate replacement in step 1. Multiply $h$
by a smooth cutoff equal to one on $[-R+1,R-1]$ and zero off
$[-R,R]$, with uniformly bounded first derivative. Write $h_R$ for
the resulting kernel and $X_R$ for the process using it with the same
noise. The restrictions of $X_R$ to the blocks are iid after translation,
since they use disjoint white noise intervals. By the kernel bounds,
$$
 \|h-h_R\|_2+\|h'-h_R'\|_2=O((1+R)e^{-R/2}).
$$
Integrating the expected absolute derivative gives on any block $D$
$$
 E\sup_D |X-X_R|=O((1+B)(1+R)e^{-R/2}).
$$
Thus the probability of error above $L^{-1}$ on one block is $o(B/L)$,
and on the union it is $o(1)$. Squeezing between levels
$u_L(x)\pm L^{-1}$ transfers the single-sign and simultaneous two-sign
exceedance estimates of step 3 to $X_R$.

For each block place one point at its midpoint divided by $L$, with
height $\max_D X_R^2/2-b_L$ and sign of $X_R$ at a maximizer
(break ties by taking the first). The probability of height above $x$
and any specified sign is asymptotic to $B e^{-x}/(2L)$, since a
difference from that sign's exceedance event requires both signs
to exceed. The points above any fixed lower height converge to
Poisson points with intensity
$$
 ds\,e^{-x}dx\,\tfrac12(\delta_{+1}+\delta_{-1})(d\sigma),
 \qquad 0<s<1 .                                               \tag{8}
$$
Indeed for finitely many disjoint rectangles of locations, heights
and signs, subtract the exceedance probabilities at the height
endpoints. The per-block probabilities $p_{ij}$ for rectangle $j$
are uniformly $O(B/L)$ and sum over blocks $i$ to its limiting
intensity, by the asymptotically uniform midpoint grid. The count
generating function is $\prod_i(1+\sum_j p_{ij}(z_j-1))$, which
tends to the product of Poisson generating functions. These rectangle
counts give convergence of the finite configurations above the
cutoff, with tight upper heights by the same exceedance bound.

It follows that the top height and its location and sign converge to
$(G,U,\varepsilon)$ as in (2), jointly with the independent $Z^0$.
In fact the limiting void probability above $x$ is $\exp(-e^{-x})$,
and the product intensity gives independent uniform and fair marks
for the highest point. The top two heights converge jointly to the
top two Poisson heights. To justify the ordering, first restrict
to heights above $-A$ where the limit has finitely many points and
no ties, then let $A\to\infty$ so that the probability of fewer
than two points vanishes. In particular the top gap is larger
than any nonnegative $o_p(1)$ error with probability tending to one,
even for errors dependent on the sample.

The crossing estimate on $[0,L]$ gives
$\sup_{[0,L]}|X|=O_p(\sqrt{\log L})$ by taking a level such as
$2\sqrt{\log L}$. Thus (4) makes the half squares of $X$ and $X_n$
uniformly $o_p(1)$ apart on $J_n$. The same holds for $X$ and
$X_R$ on the retained blocks. Choose $A$ large so the probability
of the top block height exceeding $-A+1$ is arbitrarily close to
one for large $n$. The omitted intervals stay below level
$u_L(-A)$ in absolute value for $X$ with probability tending to
one. By the top gap, **all** of $\mathcal A_n$ then lie in the
winning block, apart from events of arbitrarily small probability.
They are in its sole excursion of $|X|$ above $u_L(-A)$.
Their signs agree with the winning sign for $X_R$, since its
maximizer belongs to the same excursion and the couplings preserve
sign there. Their rescaled locations are within $B/L$ of the
winning midpoint. Letting $A\to\infty$ and using (4) proves (2)
and the simultaneous sign assertion.

## 5. Width of the nearly maximizing set

For fixed $A$ put $u=u_L(-A)$ and $T=X''+\kappa^2 X$. At every
fixed time $T$ and $X$ are independent by Gaussianity and (5).
We claim that with probability tending to one
$$
 \sup_{\{t\in[0,L]: |X(t)|\ge u\}} |T(t)|\le \kappa^2 u/2.
$$
Both $X'$ and $T'$ have suprema in absolute value
$O_p(\sqrt{\log L})$ on this interval. Indeed for either process
$F$ bound its supremum on $[j,j+1]$ by
$|F(j)|+\int_j^{j+1}|F'|$. The square of this bound has a uniform
exponential moment at a sufficiently small positive argument, by
Jensen and the Gaussian marginals. Use a union bound on unit
intervals. Consequently a violation of the claim implies, except
on a set of vanishing probability, a point of a mesh of spacing
$(\log L)^{-2}$ with
$|X|\ge u-1/u$ and $|T|\ge\kappa^2 u/3$. At each point independence
bounds this probability by $O(L^{-1} e^{-c u^2})$ for some $c>0$
(and it is zero for degenerate $T$). Summing over the mesh proves
the claim.

On the winning excursion from step 4 the sign is constant and
$(|X|)''\le-\kappa^2 u/2$. There is an interior maximum $t_*$,
since both endpoints of the block are below the level. For every
$t$ in the excursion,
$$
 X(t_*)^2/2-X(t)^2/2
       \ \ge\ \kappa^2 u^2 |t-t_*|^2/4 .
$$
For all $t\in\mathcal A_n$ the left side is uniformly $o_p(1)$
by the half-square approximation and the definition of $r_n$.
Since $u\sim\sqrt{2\log L}$, taking $A$ arbitrarily large as above
proves the diameter assertion. A common additive term cancels from
criterion gaps, and a uniform $o_p(1)$ perturbation increases the
tolerance by at most twice its supremum norm. This gives the last
assertion of the theorem.
