# Generalized beta with held upper shape at its two continuous faces

Written pointwise proofs for two additional laws in the [weak closure](beta.md#generalized-beta).
See the [PGW and power-only corollaries](beta.md#three-pointwise-corollaries) for three other fits.


Here $q>1$ is held and $b,p,a$ are free. The endpoint is estimated
in both experiments. To work with distances put $W=-\log X$,
$s=-\log b$, $\lambda=pa$. The ordinary law has density
$\lambda k_p(\lambda(W-s))$ with the kernels in the
[compact shape proof](../asymptotics-coverage/beta.md#a-compact-shape-space-and-exclusion-of-escapes).
The two limits $p=0,\infty$ correspond respectively to
$W=s+E/\lambda$ and $W=s+G_q/\lambda$.

On any nonconstant sample this extended likelihood attains a maximum
equal to the ordinary supremum. Use the same bound
$\log(A_q\lambda)-\lambda(\bar W-s)/2$ on the mean log likelihood
and upper semicontinuity on the resulting compact set. At exponential
contact approach with $s$ decreased by $\sqrt p$ at fixed rate as
$p\downarrow0$, so the powered contact factor tends to one.
At the gamma face use $p\to\infty$. To select measurably, use compact
exhaustions separately in the ordinary and gamma models and compare
their suprema with the explicit best exponential, taking the first
attaining box or face. For iid data from either face at $(s_0,\lambda_0)$
the same empirical Portmanteau proof as in the compact shape argument
forces all competitive fits to that very face and to
$(s_0,\lambda_0)$ almost surely. The true average log likelihood
has a finite limit, the support and tail slope identify location and
rate, and both shape ends are distinguishable by contact and tail.
In what follows define statistics arbitrarily on events of vanishing
probability where the competing remote face wins.

## Gamma truth with a moving endpoint

Use $Y=W-s_0$, $d=s_0-s$, $r=\lambda+(q-1)a/2$, $u=a^2$.
Near truth the constrained domain is $u\ge0$, subject to $Y_i+d>0$.
At $u=0$ use the gamma rate $r$. By the
[exact squared-power chart](../evaluations/2026-12-13-genbeta-gamma.md)
the log density on $W$ is
$$
 (q-1)\log y-r y+(q-1)K(uy^2)-A(r,u),\qquad y=Y+d,
 \qquad K(v)=\log\frac{\sinh(\sqrt v/2)}{\sqrt v/2}.
$$
Here $K(0)=0$ and $A$ normalizes the kernel. The smooth part and its
first three derivatives on a compact local box have polynomial bounds
in $Y$, since the first three derivatives of $K$ are bounded and
$K(v)\le\sqrt v/2$. Take $u$ small enough that the integrand in
$A$ and its derivatives through order three have a common polynomial
times exponential tail bound. Thus all smooth uniform laws used in the
[held-edge proof](../asymptotics-coverage/beta.md#why-a-local-limit-applies-to-every-global-fit)
apply under the gamma truth with these polynomial envelopes. The
singular log term and its one-sided curvature bound are unchanged.

Use a regular coordinate block $\nu=(d,r)$ if $q>2$, and $\nu=r$
otherwise. The joint score for $(\nu,u)$ at truth is obtained from
$$
 S_d=(q-1)/Y-\lambda_0,\quad S_r=q/\lambda_0-Y,\quad
 S_u=\frac{q-1}{24}\{Y^2-q(q+1)/\lambda_0^2\}
$$
by omitting $S_d$ when $q\le2$. Its covariance $I$ is positive
definite by independence modulo constants of the indicated powers.
The information identity follows by differentiating normalization
and, when $q>2$, integrating by parts at the moving edge.
Write $G\sim N(0,I)$,
$$
 J=I_{uu}-I_{u\nu}I_{\nu\nu}^{-1}I_{\nu u},\qquad
 R=G_u-I_{u\nu}I_{\nu\nu}^{-1}G_\nu,\qquad U=R_+/J .
$$
Then jointly
$$
 (\sqrt n(\hat\nu-\nu_0),\sqrt n\hat u,\mathbf1_{\hat u>0})
 \Rightarrow (I_{\nu\nu}^{-1}(G_\nu-I_{\nu u}U), U,\mathbf1_{R>0}).
$$
For $q\le2$ append the independent endpoint limit for $\hat d$ in
the [one-edge theorem](../asymptotics-coverage/beta.md#one-theorem-for-24-rows)
with $C=\lambda_0^q/\Gamma(q)$ and the same normalization there.
In particular the gamma selection probability tends to one half.
On the finite branch $n^{1/4}\hat a$ and $\hat p/n^{1/4}$ have
conditional limits $\sqrt U$ and $\lambda_0/\sqrt U$ given $R>0$.
Recover $\hat\lambda=\hat r-(q-1)\hat a/2$ and
$\hat b=b_0 e^{\hat d}$.

For detail on the constraint, the clipped Hessian proof gives strictly
negative curvature of order $n$ uniformly on a fixed feasible box,
including one-sided derivatives at $u=0$. At $q>2$ use the root-$n$
quadratic expansion on the half-ball, with the endpoint pole controlled
by $\max_i1/(\sqrt nY_i)=o_p(1)$ as in the one-edge proof.
The quadratic and its restriction to $u=0$ give the projected law
and the sign of the inward score as in the [held-shape Gompertz proof](beta.md#held-shape-at-power-transformed-gompertz-truth).
For $q\le2$ profile over $(r,u)$ on a small half-ball for each
bounded feasible $z=r_n d$, $r_n=n^{1/q}$ or $\sqrt{n\log n}$
at two. Uniformly in $z$, the smooth score changes by $O_p(n/r_n)$
at truth. Thus the same curvature bound gives a root-$n$ profile fit,
interior to the ball except possibly at $u=0$. The normalized score
and Hessian on bounded local windows give the stated quadratic limit
uniformly in $z$. At the restricted fit $u=0$ the normalized inward
score is the efficient residual $R$ with the normalized sample score
in place of $G$, plus $o_p(1)$ uniformly. Its sign decides positivity
of $u$ by strict concavity. The derivative of the profile in $z$ is
the partial derivative at its unique fit, by the envelope theorem.
The smooth errors in this derivative remain
$O_p(\sqrt n/r_n+n/r_n^2)$, so the same bracketing proof as for the
[direct joint laws](../asymptotics-coverage/beta.md#direct-derivation-of-the-joint-laws)
gives the endpoint root and independence. In particular the score
components in the regular block are bounded at zero and polynomial
at infinity, sufficient for both joint CLTs and rare-cell separation.
This constructs the global maximizer by strict concavity and the
previous confinement.

## Power truth with a moving endpoint

At exponential truth $W=s_0+E/\lambda_0$, the sharp fit uses
$\tilde s=W_{(1)}$, $\tilde\lambda=1/(\bar W-W_{(1)})$. The
competition with the ordinary model now involves optimizing the
clearance from the sample minimum. Use coordinates
$$
 h=n\lambda_0(W_{(1)}-s),\qquad
 \tau=n\lambda_0/a,\qquad \rho=\lambda/\lambda_0,
 \qquad p=\rho\tau/n.
$$
For the exponential fit $h=\tau=0$. Let $D_1=0$ and
$D_2,D_3,\ldots$ be the ordered arrivals of a unit-rate Poisson
process on $(0,\infty)$. Define
$$
 \beta=q-1,\quad \kappa=\psi(q)-\psi(1),\quad
 g(x)=-\log(1-e^{-x}),\qquad
 F(h,t)=\kappa t-h-\beta\sum_{i\ge1}g((D_i+h)/t)
 \quad(h,t>0).
$$
Add the isolated choice of the sharp fit with value $F(0,0)=0$.
Let $(H,T)$ be its almost surely unique maximizer over these choices.
Then for independent $E_*\sim\operatorname{Exp}(1)$ and $G\sim N(0,1)$,
also independent of the arrivals, the joint limit is
$$
 \left(n\lambda_0(\hat s-s_0),\hat\tau,n\hat p,
       \sqrt n(\hat\rho-1),\mathbf1_{\text{sharp wins}},
       L_{\max}-L_{\rm sharp}\right)
 \Rightarrow
 \left(E_*-H,T,T,G,\mathbf1_{T=0}, F(H,T)\right).
$$
Here $L$ is total log likelihood. Both selection probabilities are
strictly positive. The endpoint is $\hat b=e^{-\hat s}$, and
$\hat a/n$ has conditional limit $\lambda_0/T$ on finite selection.

**Exact comparison.** For $D_{i,n}=n\lambda_0(W_{(i)}-W_{(1)})$
the ordinary gain over the sharp fit at the same rate is
$$
 F_n(\rho,h,t)=nA(\rho t/n)-\rho h
  -\beta\sum_{i=1}^n g((D_{i,n}+h)/t),\qquad
 A(p)=\log\frac{\Gamma(q+p)}{\Gamma(q)\Gamma(1+p)} .
$$
The sharp fit at rate ratio $\rho$ loses
$n[\rho/\tilde\rho-1-\log(\rho/\tilde\rho)]$ against the optimum
$\tilde\rho=\tilde\lambda/\lambda_0$. We have $A(p)=\kappa p+O(p^2)$
near zero and $A(p)\le\kappa p$ by decreasing trigamma.
Also
$$
 \kappa=\int_0^\infty [1-(1-e^{-x})^\beta]dx
$$
by the digamma difference integral. These facts give uniform
exclusions of both ends of the search in $t$.

**Excluding small and large widths.** Couple the ordered excesses by
$D_{1,n}=0$ and $D_{i,n}=\sum_{j=2}^i n(D_j-D_{j-1})/(n-j+1)$,
using exponential spacings. Almost surely $D_i/i\to1$ and
$D_i\le D_{i,n}\le nD_i/(n-i+1)$. For the global fits on this coupling use consistency in probability
and extract a further almost sure subsequence from every subsequence.
All the following exclusions hold along that further subsequence.

Any ordinary winner must have $F_n\ge0$, hence $h/t\le\kappa$.
Writing $w=h/t$, the first point alone gives
$F_n\le\rho\kappa t-\beta g(\kappa)$, strictly negative for
sufficiently small $t$ and $\rho$ near one. For $t\to\infty$
along a putative sequence of winners we have $t/n\to0$ and
$\rho\to1$ by consistency. Pass to $w\to w_0\in[0,\kappa]$.
For $0<\epsilon<M$ the points with
$\epsilon t\le i\le Mt$ obey $D_{i,n}/t=i/t+o(1)$ uniformly.
Use their Riemann sum as a lower bound on the penalty, then let
$\epsilon\downarrow0,M\uparrow\infty$. With
$\phi(x)=(1-e^{-x})^\beta$ we obtain
$$
 \limsup F_n/t\le\kappa-w_0-\beta\int_{w_0}^\infty g(x)dx
 =-\int_0^{w_0}\phi(x)dx
   -\int_{w_0}^\infty[\beta g(x)-(1-\phi(x))]dx<0.
$$
The last inequality uses $-\log u>1-u$ for $0<u<1$.
Finally $h$ cannot approach zero on a compact positive $t$ interval
because $g(h/t)$ diverges. These arguments apply also to $F$ itself
with $D_i$ in place of $D_{i,n}$. Thus a positive or tying finite
winner is attained inside the quadrant, and prospective sample
winners lie in a common random compact subset there on the almost sure
subsequence. The series converges uniformly there by exponential
decay. On each such compact $F_n\to F$ uniformly as $\rho\to1$.

**Uniqueness and exact decision.** Conditional on all arrivals other
than $D_j$, $j\ge2$, the missing point is uniform between its
neighbors. As a function of this point the optimal value is finite
and nondecreasing, hence differentiable almost everywhere. At
differentiability every maximizing choice must have the same partial
derivative by the touching inequality. That derivative is zero for
the sharp fit and
$$
 \frac{\beta}{t(\exp((D_j+h)/t)-1)}
$$
for an ordinary choice. Simultaneously for every $j\ge2$ these
derivatives therefore coincide for all winners. This excludes sharp
ties, and taking log slopes along $D_j\to\infty$ identifies $t$,
then $h$. For positive probability of a finite win, take
$0<w<\kappa$, $h=wt$ and $t$ fixed large enough that the first
point penalty is less than $(\kappa-w)t$. Require no arrivals up to
a sufficiently large cutoff. The conditional mean penalty beyond it
can be made arbitrarily small, so there is positive probability of a
strict gain. For a sharp win choose $\epsilon>0$ small enough that
the preceding strict integral bound remains negative uniformly for
$0\le w\le\kappa$ when the penalty integral is divided by
$1+\epsilon$. This is possible by continuity on the compact interval.
With positive probability $D_i\le(1+\epsilon)(i-1)$ for every $i$.
Indeed require a long initial run of increments below $1/2$, then
use independence and the almost sure finite supremum of the remaining
random walk with negative drift after subtraction of $1+\epsilon$ per
step. On this event the sum starting at $D_1=0$ dominates the left
Riemann integral $t\int_w^\infty g(x)dx/(1+\epsilon)$. Thus no
ordinary choice can tie or win.

Every ordinary global fit is interior in $\rho$. Its rate equation
differs from the sharp one by $tA'(\rho t/n)-h$, bounded on the
localized windows, so $\hat\rho-\tilde\rho=O_p(1/n)$ and the sharp
rate loss is $o_p(1)$. Conversely each fixed trial can use
$\tilde\rho$. The compact comparisons and absence of ties imply
argmax convergence including the exact decision, by subsequence
extraction. In particular if the sharp fit wins in the limit, an
ordinary sample winner along any further subsequence would give a
nonnegative ordinary limiting value on the localized compact, a
contradiction. The minimum is independent of all excesses with
$n\lambda_0(W_{(1)}-s_0)$ unit exponential. Also
$1/\tilde\rho=D_n/n$ on the coupling, by summing the spacings.
Hence $\sqrt n(\tilde\rho-1)$ has a standard normal limit
independent of every fixed initial segment of increments by the CLT,
and jointly with any measurable function of all arrivals by bounded
conditional-expectation approximation. This gives the claimed joint law.
