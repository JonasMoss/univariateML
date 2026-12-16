# Tukey lambda below one half, including the logistic and lower-bound cases

Written proof, 13 December 2026. This supplements the existing
[regular Lean results](2026-12-04-asymp-heavy-report.md) with one
argument through shape zero and at the active lower shape bound.
It also covers the regular positive shapes whose support moves.
The [16 December Lean results](../asymptotics-coverage/pointwise-tools.md#tukey-estimator-laws)
give existence and uniqueness with probability tending to one, the
estimator expansion, the joint limit with doubled likelihood gain and
the limiting frequency of exact contact. They also extend the estimator
law to near fits. Almost sure eventual existence and identification of
the quadratic gain with named chi-square laws remain written here.

## Statement

Use independent observations with quantile
$$
 T(u;\theta)=\mu+\sigma Q_\lambda(u),\qquad
 Q_l(u)=\int_{1/2}^u D_l(w)\,dw,\qquad
 D_l(w)=w^{l-1}+(1-w)^{l-1}.
$$
Thus $Q_0$ is the logistic quantile. Use **any nonempty subset**
of free coordinates of $\theta=(\mu,\sigma,\lambda)$, holding the
others at truth, with $\sigma>0$. When estimated, shape is at most
one and is at least $-1$ if location is free. A held shape need not
satisfy that lower bound. Assume a compatible fixed truth
$\lambda_0<1/2$. All assertions concern the global fit on the
[dossier's fitted branch](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md).

Restrict vectors and matrices below to the free coordinates. At
$x=T(u;\theta_0)$ put
$$
 S_j(x)=-\frac{\partial_j T_u}{T_u}
          +\frac{T_{uu}\partial_j T}{T_u^2},\qquad
 I=E_0 SS^T,\qquad Z_n=n^{-1/2}\sum_i S(X_i).
$$
The derivatives on the right are evaluated at truth at fixed $u$.
Let $C$ be the whole coordinate space except when both location
and shape are free and $\lambda_0=-1$. In that case use
$C=\{v:v_\lambda\ge0\}$. Write
$$
 v(z)=\arg\max_{v\in C}\{z^Tv-v^TIv/2\}.
$$

**Theorem.** Almost surely a global maximizer exists eventually.
It is unique with probability tending to one. For any measurable
maximizing choice with arbitrary fallback if necessary, jointly
$$
 Z_n\Rightarrow Z\sim N(0,I),\quad
 \sqrt n(\hat\theta-\theta_0)=v(Z_n)+o_p(1),\quad
 2(L_{\max}-L_{\rm truth})=v(Z_n)^TIv(Z_n)+o_p(1).
$$
Here $I$ is positive definite. Off the active bound this gives
the usual Gaussian inverse-information law and chi-square likelihood
gain. At the active bound $v$ projects $I^{-1}z$ onto $C$ in the
information metric. With probability tending to one the fit selects
exactly $-1$ iff $(I^{-1}Z_n)_\lambda<0$. Selection probability
therefore tends to one half. The gain on the doubled scale is an
equal mixture of chi-squares with $k-1,k$ degrees of freedom for
$k$ free coefficients. In particular, a shape of $-1$ with location
held is regular when shape is estimated.

## Proof

### 1. Global confinement and identification

The [compactness proof for bounded truths](2026-12-13-tukey-branch.md#global-consistency)
also works here. We detail the changes. The truth density is bounded.
For $v=\min(u,1-u)$, its log density at its own quantile and
$\log^+|T(u;\theta_0)|$ are $O(1+|\log v|)$, by integrating $D$
from the median. The log distance to a held location has integrable
negative part by the bounded density. Thus all the strong laws used
there apply. In particular, for held location the upper bound
$1/(2|\lambda||x-\mu|)$ excludes escape of free shape to minus
infinity. Include any held negative shape in the resulting compact
interval $[-A,1]$. For clarity, on this interval the density bounds
$1/(2\sigma)$ and $C\sigma^{r-1}|x-\mu|^{-r}$ for some $r>1$
from that proof are uniform. They exclude scale explosion and
collapse using uniform empirical CDF convergence to bound the
fraction close to any centre. To exclude location escape apply
the second bound on a fixed bounded interval of positive limiting
mass, using the first bound elsewhere once scale is confined.
No finite raw moment of $X$ is required.

The same upper semicontinuous population comparison, existence
and measurable choice argument applies. Equality of laws identifies
the median $\mu$. At positive shape the support radius and the log
slope of the quantile distance at the edge identify scale and shape.
At negative shape $\log|Q_l(u)|/\log u\to l$ as $u\downarrow0$,
and at zero the ratio tends to zero with unbounded support. Scale
then follows from any noncentral quantile. This proves consistency
of all maximizers.

### 2. Derivatives at fixed data

Work on a small fixed parameter box about truth, allowing extension
past the fitted lower bound. Choose $B\in[0,1/2)$ bounding the
positive part of all shapes in the box. At each interior observation
use the nearer probability tail $v=\min(u,1-u)$, and let $z=\log v$.
The two half-quantile formulas agree smoothly in the original
probability at the median. Uniformly on the box, for $j=1,2$,
$$
 \|\nabla_\theta^j\log f_\theta(T(u;\theta))\|_{\text{fixed data}}
 \le C (1+|z|)^K v^{-jB}.                                    \tag{1}
$$
Indeed $|T_z|\asymp v^\lambda$ and
$|T_{zz}|\le C v^\lambda$. Each parameter derivative of $T_z$
costs at most a power of $1+|z|$. The first two parameter derivatives
of $T$ are bounded by $C(1+|z|)^K\max(1,v^\lambda)$ by integrating
$D_\lambda$ and its derivatives. Implicit differentiation at fixed
data therefore gives first and second derivatives of $z$ bounded
by the right sides of (1). All partial derivatives through order
two of $-\log(\sigma D_\lambda)$ in $(z,\theta)$ cost at most
polynomials in $1+|z|$ by the explicit formula. The chain rule proves
(1), including when shape crosses zero. At the median one may
extend either tail formula slightly past $1/2$.

Consequently the scores have finite second moments and the log
Hessians are integrable. Differentiating the inverse quantile gives
the stated score. To justify the information identity with moving
support, the density derivatives through order two on the interior
are bounded in absolute value by
$C f_\theta(1+|z|)^K v^{-2B}$, integrable uniformly in quantile
coordinates. Their integrals over $v<\epsilon$ are uniformly small.
After discarding these tails the derivatives converge in $L^1(dx)$
as parameters vary, by bounded convergence on a common compact
interval with the cutoff indicators. Hence the interior derivatives
extended by zero are continuous as $L^1$ functions of the parameters.
There are no surface terms. At a finite support endpoint both
density and its first derivatives tend to zero since
$f_\theta\le C v^{1-\lambda}$ and $1-2B>0$. More explicitly,
on any coordinate segment the support cutoffs at fixed data occur
only finitely often except for identical equality on the segment,
by the endpoint formulas. Integrate the ordinary derivatives along
each interior piece and use continuity by zero at the ends. Absolute
integrability for almost every datum follows by Fubini from the bounds
just proved. This gives the derivative identities through order two
in $L^1$, and differentiation of the unit integral yields
$E_0 S=0$ and $E_0\nabla^2\log f_{\theta_0}=-I$.

If a directional score vanishes, the density derivative is zero
almost everywhere. Differentiating the CDF by the $L^1$ identity
and inverting at every fixed interior probability gives
$\dot T=0$. At the median this forces $\dot\mu=0$. Differentiate
in $u$ to get $\dot\sigma+\sigma\dot\lambda\,\partial_\lambda
\log D_\lambda(u)=0$. The logarithmic derivative diverges at
zero and is finite at the median. Thus both remaining coefficients
also vanish. This proves full rank under every restriction.

### 3. A preliminary localization bound

**Lean update, 16 December.** The [formal proof](../asymptotics-coverage/pointwise-tools.md#tukey-localization)
obtains this rate for all trials within one unit of the true total log
likelihood. It uses a high-probability lower bound on the sampled densities
to control the net approximation. It also proves the common interior
support assertion of step 4 and the variational score conditions.
The [curvature proof](../asymptotics-coverage/pointwise-tools.md#tukey-curvature)
uses a derivative in probability coordinates to prove the information
identity in step 2. It establishes uniform convergence in operator norm
in step 4, uniqueness with high probability and the root-$n$ rate.
The [estimator proof](../asymptotics-coverage/pointwise-tools.md#tukey-estimator-laws)
then uses a relative expansion of the score at the fit. The fitted
score can be nonzero at the bound, but its inner product with the
displacement is zero. This gives the same gain formula on both branches.

There is an integrable $g(x)$ bounding $\|\nabla f_\theta(x)\|$
on a small enough box, including zero extensions. Indeed the bound
is $C(1+|z|)^K v^{1-\lambda-B}$ by (1). At strictly positive
truth take the box within positive shapes so the support is bounded.
At nonpositive truth write $\lambda\in[l_-,l_+]$ and choose $A>0$
so that
$$
 \max(0,-l_-)<A<1-l_+-B,
$$
possible by shrinking the box and choosing $B$ close to zero.
Then $|T|\le C v^{-A}$ by the quantile integral, so the displayed
density derivative bound gives $C'(1+|x|)^{-1-\delta}$ for some
$\delta>0$, absorbing the logs. The segment argument gives the
corresponding Lipschitz bound with envelope $g$.

On a fixed compact interval strictly inside the true support, the
squared $L^2$ distance of the two density roots bounds
$c\|\theta-\theta_0\|^2$ from below for nearby parameters, provided
the interval is sufficiently large within the support. Indeed restrict
the positive definite information integral to increasing interior
intervals and use ordinary Taylor expansion on a chosen interval.
Thus the full affinity is at most $1-c'\|\theta-\theta_0\|^2$.
Cover the small parameter box intersected with the fitted domain
by $O(n^{4k})$ balls of radius $n^{-4}$ centered in it. For centre
$\theta_j$ an upper density envelope is $f_{\theta_j}+n^{-4}g$.
Its square-root affinity with truth is at most
$$
 1-c'\|\theta_j-\theta_0\|^2+n^{-2}\sqrt{\int g}
$$
by subadditivity of the square root and Cauchy–Schwarz. The
probability that any fit in this ball beats or ties truth is bounded
by the $n$th power of that expression using Markov on the square
root likelihood ratio of the envelope. Summing over centres farther
than $K\sqrt{\log n/n}$ gives $o(1)$ for large fixed $K$.
Together with consistency this confines all maximizers to a ball
of radius $2K\sqrt{\log n/n}$ with high probability.

### 4. Uniform curvature and the exact lower bound

With probability tending to one every truth probability tail
$v_i$ exceeds $1/(n\log n)$ by a union bound. Throughout the ball
in step 3 each fitted probability tail at the same observation
then stays within a factor two of $v_i$ and all data remain strictly
inside the support. Indeed, up to the first exit from this comparison
along any parameter segment from truth, the derivative bound for
$\log v$ from step 2 bounds its total change by
$$
 C\sqrt{\log n/n}\,(1+\log(n\log n))^K(n\log n)^B=o(1),
$$
where the fixed log power can be enlarged. This precludes exit,
including passage to a support boundary. Crossing the median is
harmless by the piecewise derivative bounds.

The log Hessian is thus bounded on the ball at every observation
by the integrable truth envelope in (1) up to a constant. Truncate
the true $v_i$ below a small fixed threshold, use compact continuity
on the remaining data and the LLN on the discarded envelope. This
gives uniform convergence of the average Hessian to $-I$. The
intersection of the ball with the fitted domain is convex.
Strict concavity gives uniqueness with high probability and
comparison to truth using the quadratic upper bound now gives
$O_p(n^{-1/2})$ localization. On the root-$n$ scale Taylor expansion
gives $Z_n^Tv-v^TIv/2$ with uniformly negligible value and gradient
error on bounded boxes. The CLT, tightness and strict quadratic
separation prove the estimator and gain claims.

At the lower bound discard an arbitrarily small neighborhood of zero
for the unconstrained shape coordinate $(I^{-1}Z_n)_\lambda$.
If positive, the projected solution is interior with high probability
on that event. If negative, any interior maximizer would have zero
gradient, forcing it within $o_p(1)$ of the infeasible unconstrained
solution in scaled coordinates. This proves exact selection.
Whitening by $I^{1/2}$ reduces the Gaussian projection to a Euclidean
half-space, giving the stated mixture. $\square$
