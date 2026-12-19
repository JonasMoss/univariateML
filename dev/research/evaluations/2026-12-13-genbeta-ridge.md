# The generalized beta likelihood at the exponential ridge

2026-12-13 · [Guide](2026-12-13-genbeta-guide.md) ·
[Global proof](2026-12-13-genbeta-global.md) ·
[Stationary scan](2026-12-13-genbeta-scan.md) ·
[Sparse bound](2026-12-13-genbeta-sparse.md)

With $b$ held, at $q=1$ every factorization of the product $pa$ gives
the same law. The likelihood with **all three** shapes free behaves quite
differently from estimation restricted to that ridge. The maximizer searches
over a growing interval of log powers. Even its polynomial order is random.

The [Lean proof map](../asymptotics-coverage/ridge.md) covers finite selection,
the marginal product CLT, the [Gumbel log gain](../asymptotics-coverage/extremes.md)
and both identities in (2). A second-moment
argument proves selection independently of the extreme-value law.
Lean also proves the [joint law in (1)](../asymptotics-coverage/marks.md)
as convergence of signed rectangle probabilities, with the exponent
approximations below. Almost sure uniqueness remains a written result.

## Theorem

Take iid data with $\lambda_0\log(b/X)\sim\mathrm{Exp}(1)$,
$\lambda_0>0$. Work in the units
$$
 Y=\lambda_0\log(b/X),\quad
 p=\text{shape1},\quad q=\text{shape2},\quad
 a=\text{shape3}/\lambda_0,\quad \lambda=pa.
$$
Then the true product in these units is one. Write $\tilde\lambda=1/\bar Y$
for its exponential MLE. Let $D_n$ be the maximized total log likelihood
in the extended family minus the maximized total log likelihood on
$q=1$. Put
$$
 L=\log n,\quad \ell=\log L,\quad I=2\zeta(3),\quad
 \kappa^2=\zeta(2)/\zeta(3)-5/4,\qquad b_L=\log(L\kappa/\pi).
$$
With probability tending to one the global fit is finite, unique and
off the ridge. Use any measurable maximizing choice, assigning arbitrary
values to the displayed statistics on exceptional events. Jointly,
$$
 \left(D_n-b_L,\frac{\log\hat a}{L},\operatorname{sign}(\hat q-1),
        \sqrt n(\hat\lambda-1)\right)
 \ \Rightarrow\ (G,U,E,Z),                                      \tag{1}
$$
independent standard Gumbel ($P(G\le x)=\exp(-e^{-x})$), uniform on
$(0,1)$, fair sign, and standard normal. Moreover
$$
 \frac{n I}{2\hat a}(\hat q-1)^2=D_n+o_p(1),\qquad
 \frac{\hat a(\hat\lambda-\tilde\lambda)}{\hat q-1}
      \ \longrightarrow_p\ \zeta(2).                            \tag{2}
$$
In particular $(\log\hat p,\log|\hat q-1|)/L$ converges jointly to
$(-U,(U-1)/2)$. The log gain over the **specified** exponential
truth, centered by $b_L$, converges to $G+Z^2/2$. For the raw product
multiply the fitted rate by $\lambda_0$. These claims also cover
the free-$q$ gamma limit at $q_0=1$ and the unshifted end of the
power face. With $q$ held at one the entire maximizing curve
$pa=\tilde\lambda$ remains available in these units.

## Proof

At each fixed $a>0$ the model is a two-parameter exponential family
on $Y>0$ with log density
$$
 \log\lambda-\lambda y+
 \log\Gamma(q+\lambda/a)-\log\Gamma(1+\lambda/a)-\log\Gamma(q)
 +(q-1)f(ay),\qquad f(x)=\log(1-e^{-x}).                        \tag{3}
$$
It is strictly concave in $(\lambda,q)$ by the negative covariance
Hessian of the sufficient statistics $(-Y,f(aY))$. At $a=0$ use
the gamma law with $\log Y$ as the second statistic. Use the total
score at $(1,1)$ in the coordinates
$$
 v=\sqrt n(\lambda-1),\quad
 w=\sqrt{nI/a}\,(q-1),\qquad a\ge1 .
$$
It is $(Z_n,X_n(\log a))$ with
$$
 Z_n=n^{-1/2}\sum_i(1-Y_i),\qquad
 X_n(\log a)=\sqrt{a/(nI)}\sum_i\{f(aY_i)-Ef(aY_i)\}.
$$
All expectations without a parameter in the following bounds are under
the standard exponential law.

### Uniform curvature

Let $J(a)$ be the information matrix of the scaled **total** criterion
at $(1,1)$. Then uniformly for $a\ge1$ it is bounded above and uniformly
positive definite, with
$$
 J_{11}=1,\quad J_{12}=O(a^{-1/2}),\quad J_{22}=1+O(a^{-1}).
$$
Indeed $\int_0^\infty f(x)^2\,dx=I$ and $\int_0^\infty |f(x)|\,dx$
is finite. Substitution $x=ay$, using $1-e^{-x/a}\le x/a$,
gives the estimates, and compact power intervals use strict
positive definiteness and continuity.

The negative Hessian in $(v,w)$ at nearby parameters differs from $J(a)$
in operator norm by at most
$$
 C\big(|v|/\sqrt n+|w|\sqrt{a/n}\big).                          \tag{4}
$$
To see uniformity, take $1/2\le\lambda,q\le3/2$. In (3) the gamma
ratio is bounded on this box for $a\ge1$. For any fixed nonnegative
integers $j,k$ with $k\ge1$,
$$
 E_{\lambda,q,a}\{Y^j |f(aY)|^k\}\le C_{jk}/a .
$$
After substitution, the integrand is bounded using
$x^j(1-e^{-x})^{-1/2}|f(x)|^k$, integrable at both ends.
The first three moments of $Y$ are uniformly bounded directly by
$Ce^{-y/2}(1-e^{-y})^{-1/2}$ as a density bound.
Consequently third cumulants with any $f$ factor are $O(1/a)$
and the pure rate cumulant is bounded. Scaling each Hessian entry
gives bounded derivatives in the original $(\lambda,q)$ uniformly,
proving (4). Differentiation under the integral follows from the
same bounds locally.

For $0\le a\le1$ take $w=\sqrt n(q-1)$ and replace $f(ay)$ by
$h_a(y)=\log((1-e^{-ay})/a)$ with $h_0(y)=\log y$.
Then the same assertions of uniform positive curvature and bounded
derivatives hold by compactness and domination as in the
[global proof](2026-12-13-genbeta-global.md). The score is uniformly
$O_p(1)$ there. Indeed $|\partial_a h_a(y)|\le y$ by the integral
representation $(1-e^{-ay})/a=\int_0^y e^{-az}\,dz$.
Integrate the expected absolute centered sum derivative divided by
$\sqrt n$, bounded by its standard deviation, starting at zero.

### The ends of the power range

Fix $C_0=10$ and take $J_n=[C_0\ell,L-C_0\ell]$. For $a\ge1$
with $\log a$ outside $J_n$ but $a\le n/\ell^{12}$, the supremum
of $|X_n|$ is $O_p(\ell^{1/4})$. The two intervals in $\log a$
have total length $O(\ell)$. On each unit interval the fourth moment
of the supremum is uniformly bounded. Indeed the fourth moments of
both the process and its derivative at each point are $O(1+a/n)$,
using the centered fourth moment of an iid sum and
$$
 E|g(aY)|^k\le a^{-1}\int_0^\infty |g(x)|^k\,dx,\quad k=2,4,
 \qquad g(x)=f(x)\ \text{or}\ f(x)/2+xf'(x).
$$
Integrate the derivative over the interval and apply Hölder,
then sum the bounds for the fourth powers. Shorter terminal intervals
give the same bound.

On a sphere of radius $K\ell^{1/4}$ in the scaled parameters, (4)
makes the negative Hessian uniformly bounded below by a positive
constant throughout the ball. This holds simultaneously for these
powers and for $0\le a\le1$ with their respective scalings, for
any fixed $K$ and all sufficiently large $n$. For $K$ large, with
arbitrarily high probability the total log likelihood is below truth
everywhere on these spheres, since its linear term is at most the
score norm times the radius. Concavity along each ray excludes
**all** trials farther out. Therefore the gain over truth in these
ranges is $O_p(\sqrt\ell)$ by the same quadratic bound. For
$a\ge n/\ell^{12}$ the [sparse bound](2026-12-13-genbeta-sparse.md)
gives $O_p(\log\ell)$ uniformly including the limiting exponential
faces. Thus the full outside gain is $o_p(\ell)$.

### Optimizing the central interval

By the [scan theorem](2026-12-13-genbeta-scan.md) the supremum of the
absolute score on $J_n$ is $O_p(\sqrt\ell)$. The same sphere argument
puts every conditional optimizer there in a ball of scaled radius
$O_p(\sqrt\ell)$. On balls of radius $K\sqrt\ell$, (4) and the bounds
on $J(a)$ show that the negative Hessian differs from the identity
uniformly by $O_K(\sqrt\ell L^{-5})$. Consequently the gain over truth is
$$
 v Z_n + w X_n(t) -(v^2+w^2)/2+o_p(1),\qquad t=\log a,
$$
and the gradient error is $O_K(\ell L^{-5})$. The balls lie in the
parameter domain. In particular the conditional maximizing coordinates
are $(Z_n,X_n(t))+o_p(1/\sqrt\ell)$ uniformly by their score equations.
The best restricted exponential gain is $Z_n^2/2+o_p(1)$.
After subtracting this common gain, the optimized contrast is
$X_n(t)^2/2+o_p(1)$ uniformly on $J_n$.

The maximum here is $\ell+O_p(1)$, so every global optimizer lies in
the central interval with probability tending to one. The maximizing
shape differs from one since the gain is strictly positive there with
probability tending to one. Uniqueness follows from the global proof.
The chosen $\log\hat a$ is within $o_p(1)$ in **value** of the scan
maximum. The joint near-maximum theorem for that scan gives (1).
Squaring the uniform approximation to the fitted $w$ gives the first
identity in (2). Finally at the finite optimum,
$$
 \frac{1}{\tilde\lambda}-\frac{1}{\hat\lambda}
   =\frac{\psi(\hat q+\hat p)-\psi(1+\hat p)}{\hat a}.
$$
Since $\hat p\to0$ and $\hat q\to1$ in probability by the central
bounds, the mean value theorem gives the second identity in (2)
using $\psi'(1)=\zeta(2)$. The log orders and gain over specified
truth follow by substitution. In particular estimating the two
separate factors does not give a root-$n$ limit for either, even
though the fitted product has precisely the first-order limit of
the exponential fit.
