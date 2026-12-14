# SGED at a uniform truth with the SD held

Written pointwise proof for the four fixed-width cases in the
[SGED closure](shapes.md#sged). The fitted power has order
$n\log n$. When the mean and skew are free, the **second spacings**
decide the direction of an exact half-GED fit, even though only
the two extreme observations appear in the leading likelihood gain.

## The joint law

Use iid uniform observations on an interval of width $B$ and midpoint
$\mu_0$. Hold the SD at $B/\sqrt{12}$ and fit
$1\le\nu\le\infty$ as in the
[SGED dossier](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md).
Hold the mean at $\mu_0$ or fit it. Hold $\xi$ at any positive finite
value or fit it, including both one-sided laws in the closure. Put
$$
 w=w_L=1/(1+\xi^2),\quad w_R=1-w,\quad
 x=n(\mu-\mu_0)/B,\quad t=n/\nu,\quad p_j=w_jt,\quad
 \ell=\log n,\quad A=3\zeta(2),\quad k=e^{-\gamma},
$$
where $\gamma$ is Euler's constant. The uniform is $t=0$ and has
no identifiable skew. On a half law the join is included, with $w=0$
for support to its right and $w=1$ for support to its left.

Take independent unit exponentials $E_L,E_R,G_L,G_R$. They are the
limits of the two extreme depths and the two gaps to the next
observation, respectively, in $n/B$ units. Put $D=E_L+E_R$ and
let $J$ denote the side with **larger** $G_j$.
In the table $w_j$ on the right denotes a held fraction. Write
$T=U_L+U_R$.

| Held besides SD | $(U_L,U_R)$ | $X_*$ | Selected law with probability tending to one |
|---|---|---|---|
| Mean and skew | $(w_L,w_R)\min_j(E_j/w_j)$ | $0$ | Ordinary SGED |
| Mean | $(E_L,E_R)$ | $0$ | Ordinary SGED |
| Skew | $(w_L,w_R)D$ | $E_L-w_L D$ | Ordinary SGED |
| Neither | $U_J=D$, $U_{j\ne J}=0$ | $E_L-U_L$ | Half-GED, positive fraction on side $J$ |

For every measurable global closed fit, jointly with the spacings and
the indicators of the selected components,
$$
 (\ell\hat p_L,\ell\hat p_R,\hat x,
    \hat\nu/(n\ell), n\ell^2 L_{\max})
 \Rightarrow
 (U_L,U_R,X_*,1/T,A(U_L^2+U_R^2)).
$$
Here $L$ is **total** log likelihood relative to the true uniform.
Thus $\hat w\Rightarrow U_L/T$ and
$\hat\xi\Rightarrow\sqrt{U_R/U_L}$ on the extended half-line.
In the last row each half wins with limiting probability $1/2$,
independently of the first depths, and its join is exactly the
opposite extreme. For example $J=R$ gives $w=0$ with join at the
minimum. When only half laws win, the open-skew model has only
a supremum. For all four regimes the uniform is strictly beaten almost
surely for each $n\ge2$. The [finer expansions](#finer-expansions)
give a $3\log\log n$ correction and the order-one term for the
rescaled inverse widths.

At held $\xi=1$ the two fixed-skew rows recover the
[symmetric GED laws](../evaluations/2026-12-05-asymp-twopiece2-report.md).
Indeed $n\log n/\hat\nu$ tends to $2\min(E_L,E_R)$ with mean held
and $E_L+E_R$ with mean free. In the second case the centered
mean in $n/B$ units tends jointly to $(E_L-E_R)/2$.

## Exact criterion, existence and the canceled first order

Work in the true uniform units $[0,1]$. Write $Y_{ji}$ for the ordered
depths from edge $j$, scaled by $n$. Thus $Y_{Li}=nX_{(i)}$ and
$Y_{Ri}=n(1-X_{(n+1-i)})$ for these normalized observations. Put
$e_j=Y_{j1}$, $g_j=Y_{j2}-e_j$, $d=e_L+e_R$, $r=t/n$ and
$$
 H=\Gamma(1+2r)/\Gamma(1+r),\quad
 Q=\Gamma(1+3r)\Gamma(1+r)/\Gamma(1+2r)^2,\quad
 K=H^{1/r},\qquad F=w_L^3+w_R^3 .
$$
If $W$ is total kernel width, the
[moment identity](shapes.md#a-common-moment-chart) gives
$$
 \lambda=HW=(1+4F(Q-1))^{-1/2}.
$$
In fact variance divided by $(HW)^2$ is
$FQ/3-(1-2w)^2/4$. The endpoints of the interval of length $\lambda$
around the reported mean are $-z_L/n,1+z_R/n$ where
$$
 z_L=n(\lambda-1)/2-x,\quad z_R=n(\lambda-1)/2+x,\quad
 h_j=e_j+z_j,\quad h_L+h_R=d+n(\lambda-1)=D_n .
$$
These auxiliary endpoints put the join at fraction $w$ across this
interval. From the
[mean-coordinate likelihood](../evaluations/2026-12-13-ged-uniform.md#estimator-and-coordinates)
we have exactly
$$
 L=N-P_L-P_R,\qquad
 N=n\log\frac{\Gamma(1+2r)}{\Gamma(1+r)^2}-n\log\lambda,
 \qquad
 P_j=K\sum_{i=1}^n\left[1-\frac{Y_{ji}-e_j+h_j}{n w_j\lambda}
                        \right]_+^{n/t}.                                      \tag{1}
$$
At $w_j=0$ require $h_j\ge0$ and put $P_j=0$.
At $t=0$ require both clearances nonnegative and put $L=0$.
An infeasible choice has value $-\infty$.

For $r\downarrow0$ uniformly in $w$,
$$
 Q=1+\zeta(2)r^2+O(r^3),\quad K=k+O(r),\quad
 \lambda=1-2F\zeta(2)r^2+O(r^3),\quad
 N=\frac{A}{n}(p_L^2+p_R^2)+O(t^3/n^2).                         \tag{2}
$$
These follow from the log gamma series and $1+2F=3(w_L^2+w_R^2)$.
The expansions differentiate in $r,w$ with the corresponding powers.
At fixed $n$ take $x=0$ and an interior allowed fraction. Almost
surely $e_L,e_R>0$, so the penalties are exponentially small in $1/t$
as $t\downarrow0$. The positive quadratic coefficient in (2) proves
strict improvement over every uniform.

The total widths and normalizers are bounded above and away from zero
for $0\le r,w\le1$. A diverging mean makes the likelihood vanish
uniformly by the kernel tail. Compactness and upper semicontinuity
now give existence, since strict violations at a vanishing side or
infinite power force diverging penalty. Half contact can be approached
with an interior fraction even with both moments held. Indeed $Q$ is
strictly increasing in $r>0$, by the gamma product
$Q=\prod_{m\ge1}(1-r^2/(m+2r)^2)^{-1}$.
First decrease $r$ slightly to give positive clearance at the join,
then introduce a sufficiently small missing fraction so its penalty
vanishes. Thus the closed maximum equals the ordinary supremum.
One may select measurably by compact parameter boxes and upper
semicontinuous maximization, or use a countable dense comparison in
the ordinary domain and measurable selection of the compact maximizing
sections. No numerical fitting assertion is involved.

## Localization at logarithmic scale

Use the [two-ended exponential coupling](../evaluations/2026-12-13-ged-uniform.md#2-coupling-and-objective-comparison).
Almost surely $(e_L,e_R,g_L,g_R)\to(E_L,E_R,G_L,G_R)$, each further
fixed gap tends to a positive limit, and for sufficiently large
indices $i$ eventually $i/4\le Y_{ji}\le 4i$ at both ends. These
bounds follow from the strong law on spacing prefixes and the
normalizing sum. The empirical measures converge weakly to the true
uniform, also by the spacing strong law. Work on such a path, excluding
the null events of limiting spacing ties and equal held-skew depth
ratios. Statements about arbitrary sequences of winners below imply
the corresponding joint convergence.

Every sequence beating the uniform has $r\to0$ and normalized mean
tending to $1/2$. Indeed the means stay bounded, and the log density is
jointly upper semicontinuous in observation and parameters on the
resulting compact set, using the inclusive contact values. Apply upper
semicontinuous Portmanteau to the empirical measure paired with a
converging sequence of parameters. Its limiting expected log density
is at least that at truth. Relative entropy requires the uniform law,
which identifies the mean and requires $r=0$ by support.

Consequently $t=o(n)$ and $N=O(t^2/n)$. Also $D_n\le d$.
If $t\to\infty$, on a side with $w_j\ge1/2$ and $h_j\le t$ the
first $\lfloor t/16\rfloor$ observations each cost at least a positive
constant in (1). If instead that side has $h_j>t$, the opposite side
has $h_{-j}<-t/2$ and the same number of observations cost at least
$K$ there, or the fit is infeasible. Both contradict $P_L+P_R\le N$.
For bounded $t$ away from zero, the same argument with one observation
uses $h_j\le d$ on the wide side or $h_{-j}<0$. Thus $t\to0$.
Eventually every $h_j\ge0$, as a negative value costs at least $K$
or violates feasibility. In particular $x$ is bounded.

On any side whose fraction stays bounded away from zero, the first
penalty and $P_j\le O(t^2/n)$ imply
$$
 h_j/(w_j\lambda)\,(1+O(1/n))\ge t(\ell-2\log t-O(1)).
$$
Apply this first to a wide side to get $t=O(1/\ell)$. Then on any
converging subsequence, writing $u_j=\lim\ell p_j$, one has
$0\le u_j\le\lim h_j$, including vanishing fractions. For a held
mean these upper bounds are $E_j$. For a free mean they sum to $D$.
Also impose the held fraction ratio where applicable.

The limiting gain after multiplication by $n\ell^2$ is at most
$A\sum_j u_j^2$. Maximizing this bound gives exactly the first
three rows of the theorem and the two possible vertices in the
last row. To see attainability, choose leading fractions and $x$
as in the table with sample depths in place of limits. Use
$t=(u_{L,n}+u_{R,n})/(\ell+4\log\ell)$ where $u_{j,n}$ are those
leading sample values. On a zero side set $h_j=0$ by shifting $x$
by $O(t^2/n)$. All positive sides have first penalty
$O(1/(n\ell^4))$ by (1) and (2). The rest total at most a bounded
multiple of the first by the positive spacing limits, the linear
growth bound and the exponential inequality for the ratio of two
terms of (1). Thus the gain bound is attained in the limit.
Only the vertex choice and exact half selection remain.

## Why a vanishing fraction is exactly zero

Suppose both mean and skew are free. Along a subsequence approaching
the right-width vertex write $w_L=w\to0$, so $t\ell\to D$,
$h_R\to D$. We show that $w>0$ cannot persist.
The mean score forces
$$
             h_L/w\ \ge\ h_R/(1-w).                              \tag{3}
$$
Indeed the magnitudes of the two clearance derivatives must agree.
After removing $K/(t\lambda)$ these are sums of the bases in (1)
to the power $n/t-1$, divided by their side fractions. On the wide
side this sum before division is $(1+o(1))$ times its first term,
which is positive. The remaining terms relative to the first are
bounded by $\exp[-(Y_{Ri}-e_R)/(2t)]$ for large $n$. If (3)
failed, the first term on the narrow side would be larger even
before division by its vanishing fraction. This is impossible.

Compare at the same $t$ to the half fit with $w=0$ and $h_L=0$.
Denote its width and total clearance by $\lambda_0,D_{n,0}$.
The normalizer gain is at least $c w t^2/n$ by (2) and its
$w$ derivative. The change in the wide-side penalty is smaller.
Indeed $|\lambda-\lambda_0|=O(w t^2/n^2)$, and (3) implies
$$
 \frac{h_R}{(1-w)\lambda}\le\frac{D_n}{\lambda}
 \le \frac{D_{n,0}}{\lambda_0}+O(w t^2/n).
$$
For the first observation the possible relative increase in penalty
is therefore $O(w t/n)$ by the log derivative of
$f(v)=[1-v/n]_+^{n/t}$ on bounded positive $v$.
In particular its new penalty is $O(t^2/n)$. For each further
observation write $y=Y_{Ri}-e_R$ and $v_0=D_{n,0}/\lambda_0$.
The old argument of $f$ exceeds the new $v_0+y/\lambda_0$ by
at most $C w(t^2/n+y)$. Since $|f'|$ decreases, the possible
increase is bounded by
$$
 \frac{Cw}{t}(t^2/n+y) e^{-y/(2t)} f(v_0).
$$
After summing over $i\ge2$ this is $o(w) f(v_0)$ by the positive
second gap and linear growth. The narrow penalty disappears.
Hence the half fit gains strictly, a contradiction even for fractions
smaller than every power of $1/n$. Reflection handles the other vertex.

At the right-width half the best mean forces $h_L=0$, since
$h_R\le D_n$ and the first right penalty decreases strictly with
clearance in this region. The two half fits now have identical
normalizer and identical first penalty at the same $t$. For either
half the remaining sum is asymptotic to its second term, by the same
gap bound starting at index two. Its ratio to the first is
$\exp(-g_j/t+o(1))$, since $t\ell\to D$ and $\lambda=1+O(t^2/n^2)$.
The larger second gap therefore gives the smaller penalty for all
possible winning $t$ along the path. This proves exact selection
with probability tending to one and settles the joint law.

## Finer expansions

Use **sample depths** $e_j$ below. All remainders are in probability,
jointly with the preceding limits. Powers are free, so all winners
are interior in $t$ with probability tending to one.

* With both mean and skew held put $m=\min_j(e_j/w_j)$,
  $S=\sum_j w_j^2$, $C=1$.
* With mean free and skew held put $m=d$, $S=\sum_j w_j^2$,
  $a=\sum_j w_j\log w_j$ and $C=e^{-a}$.
* With both free put $m=d$, $S=C=1$.

In these three cases
$$
 \frac{m}{\hat t}=\ell+3\log\ell+
                  \log\frac{k C}{2A S m^2}+o_p(1).                 \tag{4}
$$
With mean free and skew held there is also a mean correction
$$
 \hat x=e_L-w_L d-\hat t w_L(a-\log w_L)+o_p(\hat t).
$$
With only the mean held besides SD, for each side
$$
 \frac{e_j}{\hat p_j}=\ell+3\log\ell+
                  \log\frac{k}{2A e_j^2}+o_p(1).                  \tag{5}
$$
These expansions describe even the slower drift in the fitted skew
when both fractions stay positive.

**Proof.** On a positive limiting side the first penalty is
$k\exp[-h_j/(w_jt)]\,(1+o(1))$, by (1), and it dominates its sum.
For a held mean and skew only the smaller ratio contributes to first
order, since the two limiting ratios are unequal. At a half optimum
only the positive side contributes, with $h_j=d+O(t^2/n)$.
When the mean moves at fixed interior skew, its score equates
$\exp[-h_j/(w_j t)]/w_j$ across sides up to relative $o(1)$,
by the derivative argument for (3). Taking logs and using
$\sum h_j=d+O(t^2/n)$ gives
$$
 h_j/(w_j t)=d/t+a-\log w_j+o(1),
$$
which also yields the mean correction. Thus total penalty in all
three cases is $k C\exp(-m/t)(1+o(1))$.

Differentiating in $t$ at fixed $x,w$ (along the contact mean on a
half face), the total penalty derivative is this quantity times
$(m/t^2)(1+o(1))$. Here $h_j'=O(t/n)$, $\lambda'=O(t/n^2)$,
$K'=O(1/n)$ and the log derivative of the first term follows
by differentiating $(n/t)\log(1-h_j/(nw_j\lambda))$.
To justify first-term dominance also after differentiation, put
$u=(Y_{ji}-e_j+h_j)/(nw_j\lambda)$ on an active positive side.
For $u\le1/2$, the absolute derivative is bounded by
$C'(1+Y_{ji}-e_j)/t^2$ times the term, and the term divided by
the first decays at least as $\exp[-(Y_{ji}-e_j)/(2t)]$.
For $1/2<u<1$, powers $(1-u)^{n/t-1}$ and
$|\log(1-u)|(1-u)^{n/t}$ make the sum negligible even after any
polynomial factors. Terms beyond the cutoff have derivative zero.
Equating to $N_t=(2A S t/n)(1+o(1))$ and using $t\ell/m\to1$
gives (4).

Finally with held mean and free skew use $p_L,p_R$ as independent
coordinates. Both are asymptotic to $e_j/\ell$ on their respective
sides. At fixed other coordinate, $\partial_{p_j}N=
2A p_j/n+O(t^2/n^2)$ by (2). In each first penalty the exponent
has the form
$$
 -\frac{e_i}{p_i}+O\left(\frac{t^2}{np_i}+\frac1{np_i}\right),
 \qquad i=L,R.
$$
The error has partial derivatives $O(1/(nt^2))$ by (1), since
$p_i$ is comparable to $t$, $\partial_{p_j}h_i=O(t/n)$ and
$\partial_{p_j}\lambda=O(t/n^2)$. In particular the cross derivative
of the leading exponent vanishes. The same bounds with an extra
factor $O((1+Y_{ik}-e_i)^2)$ apply for terms of depth $Y_{ik}$
below the half-base cutoff $u\le1/2$, by the Taylor remainder
for $\log(1-u)$ and its derivative. Summation as above makes
cross effects $O((P_L+P_R)/(nt^2))=O(1/n^2)$ including the
derivative of $K$. Hence
$$
 2A p_j/n\,(1+o(1))
   = k e^{-e_j/p_j} e_j/p_j^2\,(1+o(1)) + O(1/n^2).
$$
Taking logs gives (5).
