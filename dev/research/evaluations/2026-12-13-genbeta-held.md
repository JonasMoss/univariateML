# Generalized beta at the unshifted power law with upper shape held away from one

Written proof, 13 December 2026. This is an additional case outside the
base coverage count. In the
[generalized beta of the first kind](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
hold the endpoint $b>0$ and upper shape $q>0$, $q\ne1$. Fit the lower
shape $p$ and power $a$. The observations are iid with
$Y=\log(b/X)\sim\operatorname{Exp}(\lambda_0)$, in rate convention.
Thus $P(X\le x)=(x/b)^{\lambda_0}$ for $0<x<b$. The truth is on the
$a=\infty$ face with $\lambda=pa\to\lambda_0$ and $p\to0$.
For [held $q=1$](2026-12-13-genbeta-gamma.md#when-the-held-upper-shape-is-one)
the ordinary model itself realizes the exponential for every $a>0$.

For $q>1$ an ordinary fit wins with probability tending to one.
For $q<1$ both the ordinary fit and the exact exponential face have
positive limiting selection probabilities. The ordinary fit has $a$
of order $n$ and $p$ of order $1/n$ in both cases. The product is
root-$n$ estimable, with a smaller correction determined by the
observations nearest $b$.

## Joint law

Use the extended global maximum from the
[global proof](2026-12-13-genbeta-global.md#model-and-assertions),
which also gives measurable selection and almost sure uniqueness
of the law for $n\ge4$. Use
$$
 Z_i=\lambda_0Y_i,\qquad \rho=\lambda/\lambda_0,\qquad
 \tau=n\lambda_0/a,\qquad p=\rho\tau/n.
$$
On the exponential face put $\tau=p=0$ and use its rate to define
$\rho$. Write $\widetilde\rho=1/\bar Z$ for the best rate ratio
on that face. Let $L_{\max},L_{\exp},L_0$ be the total log
likelihoods at the extended maximum, best exponential and truth.
The gamma face at $a=0$ has vanishing selection probability. Give
the estimator coordinates arbitrary fallback values on this event.

Let $E_1<E_2<\cdots$ be unit-rate Poisson arrivals and let
$G\sim N(0,1)$ be independent of the arrivals. Write
$$
 \beta=q-1,\qquad \kappa=\psi(q)-\psi(1),\qquad
 g(v)=-\log(1-e^{-v})\quad(v>0),
$$
where $\psi$ is digamma. Define
$$
 F(0)=0,\qquad F(t)=\kappa t-\beta\sum_{i\ge1}g(E_i/t)
 \quad(t>0),\qquad
 T=\arg\max_{t\ge0} F(t),\qquad M=F(T).
$$
The maximizer is almost surely unique and finite. Jointly,
$$
 \begin{aligned}
 \left(\widehat\tau,n\widehat p,\widehat a/n,
       \mathbf1_{\{\text{exponential face wins}\}}\right)
   &\ \Rightarrow\ (T,T,\lambda_0/T,\mathbf1_{\{T=0\}}),\\
 \left(\sqrt n(\widehat\rho-1),n(\widehat\rho-\widetilde\rho)\right)
   &\ \Rightarrow\ (G,\kappa T),\\
 (L_{\max}-L_{\exp},2(L_{\max}-L_0))
   &\ \Rightarrow\ (M,G^2+2M).
 \end{aligned}                                                    \tag{1}
$$
Use $1/0=+\infty$ in the extended half-line. One may append
$n Z_{(i)}\Rightarrow E_i$ for any fixed number of ranks. Whenever
the exponential is the unique maximizing law, the ordinary-model
supremum is unattained. Indeed for $q\ne1$ a finite positive power
cannot give the exponential density.

## Likelihood and coupling

For $a>0$ finite, the density of $Y$ is
$\lambda e^{-\lambda y}\exp\{A(p)-\beta g(ay)\}$ with
$$
 A(p)=\log\Gamma(q+p)-\log\Gamma(q)-\log\Gamma(1+p)
      =\kappa p+O(p^2)
$$
at zero. The Jacobian is common to all fits. With $T_{i,n}=n Z_{(i)}$
the exact total gain over truth is
$$
 B_n(\rho)+D_n(\rho,\tau)
  = n\log\rho-(\rho-1)\sum_i Z_i
    + nA(\rho\tau/n)-\beta\sum_{i=1}^n g(T_{i,n}/\tau),           \tag{2}
$$
where $B_n$ denotes the first two terms and $D_n(\rho,0)=0$.
For every fixed positive sample the right derivative in $\tau$ at
zero is exactly $\rho\kappa$, since the sum there vanishes faster
than every power of $\tau$. Thus $q>1$ rules out the exponential
face even at finite $n$. For $q<1$ the best exponential is always
a strict local maximum, by uniform negativity of the slope near
$(\widetilde\rho,0)$ and strict maximization along the face.
Its global status requires the comparison below.

With $E_0=0$, realize the exponential order statistics by
$$
 T_{i,n}=\sum_{j=1}^{i}\frac{n}{n-j+1}(E_j-E_{j-1}).
$$
This has the correct law by the independent exponential spacings
formula. In particular $\sum_i Z_i=E_n$. On an event of probability
one, $E_i/i\to1$ and for some random $C>0$,
$$
 Ci\le E_i\le T_{i,n}\le \frac{n}{n-i+1} E_i,\qquad
 T_{i,n}\to E_i \text{ at each fixed rank}.
$$
Work pathwise there. On each $0\le t\le K<\infty$ the sums with
arguments $T_{i,n}/t$ converge uniformly to the arrival sum. Extend
the summands by zero at $t=0$ and dominate by the summable
$g(Ci/K)$ for $K>0$. Moreover both sums are $O(e^{-C/t})$ as
$t\downarrow0$, uniformly in $n$, by a geometric sum bound.
Hence for every $\rho_n\to1$,
$$
 D_n(\rho_n,t)\to F(t)\ \text{ uniformly on compacts},\qquad
 D_n(\rho_n,t_n)/t_n\to\kappa\quad\text{if }0<t_n\to0.           \tag{3}
$$

At the other end, whenever $t_n\to\infty$ with $t_n/n\to0$,
$$
 \frac1{t_n}\sum_{i=1}^n g(T_{i,n}/t_n)\longrightarrow
 \int_0^\infty g(v)\,dv=\zeta(2).
$$
Indeed the sum is the integral of $g(T_{\lceil vt_n\rceil,n}/t_n)$,
extended by zero past $n/t_n$. For each $v>0$ the rank bounds give
convergence to $g(v)$, with integrable majorant $g(Cv)$. The integral
follows by the positive series for $-\log(1-e^{-v})$. The identical
argument for $E_i$ gives the same limit as $t\to\infty$ without a
sample cutoff. Consequently
$$
 \lim_n D_n(\rho_n,t_n)/t_n
  =\lim_{t\to\infty} F(t)/t
  =\kappa-\beta\zeta(2)<0.                                    \tag{4}
$$
The strict inequality is the strict tangent bound for digamma at
one, since $\psi'(x)=\sum_{k\ge0}(x+k)^{-2}$ is strictly decreasing
and $\psi'(1)=\zeta(2)$. These pathwise limits allow random sequences.

## The limiting optimizer and its atom

Continuity and (4) give a maximum. Conditional on $E_2,E_3,\ldots$,
the first arrival $x$ is uniform on $(0,E_2)$. Varying $x$ in this
interval preserves the path properties above. The maximum value is
finite and monotone in $x$ and therefore differentiable almost
everywhere. Wherever differentiable, its derivative must equal the
partial derivative at every maximizing $t$, since each such trial
touches it from below. That derivative is zero at $t=0$ and
$$
 \frac{\beta}{t(e^{x/t}-1)}
$$
for $t>0$. It is injective in $t\ge0$ by strict decrease of
$v/(e^v-1)$ for $v>0$. This proves uniqueness almost surely.
Measurability follows by maximizing on increasingly fine finite grids
over increasing compact intervals, using continuity and (4).

If $q>1$, the right slope $\kappa$ at zero is positive, so $T>0$.
If $q<1$, $F(1)>0$ whenever $E_1$ is sufficiently small. For the
opposite event choose $r<1$ positive and close enough to one that
$\kappa+|\beta|\zeta(2)/r<0$, possible by (4). The event
$E_i\ge ri$ for all $i$ has positive probability. Indeed the partial
sums of the spacings after the first minus $r$ per step have positive
drift and finite infimum almost surely. Independently, the first
spacing has positive probability to cover this deficit plus $r$.
On that event, decreasing right Riemann sums give
$$
 \sum_i g(E_i/t)\le\sum_i g(ri/t)\le t\zeta(2)/r.
$$
Thus $F(t)<0$ at every $t>0$ and $T=0$. In particular
$0<P(T=0)<1$ for $q<1$.

## From the process to exact global selection

By [global consistency](2026-12-13-genbeta-global.md#confinement-and-consistency),
$\widehat\rho\to1$ and $\widehat a\to\infty$ in probability.
In the spacings coupling take any subsequence and pass to a further
one where both hold almost surely. Along it the gamma face is
eventually excluded and $\widehat\tau/n\to0$ almost surely.
At a global winner $D_n(\widehat\rho,\widehat\tau)\ge0$ by comparison
to the exponential of the same rate. Hence (4) rules out any further
pathwise subsequence with $\widehat\tau\to\infty$. By (3), comparing
at the same rate with each fixed $t$, every accumulation point
maximizes $F$. Thus $\widehat\tau\to T$.

For $T>0$ the selected fit is eventually ordinary. For $T=0$ we have
$q<1$ almost surely and $\kappa<0$. Positive winning $\widehat\tau$
arbitrarily far along this subsequence would contradict the second
limit in (3). Consequently $\widehat\tau=0$ eventually on this event.
This proves convergence in probability in the coupling, including the
indicator and the gain $D_n(\widehat\rho,\widehat\tau)\to M$.

Finally the rate equation from (2) gives exactly
$$
 n(\widehat\rho-\widetilde\rho)
  =\widehat\rho\,\widetilde\rho\,\widehat\tau
     A'(\widehat\rho\,\widehat\tau/n)
$$
also on the exponential face. Its right side converges to $\kappa T$
in the coupling. Thus the difference in $B_n$ at the two rate
estimates is $O_p(n^{-1})$ by Taylor expansion at $\widetilde\rho$.
With $G_n=(n-E_n)/\sqrt n$, direct expansion gives
$\sqrt n(\widetilde\rho-1)=G_n+o_p(1)$ and
$2 B_n(\widetilde\rho)=G_n^2+o_p(1)$. The CLT gives $G_n\Rightarrow G$
independently in the limit of any fixed prefix of arrivals, since
that prefix contributes $o_p(1)$ and the later spacings are independent.
This joint convergence extends to any fixed measurable function of
the arrival sequence by approximating bounded tests of that function
in $L^1$ by their conditional expectations on finite prefixes. Together
with the coupled convergence and $n\widehat p=\widehat\rho\widehat\tau$
this proves (1).
