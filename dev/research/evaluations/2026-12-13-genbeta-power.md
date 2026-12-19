# Generalized beta at a power law with a smaller endpoint

Written proof, 13 December 2026. The [joint estimator theorem in Lean](../asymptotics-coverage/written.md#smaller-endpoint)
covers global maximization with probability tending to one, the joint
width, transition location, rate and exact decision, and the conditional
law of the three finite shapes. It proves that both branches have
positive limiting probability and ties between branches vanish. Within-branch
uniqueness, the second-order rate correction, gain limits and numerical
bounds below remain written.

**Result.** Hold the [generalized beta scale](../../../univariateML-cpp/include/cppunivariate/distributions/genbeta/README.md)
$b$ fixed and fit all three shapes $p,q,a$. Suppose the true power
law ends strictly below $b$. The global fit selects that type of
boundary with a universal limiting probability strictly between
zero and one. Otherwise a finite MLE exists with $p$ of order $1/n$,
$a$ of order $n$ and $q$ exponentially large. A one-dimensional
random function determines the choice. The rate estimate has the
same first-order Gaussian fluctuation on both branches.

## Experiment and limit law

Use iid observations and put $Y_i=-\log(X_i/b)$. The Jacobian is
constant in the fitted parameters. In the finite model $p,q,a>0$,
$\lambda=pa$ and the density of $Y$ is
$$
 \frac{a}{B(p,q)} e^{-\lambda y}(1-e^{-ay})^{q-1},\qquad y>0.
$$
At truth $Y=c_0+\operatorname{Exp}(\lambda_0)$ with $c_0>0$ and
rate $\lambda_0>0$. Thus $X$ has power exponent $\lambda_0$ and
upper endpoint $x_0=b e^{-c_0}$. Use the exact global fit in the
[closed likelihood problem](2026-12-13-genbeta-global.md), with
inclusive density for a shifted exponential at its lower endpoint.
Its best shifted exponential has
$$
 m=Y_{(1)},\quad c_H=m,\qquad \lambda_H=1/(\bar Y-m).
$$
Write $L_H$ for its log likelihood. The hard choice is this fit.
The soft choice is a finite generalized beta. For that choice use
$$
 \hat c=\frac{\log\hat q}{\hat a},\qquad
 \hat\tau=\frac{n\lambda_0}{\hat a},\qquad
 \hat u=\hat q e^{-\hat a m},\qquad \hat\lambda=\hat p\hat a.
$$
The coordinate $\hat c$ locates the transition in the selection
factor. The actual finite density still has support $0<X<b$.
At the hard choice set $\hat c=m,\hat\lambda=\lambda_H$ and
$\hat\tau=\hat u=0$. Use arbitrary fallback values on exceptional
samples without an optimizer in these two pieces.

Draw $U_0=0$ followed by the arrivals $U_1,U_2,\ldots$ of a
rate-one Poisson process on the positive half-line. Independently
draw $E\sim\operatorname{Exp}(1)$ and $G\sim N(0,1)$ independent of
each other. Write $\gamma$ for Euler's constant and put
$$
 K=e^{1-\gamma},\qquad
 S(\tau)=\sum_{j\ge0} e^{-U_j/\tau},\qquad
 B_*(\tau)=\tau\log\frac{\tau}{K S(\tau)}\quad (\tau>0).           \tag{1}
$$
Set $B_*(0)=0$. Let $\tau_*$ be its almost surely unique global
maximizer and $M=B_*(\tau_*)$. For $\tau_*>0$ put
$u_*=\tau_*/S(\tau_*)$ and $D=\tau_*\log u_*$. Otherwise take
$u_*=D=0$. In particular $D=M+(1-\gamma)\tau_*$.

**Theorem.** With probability tending to one the closed global
maximizer is unique. It is either the hard fit or a finite fit.
Jointly for any measurable maximizing choice,
$$
 \begin{aligned}
 n\lambda_0(m-c_0)&\Rightarrow E,&
 \sqrt n(\hat\lambda/\lambda_0-1)&\Rightarrow G,\\
 (\hat\tau,\hat u,L_{\max}-L_H)&\Rightarrow(\tau_*,u_*,M),&
 n\lambda_0(\hat c-c_0)&\Rightarrow E+D,\\
 n(\hat\lambda-\lambda_H)/\lambda_0&\Rightarrow \tau_*+M,&
 1_{\{\text{finite MLE exists}\}}&\Rightarrow 1_{\{\tau_*>0\}} .
 \end{aligned}                                                     \tag{2}
$$
At the hard choice the finite model approaches the supremum without
attainment, up to an event of vanishing probability. On the limiting
finite branch $M>0$, $\tau_*>K$ and $u_*>K$. Conditional on finite
attainment the following joint limit uses that same restriction,
$$
 (n\hat p,\hat a/n,(\log\hat q)/n)
 \Rightarrow (\tau_*,\lambda_0/\tau_*,c_0\lambda_0/\tau_*) .
$$
The effective endpoint $b e^{-\hat c}$ satisfies
$n\lambda_0(x_0-b e^{-\hat c})/x_0\Rightarrow E+D$. On the finite
branch this point lies below the sample maximum with probability
tending to one. The limiting probability of the hard choice has
an exact integral formula in section 5.

## 1. Exact finite profile

Fix $\lambda,a>0$ and set
$$
 \kappa=\lambda/\lambda_0,\quad \tau=n\lambda_0/a,\quad
 t=np=\kappa\tau,\quad u=q e^{-am},\quad
 F=\sum_i-\log(1-e^{-aY_i}),\quad A=e^{am}F .
$$
Write $L_H(\lambda)=n\log\lambda-n\lambda(\bar Y-m)$. The exact
gain at this same rate is
$$
 \begin{aligned}
 C_n(\kappa,\tau,u)&=L-L_H(\lambda)\\
   &=t\log u-n\log\Gamma(1+t/n)-uA+F+nR(p,q),\\
 R(p,q)&=\log\Gamma(q+p)-\log\Gamma(q)-p\log q .
 \end{aligned}                                                     \tag{3}
$$
This follows by using $\Gamma(1+p)=p\Gamma(p)$. At fixed $\lambda,a$
the exact maximizing $q$ is the unique solution of
$$
 \psi(q+p)-\psi(q)=F/n,                                         \tag{4}
$$
where $\psi$ is digamma. Indeed the left side decreases strictly
from infinity to zero by the digamma recurrence, decreasing trigamma
and the large-argument asymptotic. Below we keep $u$ in (3) to
control the exact maximum and its derivatives.

For $0<p\le1$, Jensen's inequality on the $p$th power of a
unit-rate gamma variable of shape $q$ gives $R(p,q)\le0$.
Convexity of $\log\Gamma$ also gives $-n\log\Gamma(1+t/n)\le\gamma t$.
Using
$$
 U_{nj}=n\lambda_0(Y_{(j+1)}-m),\qquad
 S_n(\tau)=\sum_{j=0}^{n-1} e^{-U_{nj}/\tau},
$$
we have $A\ge S_n(\tau)\ge1$. Maximizing the resulting upper bound
$t\log u+\gamma t-u S_n+F$ at $u=t/S_n$ yields
$$
 C_n\le t\log\frac{t}{K S_n(\tau)}+F .                          \tag{5}
$$
For $a\to\infty$ and $\lambda$ near $\lambda_0$,
$F/t\le C a e^{-a c_0}\to0$ uniformly since every $Y_i\ge c_0$.
In particular (5) keeps its sign information even for arbitrarily
small $\tau$. For a fixed sample the hard value at $m$ is approachable
by taking $a\to\infty$, $p=\lambda/a$ and $q=e^{am}/a$. Then
$u=1/a\to0$ and all terms in (3) vanish, using the gamma bound below.
The path removes the penalty at the observed contact.

## 2. Coupling and confinement at the sample scale

Use independent mean-one exponentials $E_1,E_2,\ldots$ and couple
all ordered samples by
$$
 n\lambda_0(m-c_0)=E_1,\qquad
 U_{nj}=\sum_{i=1}^{j}\frac{n}{n-i}E_{i+1},\qquad
 U_j=\sum_{i=1}^{j}E_{i+1}.
$$
This is the exponential spacing representation, obtained by factoring
the ordered density. In particular
$\lambda_0(\bar Y-m)=n^{-1}\sum_{i=2}^{n}E_i$.
We use on this coupling the consistency from the
[global argument](2026-12-13-genbeta-global.md). In particular any
sequence of finite global winners has $a\to\infty$,
$\lambda\to\lambda_0$ and $(\log q)/a\to c_0$. The only remaining
boundary competitors are shifted exponentials.
For precision, if consistency is invoked only in probability, all
pathwise uses below may be made along a further subsequence on which
these conclusions hold almost surely for all winners. Each row has
the correct sample law, and the subsequence principle then gives
convergence in probability on this coupling.

Almost surely $U_j/j\to1$ and $U_{nj}\ge U_j$ with convergence for
each fixed $j$. Thus $S_n\to S$ with two derivatives uniformly on
compact positive $\tau$ intervals. Powers of the marks multiplying
the exponential are absorbed by half its decay. Also
$$
 S(\tau)/\tau\to1\quad(\tau\to\infty),\qquad
 S_n(\tau)/\tau\to1\quad(\tau\to\infty,\ \tau=o(n)).             \tag{6}
$$
For the first limit sandwich the tail by geometric series using
$(1-\epsilon)j\le U_j\le(1+\epsilon)j$ eventually. The upper bound
for the second follows by domination by $S$. For the lower bound
use $j\le L\tau$ and $U_{nj}\le U_j/(1-L\tau/n)$. Summing up to
that cutoff gives lower limit at least
$\int_0^L e^{-(1+\epsilon)x}\,dx$. Take $L$ large and then
$\epsilon$ small. The proof allows data-dependent sequences.

A finite global winner needs $C_n\ge0$, since $L_H(\lambda)\le L_H$.
By consistency $\tau=o(n)$ and $p\to0$. Equation (5) rules out
$\tau\to0$ and, using (6), $\tau\to\infty$. The latter would give
$\limsup C_n/t\le-\log K<0$. Thus on almost every coupling path
all such winners eventually have $\tau$ in a compact subinterval of
$(0,\infty)$, possibly depending on the path. The unmaximized
upper bound before (5) then confines $u$ to a compact subinterval
of $(0,\infty)$ too, since $t$ is bounded above and away from zero.
Finally $B_*(\tau)\to-\infty$ as $\tau\to\infty$ and is strictly
negative for $0<\tau\le K$ since $S(\tau)>1$. It tends to zero at
zero by dominated convergence for $S$. Thus (1) has a maximizer.

## 3. Smooth convergence and uniqueness of the limit

On every compact box of positive $(\kappa,\tau,u)$, almost surely
in the coupling,
$$
 C_n\ \longrightarrow\
 C(\kappa,\tau,u)=\kappa\tau(\log u+\gamma)-uS(\tau)             \tag{7}
$$
uniformly with derivatives through order two. Indeed $a=n\lambda_0/\tau$,
$m=c_0+E_1/(n\lambda_0)$ and $q=u e^{am}$ grows at least exponentially.
For $q\ge1$ and $0\le p\le1$ use
$$
 R(p,q)=\int_0^p[\psi(q+v)-\log q]\,dv .
$$
The integrand and its derivatives in $(v,\log q)$ through order
two are $O(1/q)$ uniformly. For example use
$$
 \psi(z)-\log z=\int_0^\infty e^{-zs}
                 \left(\frac1s-\frac1{1-e^{-s}}\right)ds .
$$
The parenthesis is bounded and the $j$th derivative costs
$O(z^{-1-j})$. The identity follows by differentiating the integral
using the trigamma series and matching the limit at infinity.
The same estimates apply to the remaining $\log(1+v/q)$ term
with respect to $(v,\log q)$. The chain rule in (3) therefore
gives a polynomial in $n$ times an exponentially small bound for
$nR$ and its first two derivatives. Also
$$
 A=S_n(\tau)+
 \sum_{j=0}^{n-1}\sum_{k\ge2}
 \frac{\exp(-(k-1)am-kU_{nj}/\tau)}{k}.
$$
This remainder and its first two derivatives are exponentially
small on each box, by absorbing polynomial factors in $k,n,U_{nj}$
in the exponential and using $m\ge c_0$. So is $F=e^{-am}A$.
Taylor expansion of the log gamma term at one and step 2 give (7).
At a mark with $U_{nj}\to U_j$ the original selection factor
$(1-e^{-aY_{(j+1)}})^{q-1}$ tends to
$\exp(-u e^{-U_j/\tau})$, a Gumbel distribution function evaluated
at $U_j/\tau-\log u$. The sum of these log factors gives the loss
$-uS(\tau)$.
Maximizing $C(1,\tau,u)$ gives the unique $u=\tau/S(\tau)$ and
the profile $B_*(\tau)$.

To prove uniqueness, fix $j\ge1$. Given all other marks, $U_j$ is
uniform between its neighbors by exponential spacing splits.
The maximum value in (1) is a measurable nondecreasing function
of this mark, hence differentiable almost everywhere. Indeed use
a supremum over rational trials and zero, and test differentiability
by rational increments using monotonicity. When differentiable, every
winning trial has that same derivative since the maximum dominates
its value under either sign of perturbation with equality at the
actual point. The hard derivative is zero, and for a positive trial
the derivative is
$$
 w_j(\tau)=e^{-U_j/\tau}/S(\tau)>0 .
$$
Conditional integration and countable intersection give these
identities simultaneously at every mark almost surely. A hard and
a soft winner cannot tie. Two soft winners would have equal
$w_j$ for every $j$. The ratio of the weights for two distinct
marks identifies $\tau$, proving uniqueness. The winner is measurable,
for example by maximizing over finer rational grids on increasing
compact intervals, choosing zero when the supremum is zero.

At a positive winner one also has $B_*''(\tau_*)<0$ almost surely.
For completeness the mixed derivative of $B_*'$ in the mark is
$$
 \partial_{U_j}B_*'(\tau)
  =\partial_\tau w_j(\tau)
  =w_j(\tau)\left(U_j-\sum_{i\ge0}U_i w_i(\tau)\right)/\tau^2 .
$$
At every $\tau>0$ this is nonzero for some $j\ge1$. For a fixed such
index condition as above and work on the open set of $(\tau,U_j)$
where the derivative is nonzero. The zero set of $B_*'$ there is
locally a smooth graph of $U_j$ over $\tau$ by the implicit function
theorem. Points where $B_*''=0$ project onto critical values of
this graph, a null set by the one-dimensional Sard theorem and a
countable chart cover. The exceptional event is measurable by compact
exhaustion in $\tau$ testing the two zero conditions and a lower
bound $1/k$ on the absolute mixed derivative, using continuous
functions and countable dense sets. Integrate conditionally and take
the countable union over indices. All derivatives used here exist
by the same summable tails as in step 2. This excludes degeneracy
at a positive maximum.

## 4. Selection of the actual fit

On the coupling of step 2 consider any subsequence of finite winners.
Every limit point of $(\hat\tau,\hat u)$ is interior in the positive
quadrant and maximizes $C(1,\tau,u)$ against both the hard value
zero and every fixed positive trial. Indeed its value bounds the
limiting total gain from above by (7) and $L_H(\hat\lambda)\le L_H$.
For the lower bound take any fixed $(\tau,u)$ with
$\lambda=\lambda_H$, which tends to $\lambda_0$. If zero wins (1),
such a finite subsequence would force a tie with a positive trial,
excluded in step 3. Conversely if $M>0$ a fixed trial witnesses a
strict improvement over $L_H$ eventually. This proves convergence of
the choice, the gain and the parameters in (2) that involve only
the marks. In particular the exact hard indicator converges even
though arbitrarily small positive widths can approach the hard value.

On a soft path the limiting Hessian of $C(1,\tau,u)$ at the winner
is negative definite. Its $u$ diagonal is $-\tau/u^2$ and its Schur
complement is the strictly negative profile curvature of step 3.
In the full sample objective the $\kappa$ diagonal has the additional
term $-n/\kappa^2$ from $L_H$. Thus (7) gives strict concavity on a
small fixed convex neighborhood of the winning triple on each such
path, for all sufficiently large $n$. All global winners are there.
This proves uniqueness with probability tending to one, including
the hard case where the optimal shifted exponential is already
unique. Together with the approximation of the hard face in step 1
this proves the finite-attainment assertion.

Write $\kappa_H=\lambda_H/\lambda_0$. At a finite optimum the rate
score gives
$$
 n(\hat\kappa-\kappa_H)
   =\hat\kappa\,\kappa_H\,\partial_\kappa C_n(\hat\kappa,\hat\tau,\hat u)
   \ \longrightarrow\ \tau_*(\log u_*+\gamma)=\tau_*+M .
$$
This correction is zero on hard paths. Also
$n\lambda_0(\hat c-m)=\hat\tau\log\hat u$ on soft paths.
All reported-coordinate limits follow by substitution.

Finally $\sqrt n(\kappa_H-1)$ has a standard normal limit independent
of any fixed initial spacings, by removing those finitely many terms
from the CLT for $n^{-1}\sum_{i=2}^n E_i$ and taking its reciprocal.
The joint factorization extends to every bounded measurable test of
the entire spacing sequence by $L^1$ approximation with conditional
expectations on finite prefixes. Hence it applies to all the limiting
choices above. The convergences on the coupling and this independence
prove (2), including the conditional laws. As a further consequence,
twice the gain over the **specified** power truth has limit
$$
 2M+2E+G^2\ \stackrel{\rm law}{=}\ 2M+\chi^2_3 ,
$$
with the chi-square independent of $M$. Moving the hard endpoint to
$m$ at true rate contributes $2n\lambda_0(m-c_0)$ and then optimizing
the rate adds $2n(v-1-\log v)$ with $v=\lambda_0(\bar Y-m)$.

## 5. How often is the fit a boundary law?

Let $V_j=U_{j+1}-U_1$ for $j\ge0$. These marks start at zero and
are independent of $U_1$. Write
$$
 R(\tau)=\sum_{j\ge0}e^{-V_j/\tau},\qquad
 D_0=\max\left\{0,\inf_{\tau>K}
       \tau\log\frac{R(\tau)}{\tau/K-1}\right\}.
$$
Since $S(\tau)=1+e^{-U_1/\tau}R(\tau)$, some positive trial beats
the hard fit precisely when $U_1>D_0$, up to null equality.
The infimum is measurable by continuity on $\tau>K$. Thus the exact
limiting hard probability is
$$
 \boxed{p_H=1-E[e^{-D_0}].}                                    \tag{8}
$$

For a lower bound the event $U_j\le Kj$ for all $j\ge1$ implies
$S(\tau)\ge\sum_{j\ge0} e^{-Kj/\tau}>\tau/K$ for every $\tau$ by
left sums. The event says that the first $j$ successive intervals of
length $K$ have together at least $j$ Poisson points, for every $j$.
It is survival of the queue starting at one, subtracting one and
adding a fresh Poisson count of mean $K$ each step. These counts are
the offspring numbers of a branching process explored in queue order.
Its extinction probability is the smaller solution $\zeta$ of
$\zeta=e^{K(\zeta-1)}$ by iteration of the generating function from
zero. Thus $p_H\ge1-\zeta=0.59941\ldots$.

A single trial also gives an explicit upper bound. For $K<\tau<2K$,
conditioning on $R(\tau)$ yields
$$
 \Pr(B_*(\tau)>0)
  =(\tau/K-1)^\tau E[R(\tau)^{-\tau}]
  =\frac{(\tau/K-1)^\tau e^{-\gamma\tau}}{\Gamma(1+\tau)}.        \tag{9}
$$
Indeed the Poisson Laplace functional for $R(\tau)-1$ is
$$
 L(s)=\exp\left\{-\tau\int_0^s(1-e^{-v})\,dv/v\right\}.
$$
The gamma integral for the negative moment is
$\Gamma(\tau)^{-1}\int_0^\infty s^{\tau-1}e^{-s}L(s)\,ds$.
Use $(s^\tau L(s))'=\tau s^{\tau-1}e^{-s}L(s)$ and
$\lim_{s\to\infty}s^\tau L(s)=e^{-\gamma\tau}$, the latter by
integration by parts and $\Gamma'(1)=-\gamma$.
At $\tau=3$ this gives $1-p_H\ge0.02656\ldots$.
The [seeded checks](2026-12-13-genbeta-check.py) compare finite
and limiting likelihoods on a grid. Neither a grid nor the one-trial
bound in (9) evaluates the full optimization in (8).

These results concern fixed $c_0>0$. At $c_0=0$ the bound
$F/t\to0$ used in step 1 has no such justification and the density
also has the finite representation $q=1$. That case is separate.
