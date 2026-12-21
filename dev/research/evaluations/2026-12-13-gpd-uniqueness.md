# A unique joint GPD fit on algebraic samples under real Schanuel

Written review extending [#68](https://github.com/JonasMoss/univariateML/issues/68) · 2026-12-13 · Base `499760382`

**Theorem.** Hold a finite threshold $\mu$ and take $n\ge1$ strictly positive
excesses $y_i$ above it. Fit the generalized Pareto distribution with
$\sigma>0$ and $\xi\ge-1$, including the uniform density at its upper endpoint.
A maximum exists. If all ratios $y_i/\max_j y_j$ are algebraic, the maximizing
pair is unique by the two-exponent case of [real Schanuel](../transcendence/README.md). This includes
positive algebraic excesses and permits arbitrary common rescaling.

That case says that for rationally independent real $u,v$,
$\mathbb Q(u,v,e^u,e^v)$ has transcendence degree at least two.
In fact every ratio of likelihoods of distinct candidates below is then
transcendental. The only candidates are the optimal uniform, the optimal
exponential and the nonzero interior stationary fits. The exponential can
be included even when the joint score there is nonzero.

The [earlier argument](2026-11-25-ties-math-report.md#schanuel-and-the-gpd-uniform-boundary)
compares stationary fits with the uniform. We extend the
[Lomax argument](2026-12-13-lomax-transcendence.md) across both signs of
shape. A key step rules out rational ratios of distinct nonzero stationary
shapes **unconditionally**. No root count or curvature hypothesis is needed.

## Attainment and the candidate set

Set $M=\max_i y_i$, $x_i=y_i/M$, $s=\sigma/M$ and $b=\xi/s$.
Write $L$ for likelihood divided by $M^{-n}$, the likelihood at the
optimal uniform. At $\xi=-1$ the uniform gives $L=s^{-n}$ for $s\ge1$
and zero otherwise. Its unique best scale is $s=1$. For $-1<\xi<0$
a data point at the upper endpoint has zero density, so a competing fit
requires $b>-1$. This leaves the uniform optimum as the sole candidate
at $b=-1$.

Use the [dossier's profile](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#certificate)
with $D$ as there and $P$ denoting a product here. On $I=(-1,\infty)$ put

$$
 P(b)=\prod_i(1+b x_i),\qquad A(b)=\frac{\log P(b)}n,\qquad
 D(b)=A(b)/b,\qquad D(0)=\bar x .
$$

The removable extension $D$ is positive and analytic. For $\xi\ne0$ each
normalized density is $s^{-1}(1+b x_i)^{-1-1/\xi}$ on this chart.
At $\xi=0$ it is $s^{-1}\exp(-x_i/s)$. Thus in all cases

$$
 \frac1n\log L=-\log s-A(b)-D(b)/s .
$$

At fixed $b$ the derivative in $s$ is $(D-s)/s^2$. The optimum is uniquely
$s=D$ unless $b<0$ and $D>-1/b$, when the shape floor forces $s=-1/b$.
For $A\le-1$ the optimum is therefore uniform with $s=-1/b>1$ and loses
strictly. For $A>-1$ it has $\xi=A$ and mean log likelihood

$$
 h(b)=-\log D(b)-A(b)-1 .
$$

Since $A'=\overline{x_i/(1+b x_i)}>0$ and some $x_i=1$, $A$ maps $I$
onto $\mathbb R$. At $c=A^{-1}(-1)$ the same formula gives $h(c)=\log(-c)<0$.
As $b\to\infty$, $A=\log b+\overline{\log x_i}+o(1)$ and
$h=\log b-\log A-A-1\to-\infty$. Thus $h$ attains a maximum on
$[c,\infty)$, and comparison with the uniform proves attainment.
Every winner other than the uniform lies in $(c,\infty)$ with $h'=0$.
At zero the fitted scale is $\bar x$ and
$h'(0)=\overline{x_i^2}/(2\bar x)-\bar x$.

## Stationarity and arithmetic

Assume henceforth that the $x_i$ belong to the field $K$ of real algebraic
numbers. Write

$$
 U=bA',\quad 1-U=\overline{(1+b x_i)^{-1}}>0,\quad
 H=nP-bP',\quad B=\frac{U}{1-U}=\frac{bP'}{H}.
$$

Both $P'$ and $H=nP(1-U)$ are positive on $I$. For $b\ne0$,
$b h'=1-U/A-U$, so stationarity is equivalent to $A=B$.
In particular $B>-1$ throughout $I$. At zero $A=B$ is automatic
and cannot serve as a score test.

At any nonzero stationary $b$, both $b$ and $A(b)$ are transcendental.
An algebraic $b$ would give nonzero algebraic $nB(b)$ with algebraic
exponential $P(b)$, violating Hermite–Lindemann. An algebraic $B(b)$
would make $b$ algebraic by clearing the denominator, since $B$ is
nonconstant by $U'=\overline{x_i/(1+b x_i)^2}>0$.

There is also a rational expression for the rescaled height. At such a
point $D=B/b=P'/H$, so

$$
 e^n L=F(b),\qquad F=\frac{H^n}{(P')^nP}.
$$

The numerator and denominator have degrees $n(n-1)$ and $n^2$, since
$H=\sum_i\prod_{j\ne i}(1+b x_j)$. Hence $F$ is nonconstant and
$b$ is algebraic over $K(F(b))$. In particular $F(b)$ is transcendental.
All formulas allow repeated maxima. For constant samples $x_i=1$,
$A=\log(1+b)<b=B$ off zero and $h'(0)=-1/2$, leaving only the uniform
as a possible winner, even for $n=1$.

## An unconditional obstruction to rational ratios

Since $P$ maps $I$ bijectively onto $(0,\infty)$ with positive derivative,
define the real analytic function on the whole real line

$$
 G(t)=B\big(P^{-1}(e^{nt})\big).
$$

Then $G(0)=0$, and $G(t)=t$ at the stationary shapes.
As $t\to-\infty$ the inverse tends to $-1$, and $1-U\to\infty$ from
the maximum observations. Thus $G(t)\to-1$. As $t\to+\infty$,
$b=P^{-1}(e^{nt})\sim e^t/\exp(\overline{\log x_i})$ and
$1-U\sim\overline{1/x_i}/b$. Consequently

$$
 G(t)\sim \frac{e^t}{\exp(\overline{\log x_i})\,\overline{1/x_i}} .
$$

For distinct nonzero stationary coordinates $b_1,b_2$, suppose
$A(b_2)=q A(b_1)$ with $q=a/d\in\mathbb Q$, $d>0$, $a\ne0$.
Then $(b_1,b_2)$ belongs to the set of $(u,v)\in I^2$ satisfying

$$
 P(v)^d=P(u)^a,\qquad B(v)=q B(u).
$$

This set is semialgebraic over $K$, since all denominators are positive,
including powers of $P$ when $a<0$. By real quantifier elimination its
projection to $u$ is semialgebraic over $K$. The projection contains the
transcendental $b_1$, hence an open interval about it. Indeed every nonzero
polynomial in a finite description has locally constant nonzero sign there.

For each such $u$, the first equation fixes $v$ uniquely by $A(v)=qA(u)$.
Writing $t=A(u)$ now gives $G(qt)=qG(t)$ on an open interval, and hence
everywhere by real analyticity. This continuation concerns the functions
on the whole chart, independently of the constrained profile. As
$t\to+\infty$, negative $q$ gives left limit $-1$ and right limit
$-\infty$. For positive $q$ the ratio $G(qt)/G(t)\sim e^{(q-1)t}$
can equal $q$ identically only for $q=1$. Then $b_1=b_2$ by injectivity
of $A$. This proves irrationality for both signs, including mixed pairs.

## Likelihood comparisons

The normalized uniform and exponential heights are $1$ and
$e^{-n}\bar x^{-n}$. Their ratio is transcendental by Hermite–Lindemann.
A nonzero stationary height divided by the exponential height is
$F(b)\bar x^n$, also transcendental unconditionally.

The remaining comparisons use two-exponent real Schanuel.

- Apply it to $1,A(b)$, rationally independent by transcendence of $A(b)$.
  These numbers and their exponentials are algebraic over $K(e,b)$ since
  $A=B$ and $e^{nA}=P(b)$. Thus $e,b$ are algebraically independent,
  and so are $e,F(b)$ by the finite algebraic relation above.
  The ratio to the uniform, $e^{-n}F(b)$, is transcendental.
- Apply it to $A(b_1),A(b_2)$, rationally independent by the preceding
  obstruction. The two numbers and their exponentials are algebraic over
  $K(b_1,b_2)$, so $b_1,b_2$ are algebraically independent. The same
  follows for $F(b_1),F(b_2)$, making their ratio transcendental.

Here adjoining $K$ never changes transcendence degree over $\mathbb Q$.
This exhausts the candidate pairs and proves uniqueness.

## Further consequence under full real Schanuel

Assume the analogous transcendence degree bound for every finite number
of rationally independent real exponents. Then $e$ and **all** the distinct
nonzero stationary coordinates in any finite list are algebraically
independent together. To see this, select a rational basis
$1,A(b_1),\ldots,A(b_r)$ from $1$ and the listed shapes, retaining $1$.
As above, Schanuel gives algebraic independence of $e,b_1,\ldots,b_r$.

Any omitted shape $A(v)$ has an expansion
$q_0+\sum_i q_i A(b_i)$ with rational coefficients. Consider the set of
$(z,u_1,\ldots,u_r)$ with $z>0$, $u_i\in I$ for which some $w\in I$ satisfies

$$
 P(w)=z^{nq_0}\prod_i P(u_i)^{q_i},\qquad
 B(w)=q_0+\sum_i q_i B(u_i).
$$

It is semialgebraic over $K$ by clearing rational powers of positive
quantities and projecting. It contains $(e,b_1,\ldots,b_r)$ and therefore
an open neighborhood by the same polynomial sign argument in several
variables. The first equation again fixes $w$. Changing variables to
$t_0=\log z$, $t_i=A(u_i)$ and continuing analytically gives on all of
$\mathbb R^{r+1}$

$$
 G\Big(q_0 t_0+\sum_i q_i t_i\Big)=q_0+\sum_i q_i G(t_i).
$$

At the origin $q_0=0$. On each coordinate axis the previous asymptotics
force each nonzero $q_i$ to equal one. Two such coefficients would imply
$G(2t)=2G(t)$, impossible. This leaves only zero or a repeated shape,
both excluded. Hence the basis includes every listed shape.

Replacing each $b_i$ by $F(b_i)$ preserves independence. Thus all the
normalized nonuniform candidate likelihoods are jointly algebraically
independent, including the exponential. Indeed its likelihood recovers
$e^n$ over $K$, after which the other likelihoods recover all $F(b_i)$.

## Scope

Positive rational observation weights reduce to multiplicities after
clearing denominators, which raises likelihood ratios to a common positive
integer power.

The [exact real-data crossing](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#joint-maxima-need-not-be-unique)
remains consistent with the theorem. Its smaller normalized
observation $a_*$ must be transcendental under two-exponent real Schanuel.
Threshold ties, a free threshold and shapes below the fitting floor lie
outside the theorem. These arithmetic arguments give no quantitative
separation bound for a numerical certificate.
