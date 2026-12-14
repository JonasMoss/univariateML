# Growing CMB at geometric truth with canonical probability held

[Count-law closure](counts.md#unbounded-ideal-size) · [Pointwise programme](README.md)

**Written theorem.** Fix a canonical probability $0<p<1/2$ and let
$w=p/(1-p)$. Fit the Conway–Maxwell–binomial with unrestricted real
dispersion $\nu$ and integer size $D\ge0$ **without** an allocation cap.
The weights are $w^k\binom Dk^\nu$ for $0\le k\le D$.
Observe $n$ iid geometric counts with probabilities
$(1-\lambda)\lambda^k$ for $0<\lambda<1$. All such laws lie in the
weak closure. The selection rule changes at $\lambda=w$.

Let $M=\max_i X_i$, $b_0=\log\lambda$ and $\delta=b_0-\log w$.
For a finite fit put $b=\log w+\nu\log D$ when $D\ge2$.
On the geometric face take $D=\infty$, $\nu=0$ and $b$ equal to
the log of the fitted geometric ratio. At fixed $k$ the log weight is
$$
 bk-\nu H_D(k),\qquad
 H_D(k)=F(k)-\sum_{j=0}^{k-1}\log(1-j/D),\qquad F(k)=\log(k!).
$$
Put $H_\infty=F$. With expectation under truth define
$$
 T(k)=(k,-F(k))^\top,\qquad I=\operatorname{Cov}(T),\qquad
 Z_n=\frac1{\sqrt n}\sum_i(T(X_i)-ET)\ \Rightarrow\ Z\sim N(0,I).
$$
The covariance is positive definite by the values at $0,1,2$.
A closed maximizing law exists eventually almost surely. The statements
below hold for every maximizing selection with arbitrary definitions
on exceptional samples. A finite winner means an ordinary attained
maximum. A geometric winner means the ordinary supremum is approached
as size diverges.

## Two regimes

**At $\delta=0$**, with probability tending to one the unique optimum
has $\hat D=M$. Jointly,
$$
 \sqrt n\,(\hat b-b_0)=\sqrt n\log M\,\hat\nu
 = Z_{n,1}/I_{11}+o_P(1)
 \quad\text{on this event},\qquad
 I_{11}=\lambda/(1-\lambda)^2.
$$
Since $M/\log n\to1/|\log\lambda|$ in probability, one may replace
$\log M$ by $\log\log n$ in the dispersion limit. The lattice effect
on size is given by $P(M\le m)=(1-\lambda^{m+1})^n$. Along integer sequences $m_n$
with $n\lambda^{m_n+1}\to t\in(0,\infty)$,
$$
 P(\hat D\le m_n+j)\to\exp(-t\lambda^j)\qquad(j\in\mathbb Z),
$$
independently in the limit of the Gaussian fluctuation.

**At $\delta\ne0$**, put $S_n=Z_{n,2}-I_{21}Z_{n,1}/I_{11}$,
$J=I_{22}-I_{21}^2/I_{11}$ and define
$$
 U_{n,2}=\operatorname{sgn}(\delta)
       \max(0,\operatorname{sgn}(\delta)S_n/J),\qquad
 U_{n,1}=(Z_{n,1}-I_{12}U_{n,2})/I_{11}.
$$
Then
$$
 \sqrt n\,(\hat b-b_0,\hat\nu)^\top=U_n+o_P(1),\qquad
 \mathbf1_{\{\hat D<\infty\}}
      =\mathbf1_{\{\delta S_n>0\}} \quad
       \text{with probability tending to one}.
$$
Thus each branch wins with limiting probability one half. On the
finite branch the size grows exponentially in $\sqrt n$. More precisely
$\log\hat D/\sqrt n$ converges jointly with the scaled pair to
$\delta/U_2$ in the extended half-line, using $+\infty$ at $U_2=0$,
where $U$ uses $Z$ in place of $Z_n$. Conditioning on a finite win
restricts this law to $\delta S>0$.

## Global existence and localization

Every observation's weight is positive under truth. Eventually the
sample contains $0,1,2$ and has arbitrarily large maximum almost
surely. The [closure classification](counts.md#conwaymaxwellbinomial)
leaves only finite ordinary laws with $D\ge M$ and the geometric face
as positive likelihood candidates. A fixed finite design approaching
infinite dispersion in either direction would lose a required cell.

Let $P$ be truth and $P_n$ the empirical law. Almost surely
$\operatorname{KL}(P_n,P)\to0$. Indeed empirical cross entropy tends to
the finite true entropy by the strong law, and empirical entropy has
liminf at least that entropy by Fatou on the countable cells.
Nonnegative KL gives the reverse bound. Thus even the laws $Q$ within
one unit of **total** log likelihood below truth satisfy
$$
 \operatorname{KL}(P_n,Q)
 \le \operatorname{KL}(P_n,P)+1/n.
$$
All these laws approach truth in total variation uniformly by Pinsker.
The ratio $Q(1)/Q(0)=e^b$ gives $b\to b_0$. For finite designs
$\nu=(b-\log w)/\log D\to0$ since $D\ge M$.

In particular all competitive $b$ lie eventually in a deterministic
compact subinterval of $(-\infty,0)$. For finite $D$ and $k\le D$,
$0\le H_D(k)=k\log D-\log\binom Dk\le k\log D$. Thus
$$
 \exp(bk-\nu H_D(k))\le \max(e^b,w)^k,
$$
using $\nu\ge0$ and $\nu<0$ respectively. Along any maximizing
sequence take a subsequence with convergent $b$ and fixed or diverging
$D$. For fixed $D$ this fixes a finite limiting $\nu$. For diverging
$D$ the geometric envelope gives convergence of the normalizer to the
one at the limiting $b$ and $\nu=0$. Maximization on the face itself
is continuous in this compact range. The limit therefore attains the
closed supremum. Every face candidate is approximated by finite designs
by keeping $b$ fixed. Measurable selections exist since the data are
countable.

## A uniform likelihood expansion retaining the cutoff gain

Write $L_D(b,\nu)$ for the log likelihood, with $D\ge M$. At a finite
design temporarily allow $b,\nu$ to vary independently for the
expansion. The base $(b_0,0)$ at that design is a truncated geometric
law and need not obey the hold. Its exact gain over truth is
$$
 B_D=-n\log(1-\lambda^{D+1}),\qquad B_\infty=0.
$$
The maximum formula implies both $n\lambda^{M+1}$ and its reciprocal
are tight. Indeed for small $\epsilon$ a union bound gives
$P(n\lambda^{M+1}<\epsilon)\le\epsilon/\lambda$ by rounding the
threshold, while $P(n\lambda^{M+1}>K)\le e^{-K}$ by the same formula.
Consequently $B_M=O_P(1)$ and
$$
 B_M-B_{M+1}\ \ge\ (1-\lambda)n\lambda^{M+1}
$$
is bounded away from zero in probability.

The score at the truncated base, divided by $\sqrt n$, is
$Z_n+o_P(1)$ uniformly over $D\ge M$. To see this, let
$g_D=H_D-F$ on $k\le D$, zero past the cutoff. Then
$0\le g_D(k)\le k^2/D$ by bounding the increasing summand by its
integral up to $k$ and using $x+(1-x)\log(1-x)\le x^2$.
Uniformly the centered correction is bounded by
$$
 M^{-1}\sum_k k^2|\sqrt n(P_n(k)-P(k))|=o_P(1),
$$
since the sum has expectation at most $\sum k^2\sqrt{P(k)}<\infty$.
Replacing untruncated expectations by those conditional on $X\le D$
costs at most $O_P(\sqrt n(1+M^2)\lambda^{M+1})=o_P(1)$ in
the scaled score, by geometric summation.

Along the segment from $(b_0,0)$ to any competitive finite trial the
weights are bounded by $r^k$ for a deterministic $r<1$, by the
endpoint bounds and log linearity. The per-observation negative
Hessian is the covariance of $(k,-H_D(k))$ under the corresponding
weights. It tends uniformly to $I$ along these segments, by
$H_D(k)\le F(k)+k^2/D$, convergence at fixed indices and domination.
On the geometric face use just the first coordinate. The same
bounds apply at feasible trials in any bounded scaled neighborhood.
Writing $u=\sqrt n(b-b_0,\nu)^\top$ gives
$$
 L_D(b,\nu)-L_\infty(b_0,0)
 = B_D+u^\top Z_n-\tfrac12 u^\top Iu
     +o_P(1)(\|u\|+\|u\|^2).
 \tag{1}
$$
The remainder bound is simultaneous over the indicated trials.
Since $B_D\le B_M=O_P(1)$ and truth is feasible in the closure, every
maximizer has $u=O_P(1)$ by strict quadratic curvature.

## Coincident odds

At $\delta=0$ the exact restriction is $u_2=u_1/\log D$ for finite
$D$, so the second coordinate vanishes uniformly for tight $u$.
At $D=M$ every bounded first coordinate is attainable. Comparing
(1) to this design with $u_1=Z_{n,1}/I_{11}$ gives simultaneous loss
at least $B_M-B_{M+1}+o_P(1)$ for any proposed winner at a larger
size, including infinity. The strict cutoff gap proves selection,
and the one-dimensional quadratic gives the claimed normal limit.
For fixed $M\ge2$ the log likelihood is strictly concave in $\nu$
because $\log\binom Mk$ is nonconstant under every finite tilt.

For independence of the lattice and Gaussian limits put
$V=X-EX$. For real $z$ and $m=m_n+j$ the joint transform is
$$
 E[e^{iz Z_{n,1}}\mathbf1_{\{M\le m\}}]
 =\big(E[e^{izV/\sqrt n}\mathbf1_{\{X\le m\}}]\big)^n
 \to e^{-z^2 I_{11}/2-t\lambda^j}.
$$
The omitted tail in the single-observation transform differs from
$\lambda^{m+1}$ by at most $O((m+1)\lambda^{m+1}/\sqrt n)=o(1/n)$.

## Distinct odds

At $\delta\ne0$, any finite contender with bounded $u$ has
$$
 u_2\log D=\sqrt n\,\delta+u_1.
$$
Thus $D\ge\exp(c\sqrt n)$ for some $c>0$ on each bounded scaled
set, $B_D=o(1)$ and $\delta u_2>0$. Conversely any fixed target
$u$ with $\delta u_2>0$ is recovered by rounding
$\exp((\sqrt n\,\delta+u_1)/u_2)$ to the nearest integer and taking
$\nu=(\delta+u_1/\sqrt n)/\log D$. This keeps the first coordinate
exact, the second within $o(1)$ and $D\ge M$ with probability
tending to one. Points with $u_2=0$ are on the face. Therefore the
scaled fit differs by $o_P(1)$ from the quadratic optimum $U_n$ on
$\delta u_2\ge0$. Explicitly, on bounded score sets take a finite
net of a compact half-ball containing the quadratic optimizers.
The recovered values approximate the optimal gain uniformly as the
mesh goes to zero. Equation (1), tightness and the positive minimum
eigenvalue of $I$ then force proximity to $U_n$.

To prove **exact** face selection when $\delta S_n<0$, even finite
designs with arbitrarily small $|u_2|$ must be compared. For a finite
candidate with bounded $u$, compare to the geometric law at that
same $b$. Uniformly,
$$
 \frac{L_D(b,\nu)-L_\infty(b,0)}{u_2}
 = Z_{n,2}-I_{21}u_1-\tfrac12 I_{22}u_2+o_P(1).
 \tag{2}
$$
Indeed $L_D(b,0)-L_\infty(b,0)=-n\log(1-e^{b(D+1)})$,
whose absolute value after division is at most
$K\sqrt n\, r^D\log D=o(1)$ since
$|u_2|\ge\sqrt n|\delta|/(2\log D)$. Expand the remaining difference
in $\nu$ at fixed $b$ using the same covariance convergence. The
second score at $(b,0)$ divided by $\sqrt n$ is
$Z_{n,2}-I_{21}u_1+o_P(1)$ by integrating the mixed Hessian from
$(b_0,0)$. This proves (2) without dividing an uncontrolled
quadratic approximation error by a vanishing coordinate.

On the projected face $U_{n,2}=0$ a proposed finite winner would have
$u_1=Z_{n,1}/I_{11}+o_P(1)$ and $u_2=o_P(1)$. The right side of
(2) is then $S_n+o_P(1)$, giving a strict loss whenever $\delta S_n$
is bounded strictly below zero. Conversely, for $\delta S_n$ bounded
strictly above zero the projection stays off the face. Since
$S_n\Rightarrow N(0,J)$ with $J>0$, the inconclusive strip has
arbitrarily small limiting probability. This proves both selection
and the joint size law by the exact logarithmic restriction.

These are pointwise results. They do not assert uniformity as the
geometric truth moves through the held odds.
