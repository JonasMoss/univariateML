# Hellinger distance with one moving power-law endpoint

Written theorem and proof, 14 December 2026. No Lean verification
is claimed. The object here is the family of probability laws.
The result applies even if there is no global likelihood maximizer.

## Joint modulus

Let $b$ be an upper endpoint, $v=(a,\eta)$ a vector including the
edge exponent $a>0$, and $q_{b,v}=\sqrt{f_{b,v}}$ a square root of
a Lebesgue density on $\mathbb R$. An exponent $a$ describes mass of
order $t^a$ in the final interval of length $t$. Use
$$
 H^2(P,Q)=1-\int\sqrt{dP\,dQ}=\tfrac12\|q_P-q_Q\|_2^2.
$$
For $0<t<1$ define
$$
 J_a(t)=\int_t^1 y^{a-3}dy
 =\begin{cases}
 (1-t^{a-2})/(a-2),& a\ne2,\\
 \log(1/t),& a=2,
 \end{cases}
 \qquad \Psi_a(t)=t^a+t^2J_a(t),\qquad \Psi_a(0)=0.
$$
Fix a compact parameter box in an open chart. Assume the following
on a neighborhood of the box.

1. The density vanishes to the right of $b$. For $0<y<r_0<1$,
   $q_{b,v}(b-y)=y^p c(b,v,y)$, where $p=(a-1)/2$. The function
   $c$ is jointly continuous down to zero and bounded above and away
   from zero. For $y>0$ it is continuously differentiable in $b,y$
   with $|\partial_b c|\le C$ and $|\partial_y c|\le C y^{\gamma-1}$
   for some $\gamma>0$, uniformly. The derivative in $b$ here keeps
   the **distance** $y$ fixed.
2. At fixed $b$ the map $v\mapsto q_{b,v}$ is continuously differentiable
   in $L^2$, with derivative $B_{b,v}$ jointly continuous in $(b,v)$.
   On every fixed region $x\le d<b$ the restricted map is jointly
   continuously differentiable in $L^2$ locally in $(b,v)$.
   This controls changes away from the endpoint, including any tail.
3. The columns of $B_{b,v}$ are linearly independent. At $a>2$ the
   endpoint derivative at fixed **observation** $x$, defined on the
   restrictions in assumption 2 and set to zero above $b$, is linearly
   independent of those columns. The proof below shows this derivative
   belongs to $L^2$. One can check independence on an interior interval.

**Theorem.** Uniformly for sufficiently close pairs of parameters in the
box, with $t=|b'-b|$ and $w=v'-v$,
$$
 H^2(P_{b,v},P_{b',v'})
 \asymp \|w\|^2+\Psi_a(t)
 \asymp \|w\|^2+\Psi_{a'}(t).                                  \tag{1}
$$
Here $\asymp$ means upper and lower bounds with common positive constants
depending on the box and model. In particular the constants remain
valid for exponents approaching two from either side. Holding some
coordinates fixed simply restricts (1) to those pairs. Reflection
gives the corresponding lower endpoint theorem.

For a fixed exponent, the three squared distance orders for the
endpoint alone are $t^a$ below two, $t^2\log(1/t)$ at two, and $t^2$
above two. Keeping $J_a$ unexpanded matters for drifting exponents.
The two endpoint terms $\Psi_a(t)$ and $\Psi_{a'}(t)$ need not be
comparable by themselves. The shape displacement in (1) matters.

## Proof and leading constants

Consider arbitrary pairs converging to the same parameter $(b_*,v_*)$.
An asterisk denotes evaluation there, including $c_*=c(b_*,v_*,0)$.
Decompose the difference of roots as
$$
 q_{b',v'}-q_{b,v}=D+B_* w+o_{L^2}(\|w\|),\qquad
 D=q_{b',v}-q_{b,v}.                                            \tag{2}
$$
This uses the fundamental theorem of calculus in the nuisance coordinates.
Take $t>0$ for the endpoint comparison. Write $l=\min(b,b')$.
Up to an overall sign, on the common support near $l$ the difference
$D$ at $x=l-y$ is
$$
 (y+t)^p c(l+t,v,y+t)-y^p c(l,v,y).
$$
There is also the strip $l<x<l+t$ with squared norm
$(c_*^2+o(1))t^a/a$. On $0<y<t$ the squared norm is $O(t^a)$ by
integrating both squared roots. For $t\le y\le r<r_0/2$ the absolute
difference is at most $C t y^{p-1}$ by the derivative bounds. On
$x\le l-r$ the norm is $O_r(t)$ by restriction to $x\le b_*-r/2$.
All powers in these estimates use the varying $a$.

### Below two

If $a_*<2$, then
$$
 \frac{\|D\|_2^2}{t^a}\longrightarrow
 c_*^2\left\{\frac1{a_*}+
 \int_0^\infty[(1+u)^{p_*}-u^{p_*}]^2du\right\}.               \tag{3}
$$
Indeed substitute $y=tu$ on the common interval. On bounded
$u$ intervals there is an integrable bound from the compact lower
bound on $a>0$. Beyond $u=1$ use $C u^{a-3}$ from the derivative
estimate, integrable uniformly with $a$ bounded away from two on
the left. The region away from the endpoint contributes
$O_r(t^{2-a})$ after scaling. At $a_*=1$ only the strip contributes
to the constant.

### Through two

If $a\to2$, then $J_a(t)\to\infty$ and $t^{a-2}/J_a(t)\to0$.
For the first claim integrate down to any fixed positive cutoff and
then send the cutoff to zero. For the second use
$t^{a-2}/J_a(t)=1/J_a(t)-(a-2)$. We claim
$$
 \|D\|_2^2=(c_*^2 p_*^2+o(1))\,t^2J_a(t).                     \tag{4}
$$
The strip and $0<y<t$ are negligible on this scale. On $[t,r]$
subtract $p c(l,v,0)t y^{p-1}$ from the displayed common difference.
With $\beta=\min(1,\gamma)$ the absolute remainder is bounded by
$$
 C\{t^2y^{p-2}+t y^{p-1+\beta}\}.
$$
The first term uses Taylor expansion of the power, the second
uses $|c(l,v,y)-c(l,v,0)|\le C' y^\gamma$ and the bounds on the
two partial derivatives. The squared integral of the remainder
is $O(t^a+t^2)$ for $a$ sufficiently close to two. Indeed integrate
$y^{a-5}$ and $y^{a-3+2\beta}$ respectively. The principal term
has squared norm $p^2c(l,v,0)^2t^2(J_a(t)-J_a(r))$. Together with the
bound away from the edge this proves (4). No restriction on
$(a-2)\log(1/t)$ was needed.

### Orthogonality in the preceding two regimes

For $a_*\le2$ the normalized difference $D/\|D\|_2$ converges weakly
to zero in $L^2$. Its norm outside any neighborhood of the limiting
endpoint tends to zero by (3) or (4) and the bound $O_r(t)$.
Inside such a neighborhood the $L^2$ norm of any fixed test function
can be made arbitrarily small. Thus the cross term with $B_*w$ in
(2) is $o(\|D\|_2\|w\|)$ by finite dimensionality. We obtain
$$
 2H^2=\|D\|_2^2+\|B_*w\|_2^2+
             o(\|D\|_2^2+\|w\|^2).                            \tag{5}
$$
In particular optimizing over nearby nuisance adjustments cannot
reduce the leading endpoint cost here. For example, a competitor
no worse than $w=0$ must have $\|w\|=O(\|D\|_2)$ and then (5)
bounds its squared distance below by $(1-o(1))\|D\|_2^2/2$.
This is a local statement. A remote alias requires its own analysis.

### Above two

If $a_*>2$ choose $\delta>0$ with $a\ge2+\delta$ eventually.
Dividing the squared bounds for the strip and the common part up
to $r$ by $t^2$ gives a bound $C(t^\delta+r^\delta)$. The candidate
derivative $A_*$ with respect to $b$ at fixed $x$ is bounded near
the edge by $C y^{p_*-1}$, with squared integral $O(r^\delta)$
on the last interval of length $r$. Away from the edge, restriction
and continuous differentiability give convergence of the signed
difference quotient to $A_*$ in $L^2$. Taking $r\downarrow0$
proves the same on the full line, and
$$
 2H^2=\|(b'-b)A_*+B_*w\|_2^2+o(t^2+\|w\|^2).                 \tag{6}
$$
Here nuisance adjustment can remove the projection of $A_*$ onto
the span of $B_*$. The rank assumption keeps the residual nonzero.

### Uniformity

In (3) the squared norm is comparable to $\Psi_a(t)$ because
$t^{2-a}J_a(t)\to1/(2-a_*)$ when $a_*<2$. In (4) the integral
term dominates, and in (6) $\Psi_a(t)/t^2\to1/(a_*-2)$.
The rank assumptions now give upper and strictly positive lower
bounds on the ratio in (1) along each converging subsequence.
The case $t=0$ follows from (2) alone. A failure of uniform bounds
for arbitrarily close pairs would produce ratios tending to zero
or infinity and, by compactness, such a converging subsequence.
Interchange the two parameters to obtain the second comparison.

## Power beta

Use the scaled version of the [power-beta endpoint model](2026-12-02-asymp-pbcrit-report.md)
with **both** endpoint and shape allowed to change,
$$
 f_{b,a}(x)=a b^{-a}(b-x)^{a-1}\mathbf1_{\{0<x<b\}},
 \qquad a,b>0.
$$
Take any compact positive box and $r_0$ smaller than its minimum $b$.
Then $c=\sqrt a\, b^{-a/2}$. The derivatives of the log density on the
interior are
$$
 S_a=1/a+\log(1-x/b),\qquad S_b=(a-1)/(b-x)-a/b.
$$
Each square-root derivative there is $q S_j/2$. Away from the
moving edge these are bounded on a common compact observation set,
and zero to the left of zero. At fixed $b$ the derivative in $a$
is justified in $L^2$ by the integrable squared envelope
$C z^{a_{\min}-1}(1+\log^2 z)$ in $z=1-x/b\in(0,1)$, taking
$a_{\min}>0$ slightly below the box. Joint continuity of this
derivative follows from the same uniform tail bound on $0<z<\varepsilon$
and dominated convergence away from the moving edge.
The log term is nonconstant and for $a>2$ the simple pole is
independent of it. This verifies the hypotheses. Also
$\|B_{b,a}\|_2^2=1/(4a^2)$ since $-\log z$ is exponential of rate $a$.

Let $s=|\log(b'/b)|$. Uniformly for sufficiently small $s+|a'-a|$,
$$
 H^2(P_{b,a},P_{b',a'})\asymp (a'-a)^2+\Psi_a(s).              \tag{7}
$$
This holds for **all** $b,b'>0$ with shapes in a compact positive
interval. Rescale both observations by $1/b$, preserving Hellinger
distance, and use $t=|b'/b-1|=s(1+O(s))$. Replacing $t$ by $s$
changes $t^a$ by a relative $O(s)$ and $J_a$ by $O(s^{a-1})$,
which suffices in (1).

For $a>2$ the information in $(\log b,a)$ equals
$$
 I=\begin{pmatrix}
 a/(a-2)&-1/(a-1)\\
 -1/(a-1)&1/a^2
 \end{pmatrix}.
$$
Indeed the log endpoint score is $(a-1)/z-a$. Use
$E z^h=a/(a+h)$ and differentiate in $h$ at $0$ and $-1$ to
calculate the moments. Multiplying (6) by four gives the quadratic
form of $I$ for $8H^2$ at this fixed shape. Optimizing locally over
the shape displacement gives the Schur complement
$a/((a-2)(a-1)^2)$ for the log endpoint. Relative to known shape,
the retained information fraction $1/(a-1)^2$ tends to one at two.

In particular, as $a,a'\to2$ and $s\to0$, (4) and (5) sharpen (7) to
$$
 H^2=
 \frac{a(a-1)^2}{8}\,s^2J_a(s)+\frac{(a'-a)^2}{8a^2}
 +o\!\left(s^2J_a(s)+(a'-a)^2\right).                           \tag{8}
$$
Interpret the first term as zero at $s=0$. For
$(a_n-2)\log n\to c$, $\log(b'_n/b_n)=u/\sqrt{n\log n}$ and
$a'_n-a_n=v/\sqrt n$ with fixed real $u,v$, this gives
$$
 nH^2\longrightarrow
 L=\frac{u^2}8\,\frac{1-e^{-c/2}}{c/2}+\frac{v^2}{32}.           \tag{9}
$$
The fraction is one at zero. For $u\ne0$ this follows by
$\log(1/s)/\log n\to1/2$, and for $u=0$ the shape term alone
suffices. Independence multiplies the affinities, hence the squared
Hellinger distance of the product laws tends to $1-e^{-L}$.
The coefficient in (9) resolves the transition seen in the
[pointwise coverage analysis](2026-12-03-asymp-pivot-report.md#non-uniformity-and-the-two-boundary-regimes).
The [drifting-shape likelihood theorem](2026-12-14-geometry-transition.md)
addresses known and jointly fitted shape. Metric bounds alone do not
establish convergence of likelihood ratios or uniform coverage.
