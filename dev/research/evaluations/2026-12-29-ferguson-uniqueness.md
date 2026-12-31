# Almost-everywhere uniqueness for Ferguson

For [#151](https://github.com/JonasMoss/univariateML/issues/151).
This is a written argument for the exact likelihood on real samples,
separate from the [floating-point search](2026-12-29-teaching.md#what-the-fitter-checks)
and the [eventual result](2026-12-29-geometry-checks.md#eventually-the-sample-maximum-is-the-unique-mle).

**Claim.** At each $n\ge1$ the maximizing parameter is unique for
Lebesgue-almost every sample in $[-1,1]^n$. This includes probability
one under every iid member. It gives no decision on a specified
rounded vector or on repeated data.

## Slopes of a single tent

For $0\le t<1$ use the [Ferguson density](2026-12-29-teaching.md#ferguson).
Set $k=1-t$, $v=k^{-4}$, $A=e^{v-1}$, $w=k/A$,
$D=A/w$ and $P=A+t/2$. The density is the maximum of its background
$t/2$ and $P-D|x-t|$. On each active side write it using the zeros of
the extrapolated lines,
$$
L(t)=t-P/D,\qquad R(t)=t+P/D.
$$
On the left the density is $D(x-L)$ and the derivative of its log in
$x$ is $1/(x-L)$. On the right these are $D(R-x)$ and $-1/(R-x)$.
Off the tent the derivative is zero. At one use the uniform background.

The function $L$ increases strictly. The function $R$ first decreases
strictly and then increases strictly, starting and ending at one.
To verify both facts, put $w_j=k e^{j(1-v)}$ for $j=1,2$. Then
$P/D=w_1+t w_2/2$ and
$$
w_j'=-(1+4jv)e^{j(1-v)},\qquad
w_j''=(4jv/k)(4jv-3)e^{j(1-v)}.
$$
Hence $L'\ge1/2$. For $1\le v\le2$,
$R'\le 3/2-9/e<0$. For $v\ge2$,
$$
R''\ge (4v/k)(4v-3)e^{1-v}-(1+8v)e^{2(1-v)}>0
$$
since $4v(4v-3)>1+8v$ there. Also $R'\to1$.
Write $t_*$ for its unique minimum point.

## Reducing ties to data at the center

Discard the null sets of coincident observations, endpoints and
observations equal to zero. The maximum log likelihood as a function
of the data is locally Lipschitz. Indeed all tents sufficiently near
one miss a small neighborhood of this data vector, and the remaining
densities are uniformly Lipschitz in the observations and bounded
away from zero locally by compactness. At zero the triangular density
is positive on the open support. By Rademacher's theorem we may work
at a differentiability point of this maximum.

Every differentiable minorant touching the maximum there has its
gradient. A maximizing tent cannot have a datum at either end of its
base, since the one-sided slopes of the fixed-parameter log likelihood
in that coordinate jump **upward**. No differentiable majorant can
touch from above at that point.

Suppose $s<t$ both maximize. At each datum different from both
centers the two fixed-parameter data derivatives must agree (vary
just that coordinate). Active left sides cannot match by strict
increase of $L$. Remaining possibilities are two backgrounds, or
two right sides with $R(s)=R(t)$. In both cases the density at the
larger parameter is strictly greater, since $D$ increases strictly.
At a datum equal to $t$, its peak $P(t)$ strictly exceeds every
density at $s$. The uniform endpoint has no center in the open
support. Consequently the smaller maximizer **must** equal some
observation $x_i=s$, in particular $s>0$.

## Both centers observed

Suppose $x_j=t$ also. A matched right side requires $R(x_i)=R(x_j)$,
a null set by the two monotone branches. Otherwise all other points
are backgrounds at both fits. The tie requires
$$
P(s) f_s(t)(s/2)^{n-2}=P(t) f_t(s)(t/2)^{n-2}.
$$
There are four analytic equations on $0<s<t<1$ obtained by choosing
the active line or background for each cross density. None is an
identity. Fix $s$ and let $t\uparrow1$ in the chosen analytic
expressions. The left side stays bounded. On the right the background
choice gives positive divergence and the extrapolated left line
$D(t)(s-L(t))$ gives negative divergence. Their zero sets are null
by the zero-set theorem for nonzero real analytic functions.

## Only the smaller center observed

If no right sides match, all other observations are backgrounds.
The likelihood obtained by following the datum $s$ with the center
is locally
$$
F(s)=P(s)(s/2)^{n-1}.
$$
It is strictly increasing and strictly convex on $(0,1)$ since
$P,P',P''$ are positive. Work with the maximum likelihood itself,
which is differentiable here by exponentiation. Its derivative in
$x_i$ is $F'(s)>0$ by contact with the moving-center choice. Thus
the larger fit must be active on the left at $s$, excluding $t=1$.
Its derivative is $G(t)=D(t)(t/2)^{n-1}$. Equality of the values and
derivatives would give $F(t)=F(s)+(t-s)F'(s)$, contradicting strict
convexity. The extrapolated peak in $F(t)$ is just an algebraic
quantity, so this step needs no assumption about the data between
the centers.

Finally suppose $r\ge1$ right sides match and $b=n-1-r$ observations
give backgrounds. Then $s<t_*<t$, and $t=t(s)$ is the analytic
inverse on the increasing branch evaluated at $R(s)$. It tends to
one as $s\downarrow0$. Cancelling the common positive factors
$R(s)-x_j$ in the likelihood gives
$$
P(s)D(s)^r(s/2)^b=f_{t(s)}(s)D(t(s))^r(t(s)/2)^b .
$$
For either analytic choice of the cross density the right side
diverges in magnitude as $s\downarrow0$ while the left stays
bounded. The background choice uses $r\ge1$ here. Thus this equation
holds only on a null subset of $(0,t_*)$. Since $s=x_i$, Fubini
and the finite number of choices of indices and counts complete
the proof. Existence on every sample follows from compactness and
continuity of the original likelihood.
