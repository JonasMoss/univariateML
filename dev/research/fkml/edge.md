# Unique global FKML fit on a contact edge

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114).
For the 16,383 distinct dyadic observations in
[edge_example](shape_cover.py), the maximum over all four free parameters
on the fitted square is unique. The left shape is exactly $a=1$ and
the left support endpoint is exactly the sample minimum. The other
three coefficients have absolute errors below $10^{-12}$ at the
following reported values.

| Location $\mu$ | Scale $\sigma$ | Right shape $b$ |
|---:|---:|---:|
| 0.0014933957560 | 1.0013713244830 | 0.5021935451242 |

This is a computer-assisted proof for the specified finite sample.
Rounding the coefficients independently may move the minimum outside
the support. Preserve $\mu=x_{\min}+\sigma$ in exact arithmetic.

## Global bounds

Use the [endpoint coordinates](interior.md#endpoint-coordinates)
$(l,r,A,B)$ and $C=A+B-l-r$. The [rank and spacing check](shape_cover.md)
uses the feasible witness $(0,1,1,1/2)$ with $\delta=22/2048$.
[Five endpoint refinements](endpoint_cover.py) use distances from
each end of the actual sample. The right constraints reflect both
the probabilities and the data. No sample symmetry is assumed.
The resulting 3,221 shape cells give

$$
942/1024\le a\le1,\qquad 473/1024\le b\le537/1024,
\qquad l<.00073,\quad r<.046.
$$

In particular $1\le A<1.088$, $1.906<B<2.166$ and $C>2.85$.
[Strict sub-half attainment](subsets.md) gives existence. A maximizer
must have positive likelihood, so $r>0$ and either $a=1$ or $l>0$.
At $a=1$ the density strictly decreases across its support because
$b<1$. Shifting the support to the right improves every factor until
$l=0$. Thus only two cases remain, the open square and left contact.

We may impose $r>10^{-5}$ in both cases. Apply the
[small-gap argument](exclusion.md#lower-bounds-on-endpoint-gaps)
in the reflected orientation. Specifically, at the maximum observation,
if $r\le10^{-5}$ then $Y=v^b\le r/B<5.3\cdot10^{-6}$, with $v$ the
survival probability. The right density-denominator weight
$g=v^{b-1}/D$ exceeds $.99$ because $v^{b-1}=Y^{1-B}>1000/3$
and $u^{a-1}<2$. The noncommon right score there exceeds 80,000.
At every other point the negative part of that score is bounded by
$(1-a)(A+B)/C<.1$, including the zero contribution of the left
contact. The common score is $-1/C$, so the average right score
is positive and cannot vanish.

## Controlling an arbitrarily small left gap

[The exclusion program](exclude.cpp) omits **only** the minimum's
$-\log D$ term, retaining all $n=16383$ copies of $\log C$.
Let $s$ be this smooth partial score divided by $n$. All observations
other than the minimum stay strictly inside the support across the
entire search rectangle. Thus the [grouped interval bounds](exclusion.md)
apply to $s$ and its Jacobian, even in boxes touching $l=0$ or $A=1$.

For $a<1$ and $l>0$ let $m$ be the omitted individual score. At the
minimum write $u=F(x_{\min})$, $v=1-u$, $X=u^a$, $Y=v^b$,
$f=u^{a-1}/D$, $g=1-f$, and

$$
T=-(1-a)f^2/X+(1-b)g^2/Y.
$$

Since $l=AX+B(1-Y)$, we have $0<u\le X\le l<.00073$,
$Y>.999$, $f>.49$ and $l\le(A+B)X$. The
[implicit derivative formulas](interior.md#local-curvature) yield

$$
\begin{aligned}
m_l&=-T, & m_r&=0,\\
m_A&=TX(1-a\log u)+fa^2\log u,\\
m_B&=T[1-Y(1-b\log v)]+gb^2\log v .
\end{aligned}
$$

These expressions give four necessary conditions for an interior
maximum, valid uniformly down to arbitrarily small positive gaps.

* $l m_l\le (1-a)(A+B)\le4(A-1)$. If the box gives $s_l\le h<0$,
  stationarity therefore forces $l\le4(A-1)/(-nh)$.
* $s_r=0$.
* $m_A<0$. Indeed $T<.54$, $-\log u>7$, and
  $.54X(1+a|\log u|)<fa^2|\log u|$. Hence $s_A\ge0$.
  When its interval upper bound is $H\ge0$, subtracting $[0,H]$
  from this score gives a necessary interval equation.
* $|m_B|<.001$. Put $w=-b\log v$. Then $w\le .526u$ and
  $0\le1-(1+w)e^{-w}\le w^2/2$. Use
  $|T|\le .081/u+.54$ and $|\log v|\le u/(1-u)$.
  Thus $|s_B|\le .001/n$.

The search imposes the gap bound, then contracts the three other rows
with the indicated interval adjustments. Every interior stationary
point must survive. The entire open-square search is excluded, without
truncating the left gap at a positive numerical threshold.

## Contact and uniqueness

On $A=1,l=0$ the minimum has density $1/(2\sigma)$, so the omitted
$-\log D$ is constant. Only $s_r=s_B=0$ is required. All remaining
boxes on this face lie in the [local certificate](edge.cpp), centered
at $(r,B)=(.011158942144912013,1.9912641444897583)$ with radii
$(.00002,.0001)$.

For this last calculation use reflected positions
$t=(x_{\max}-x_i)/(x_{\max}-x_{\min})$. The survival probability
$w$ solves $Bw^b+w=r+(1+B-r)t$. Its left side has derivative at
least two, so the interval residual at a numerical proposal bounds
the error. The code then applies the [local Hessian calculation](interior.md#local-curvature)
with the opposite shape fixed at one. The two positive principal
minors verify that the negative average Hessian exceeds $I/32$
throughout the box. The center score norm is below $10^{-14}$.
Taylor's bound gives a strict decrease on the sphere of radius
$10^{-12}$, so there is exactly one stationary point in the box.
The global exclusions and attainment force it to be the unique
global maximum. The reported coefficients follow by interval conversion
using $b=1/B$, $\sigma=(x_{\max}-x_{\min})/(1+B-r)$ and
$\mu=x_{\min}+\sigma$.

## Reproduction

Run `bash dev/research/fkml/verify.sh` from the repository root.
The [global arithmetic assumptions](exclusion.md#arithmetic-and-reproduction)
and [local interval assumptions](scalar_certificate.md#arithmetic)
apply. The [complex-step replay](edge_replay.py) independently solves
the two contact scores in scale and shape. This numerical comparison
is separate from the proof.

For the alternate interval and subdivision replay run

```sh
cd dev/research/fkml
c++ -std=c++17 -O3 -ffp-contract=off -DFKML_REPLAY exclude.cpp -o /tmp/fkml-edge-replay
python3 -B -c 'from shape_cover import edge_example; print(*edge_example())' | nice -n 10 /tmp/fkml-edge-replay edge
```

| Replay | Contact nodes | Interior nodes | Boxes inside local certificate |
|---|---:|---:|---:|
| Default | 322 | 1,002 | 1 |
| Alternate | 321 | 989 | 1 |

Both runs exhausted the interior without retaining a box. The shared
symmetric test also passed after switching to separate order statistics
for each orientation.
