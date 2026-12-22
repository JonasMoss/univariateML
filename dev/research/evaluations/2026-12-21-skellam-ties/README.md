# Skellam with both rates free: can an integer sample tie?

**Status: open.** No integer tie was found, and no proof excludes one. The new results are two uniqueness classes
and a set of small integer samples with two local maxima. Theorem A is an analytic proof and Theorem B is a
computer-assisted proof. The witnesses are certified with Arb balls.

* **Theorem A (proved).** If no observation is zero and $\bar x^2\le\min_i x_i^2-\tfrac14$, the profile log likelihood is
  strictly concave in $\log z$. The fit is therefore unique. This includes every mean-zero sample without zeros.
* **Theorem B (computer-assisted).** A mean-zero sample that contains zero and has $\max_i|x_i|\le15$ has exactly one
  stationary point, so its fit is unique. Together with Theorem A, every mean-zero sample in which zero is absent or
  $\max|x_i|\le15$ has a unique fit. The bound 15 is sharp for samples on $\{0,\pm k\}$: the sample with 885 zeros and
  19 observations at each of $\pm16$ has two strict interior local maxima.
* **Witnesses (certified).** The sample with 60 zeros and one observation at each of $\pm20$ ($n=62$) has two
  interior local maxima. The earlier smallest witness for that had $n=2000$. The samples $(0,0,0,5)$ and
  66 zeros with 34 fours each have a Poisson face local maximum and an interior local maximum.
* **Ties (not settled).** The interior stationary point is transcendental (Siegel), but the arguments are
  transcendental, so no proved theorem decides whether two heights are equal. This holds for an interior peak
  against the face as well as for two interior peaks. Schanuel's theorem does not help, as explained in §5.

Notation follows [the profile report](../2026-11-25-skellam-math-report.md) and
[the global-uniqueness report](../2026-11-25-skellam2-math-report.md). Reflect so that $d=|\bar x|\ge0$, let $w_k$ be
the frequency of magnitude $k=|x|$, and set $z=2\sqrt{\mu_1\mu_2}$ and $H=\sqrt{z^2+d^2}$. Write $D=z\,d/dz$ and
$h_k=zI_k'/I_k=k+zI_{k+1}/I_k$. Every joint maximizer lies on the line $\mu_1-\mu_2=\bar x$. Along that line the profile
satisfies
$$
S=D\ell=\sum_k w_kh_k-H,\qquad Dh_k=z^2+k^2-h_k^2,\qquad DH=z^2/H .
$$
So, **everywhere and not only at roots**,
$$
DS=\sum_k w_k\varphi_k,\qquad \varphi_k(z)=z^2+k^2-h_k(z)^2-\frac{z^2}{H}. \tag{1}
$$
The weights may be any positive reals; integer counts are a special case. Attainment, the tail bound $S<0$ for large
$z$, and $S(0+)=\overline{k}-d$ are proved in the cited reports.

## 1. Two barriers

**Lemma 0 (upper barrier).** For integer $k\ge0$ and $z>0$, $h_k(z)<\rho-\tfrac12$ with $\rho=\sqrt{z^2+(k+\frac12)^2}$.

*Proof.* Put $B=\rho-\tfrac12$. Near zero $h_k=k+z^2/(2k+2)+O(z^4)$ and $B=k+z^2/(2k+1)+O(z^4)$, so $h_k<B$. If
$h_k=B$ at a first point, then
$Dh_k-DB=(z^2+k^2-B^2)-z^2/\rho=(k+\frac12)\bigl((k+\frac12)/\rho-1\bigr)<0$, so $h_k$ cannot reach $B$ from below.
$\square$

Consequently $h_k>H\ge z$ forces $z^2+(k+\frac12)^2>(z+\frac12)^2$, that is, $z<k^2+k$.

**Lemma 1 (lower barrier).** Let $k\ge1$ and $k^2-d^2\ge\tfrac14$. Then $\varphi_k(z)<0$ for every $z>0$.

*Proof.* Let $P=h_k^2-z^2-k^2+z^2/H=-\varphi_k$. Near zero, $P=z+O(z^2)$ when $d=0$. When $d>0$,
$P=z^2\bigl(1/d-1/(k+1)\bigr)+O(z^4)$, which is positive because $d<k+1$. Suppose $P$ vanishes, and take its first zero
$z_0$, where $DP\le0$. There $Dh_k=z^2/H$, so
$$
DP=z^2\Bigl[\frac{2h_k}{H}-2+\frac{z^2+2d^2}{H^3}\Bigr],
$$
and $DP\le0$ means $h_k\le H-c$ with $c=(1+y)/2$ and $y=d^2/H^2\in[0,1)$. Here
$h_k=L:=\sqrt{z^2+k^2-z^2/H}>0$. If $H-c\le0$ this is already false. Otherwise
$$
L^2-(H-c)^2=k^2-d^2+2d\sqrt y-\tfrac14(1+y)^2 .
$$
The function $f(y)=2d\sqrt y-\frac14(1+y)^2$ is concave, with $f(0)=-\frac14$ and $f(1)=2d-1$. Both
$k^2-d^2-\frac14\ge0$ and $k^2-d^2+2d-1\ge0$ hold. The second is $(k^2-1)+d(2-d)\ge0$ if $d\le2$, and is at least
$2d-\frac34>0$ otherwise. For $d>0$, $f$ is strictly concave, so $k^2-d^2+f>0$ on $(0,1)$. For $d=0$, $y=0$ and the
value is $k^2-\frac14>0$. Both cases contradict $DP\le0$. $\square$

At the boundary $d^2=k^2-\frac14$ the lemma is tight: $\varphi_k\to0^-$ like $-3/(4z^2)$ (sanity at 40 digits). At $d=1$,
$k=1$, a 40-digit check gives $\varphi_1(15.46)\approx+0.00437$.

## 2. Theorem A

If every observed magnitude satisfies $k\ge1$ and $k^2\ge d^2+\frac14$, then by (1) and Lemma 1 $D^2\ell=DS<0$ on
$(0,\infty)$. So the profile is strictly concave in $\log z$. All magnitudes exceed $d$, so the data are two-sided and
$S(0+)=\overline k-d>0$. Since $S<0$ eventually, $S$ has exactly one zero, and the profile, hence the joint fit, has a
unique maximizer. In terms of the sample, the condition reads $\min|x_i|\ge1$ and $\bar x^2\le\min x_i^2-\frac14$.
$\blacksquare$

## 3. Pair reduction

**Lemma 2.** Fix $d$ and a set $K$ of magnitudes. Suppose that for every $z>0$:

* every $k\in K$ with $g_k:=h_k-H=0$ has $\varphi_k<0$, and
* every pair $j<k$ in $K$ with $g_j<0<g_k$ has $g_k\varphi_j-g_j\varphi_k<0$.

Then every weight vector on $K$ with this $d$ has only strict downcrossings of $S$. It therefore has at most one
stationary point, and its fit is unique.

*Proof.* At a root $z$ with weights $w$, $\sum w_kg_k=0$ and $DS=\sum w_k\varphi_k$. If $DS\ge0$, the linear program
"maximize $\sum w\varphi$ subject to $\sum wg=0$, $\sum w=1$, $w\ge0$" has value at least $0$, attained at a vertex
with at most two nonzero weights. Such a vertex is a single $k$ with $g_k=0$, or a pair with $g_j<0<g_k$ and value
$(g_k\varphi_j-g_j\varphi_k)/(g_k-g_j)$. A function whose zeros are all strict downcrossings has at most one zero. Two
downcrossings would need a zero with $DS\ge0$ between them. $\square$

The condition ignores the constraint $d\le\overline k$, so it is sufficient but not necessary. A failure of the pair
condition with admissible $d$ does give, by continuity, an open set of weights with an upcrossing, hence two local
maxima.

## 4. Theorem B (mean zero)

Take $d=0$. Lemma 0 gives $g_0<0$. For pairs $1\le j<k$, Lemma 1 gives $\varphi_j,\varphi_k<0$, so the pair
expression is negative. For pairs $(0,k)$ put $u=z-h_0>0$ and $v=h_k-z$. The pair expression is
$$
Q=v\varphi_0+u\varphi_k=u\,(k^2-z-v^2)-v\,(z+u^2),
$$
and the Riccati equations give $u'=-\varphi_0/z$ and $v'=\varphi_k/z$, with $\varphi_0=2zu-u^2-z$ and
$\varphi_k=k^2-z-2zv-v^2$.

* For $z\le1$, $\varphi_0\le z^2-z\le0$, and $Q<0$ by Lemma 1.
* For $z\ge k^2+k$, $v<0$ by Lemma 0, so the pair is inactive.
* For $1\le z\le k^2+k$ with $k\le15$, [check.py](check.py) covers the interval with cells. On each cell it
  encloses $Q$ by the Arb value at the rational midpoint plus the half-width times an enclosure of $Q'$. That
  enclosure uses crude cell bounds on $u$ and $v$, which come from the monotonicity of each $h_j$ (since
  $Dh_j=R_j^2-h_j^2>0$). A cell is accepted when $Q<0$ or $v<0$ holds on all of it. All 15 covers close, with 65,495
  cells in total.

By Lemma 2, every mean-zero weight vector on $\{0,\dots,15\}$, and with Lemma 1 every mean-zero weight vector without
zeros, has a single downcrossing. $S(0+)=\overline k>0$ unless all observations are zero, and that constant case is
already known. $\blacksquare$

**Sharpness.** In floating point the pair $(0,k)$ fails at $d=0$ for every $k$ from 16 to 120 that was scanned, and for
no smaller $k$. At $k=15$ the worst normalised $DS$ is $-0.0052$, and at $k=16$ it is $+0.00067$. Arb confirms the sign
pattern of $S$ at three rational points for these samples:

| Sample | $S$ signs at the points | Meaning |
|---|---|---|
| 885 zeros, 19 at each of $\pm16$ | $-,+,-$ at $z=2.43,2.6,2.8$ | two interior maxima; the bound 15 is sharp |
| 60 zeros, one 20, one $-20$ | $-,+,-$ at $z=2,3,5$ | two interior maxima at $n=62$ |
| $(0,0,0,5)$, face inward score $-1/96$ | $-,+,-$ at $z=\frac14,1,4$ | face and interior maxima at $n=4$ (as in TASK-273) |
| 66 zeros, 34 fours, inward score $-31/3125$ | $-,+,-$ at $z=\frac12,\frac54,2$ | face and interior maxima on $\{0,4\}$ |

The floating-point bimodality window for $\{0,\pm16\}$ is narrow: the weight at magnitude 16 must lie in
$s\in(0.0411681,0.0411705)$. A float scan places a real-weight tie between the two peaks at
$s^*\approx0.0411692718$, with peaks at $z\approx2.354$ and $2.705$. For $\{0,\pm20\}$ the window is about
$(0.03205,0.03230)$. An exhaustive float scan of two-sided samples with $|x_i|\le12$ and $n\le5$ found no sample with
two interior maxima.

**Pair map for $d>0$ (floating point only).** Near one-sided data the pair condition fails much earlier. The pair
$(0,k)$ fails for $k\ge4$ when $d\approx1$ to $1.4$, the pair $(1,k)$ for $k\ge7$ near $d\approx2$ to $2.4$, and the pair
$(2,k)$ for $k\ge10$ near $d\approx3$ to $3.5$. These are always cases with $\overline k-d$ small, which is where the
$(0,0,0,5)$-type face competition lives. Every pair inside $\{0,1,2,3\}$ passed for all scanned $d$. This suggests,
but does not prove, that every sample with $|x_i|\le3$ is unimodal. A 2-D Arb cover in $(z,d)$ would be needed, and the
corner $z\to0$, $d\to\overline k$ is degenerate.

## 5. The tie question itself

**Interior stationary points are transcendental (Siegel 1929; already in [TASK-273](../2026-11-25-skellam2-math-report.md#an-arithmetic-obstruction)).**
Each $I_k$ is a $\mathbb Q(z)$-combination of $I_0$ and $I_1$, and the score equation becomes a nonconstant rational
equation in $T=I_1/I_0$ over $\mathbb Q(z,H)$. If $z$ were algebraic, $T$ would be algebraic, contradicting the
algebraic independence of $I_0(z)$ and $I_1(z)$. I re-checked that argument and it is correct. So $z$, $t$, $\mu_1$
and $\mu_2$ are transcendental at every interior stationary point of an integer sample.

**Face against interior.** For one-sided data with $S=\sum x_i$, $d=S/n$, $u=t(t+d)$ and
$F_k(u)=\sum_j u^j/(j!(k+1)_j)=k!\,u^{-k/2}I_k(2\sqrt u)$, the face height is $e^{-S}(S/n)^S/\prod x_i!$. This is
$e^{-S}$ times a rational number. A tie with an interior stationary $t>0$ is the pair of equations
$$
e^{2nt}=\Bigl(1+\frac td\Bigr)^S\prod_i F_{x_i}\bigl(t(t+d)\bigr),\qquad S(t)=0 .
$$
**Two interior points** need $z_1\ne z_2$ with both scores zero and
$e^{n(H_2-H_1)}\bigl(\tfrac{z_2(H_1+d)}{z_1(H_2+d)}\bigr)^{nd}=\prod_k\bigl(I_k(z_2)/I_k(z_1)\bigr)^{n_k}$.

**What the known theorems give.**

* Siegel–Shidlovskii, and Lindemann–Weierstrass as its exponential case, apply only at algebraic arguments. The
  same theorem shows that every argument here is transcendental, so it says nothing about these values.
* Schanuel's theorem (proved December 2026) concerns $\alpha_i$ and $e^{\alpha_i}$. Applied to $\{2nt\}$ or
  $\{1,H\}$, it gives transcendence degree at least 1 or 2 among $t$, $e$ and $e^{2nt}$ (or $e^H$). That is no
  contradiction, because the other side of the equation is a Bessel or ${}_0F_1$ value at a transcendental point, and
  Schanuel says nothing about those.
* A contradiction would need an algebraic-independence statement for $(z,e^{z},I_0(z),I_1(z))$ at a point already
  tied by one algebraic relation, the score. That is a Schanuel-type statement for E-functions at transcendental
  points, which is not a theorem. Counting suggests that a tie is one equation too many, so ties are not expected,
  but that is a heuristic.

**Structural ties.** The model is identifiable, since the mean and variance determine the rates. The only
transformation of integer data that maps the Skellam family to itself is the reflection $x\mapsto-x$, which swaps the
rates. Every fit has $\mu_1-\mu_2=\bar x$, so a swapped pair of fits would need $\bar x=-\bar x$, and then the pair
coincides. There is no parameter left to tune, so the crossing argument used for held-parameter regimes is not
available. I found no polynomial identity or exchange of peaks that forces a tie.

## What stays open

* Whether any integer sample has two global fits. Both (U) and (T) need arithmetic that no proved theorem supplies.
  Near ties at any accuracy exist, as in TASK-273, so floating-point evidence cannot decide the question.
* Uniqueness outside Theorems A and B. The open cases are samples with zeros and some magnitude of at least 16
  at mean zero, samples with $d>0$ that contain magnitudes $k$ with $k^2<d^2+\frac14$ (always so for one-sided data),
  and in particular near-one-sided samples with a large magnitude, where both kinds of bimodality occur at small $n$.
* Whether $|x_i|\le3$ always gives uniqueness. The float map suggests it does; a 2-D cover is needed to prove it.

## Reproduction

```sh
OMP_NUM_THREADS=1 nice -n 10 python3 -I dev/research/evaluations/2026-12-21-skellam-ties/check.py   # needs python-flint
```

The script runs in about 12 s on one core and ends with `all assertions passed`. It contains the Theorem B cover, the
Arb sign certificates of the four witnesses, and spot checks of Lemma 1. Lemma 1 is analytic, so those checks are
sanity checks only. The floating-point maps quoted above used scipy and a backward continued fraction for $h_k$, and are
not part of any claim.
