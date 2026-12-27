# How much leakage does a continuous edge need?

Paper applications of [(UR)](upper-roots.md) to ordinary likelihood,
including its supremum at closure truths. Use the same measurability,
density and total $o_P(1)$ log gap conventions. A fixed log transformation
or reflection preserves the test by the square-root Jacobian isometry.
Record numbers count the header as 1.

| [Main screen](ur-screen.csv) | Candidate | Result |
|---|---|---|
| 666, 667 | Generalized gamma, held $\mu$, power or Pareto | Sharp $\rho=0$ |
| 500, 703 | Burr and inverse Burr, held scale | Requires $\rho\ge1$ |
| 548 | Exponentiated Weibull, held scale | Requires $\rho\ge1$ |
| 705, 927 | Inverse transformed gamma and transformed gamma, held scale | Requires $\rho>1$ |
| Records marked “inward endpoint” | Free support cuts, including cuts in the closure | Impossible |

The [critical theorem](critical.md#three-main-table-records) recovers 500, 548 and 703 with an extra likelihood check at equality. The table here records the original strict test.

The positive examples with a necessary nonzero allowance are in the [extended inventory](../../law-closure/extra.csv).
Records 14, 17, 38 and 41 cover Feller–Pareto with minimum held and GB2,
both with scale and the opposite shape $p$ held. **Split each at $p=1$.**
For $0<p<1$ the least admissible allowance is strictly between zero and one.
Equality $p=1$ fails. Records 15, 18, 39 and 42 with $p>1$ fail too.
These rows supplement the main table. The all-free GB2 rows 616 and 617
have a movable endpoint and fail.

## A necessary inequality on shrinking sets

Let $h=H(P,Q)\to0$ along any sequence. For every $I\subset S$ depending
on the sequence with $P(I)=O(h^2)$, (UR) implies
$$
 \boxed{P(I)-Q(I)\le \rho L_Q+o(h^2).}
$$
Indeed take the upper root at radius $h$. Domination gives
$\|u-\sqrt q\|_{2,S}^2\le\int_S(u^2-q)=O(h^2)$, so the approximating
tangent has norm $O(h)$. Its restriction to $I$ is $o(h)$ by finite
dimension and absolute continuity of the squared basis measures with
respect to $P$ on $S$. Hence $\|u-\sqrt p\|_{2,I}=o(h)$ and
$\int_I(u^2-p)=o(h^2)$ by Cauchy–Schwarz. Apply domination elsewhere.
In fact the same proof gives $\int_I|u^2-p|=o(h^2)$.

In particular a cut removing probability of order $h^2$ while leaking
$o(h^2)$ is fatal. The witness may be in the Hellinger closure by taking
actual trials within $o(h^2)$ in Hellinger distance, hence also in TV.
For a translated one-sided density with positive finite edge height
and bounded variation, move the edge inward by $\delta$. The lost strip
has mass asymptotic to height times $\delta$, leakage is zero, and
$H^2=O(\delta)$ by the translation bound in $L^1$ (integrate variation
over intervals of length $\delta$). The same orders hold by conditioning
a uniform on a shortened interval.

This covers records 692–700, 767–768, 828–829 and 942–944 directly
or by the half-normal limit. For 499, 525–528, 546–547, 616–617,
664–665, 702, 704, 825, 882–885 and 926 use the translated sharp
faces on the log scale for positive variables and the original scale
for EMG and the half-normal limits. The densities are exponential,
half-normal or conditional Weibull on log coordinates for the PGW case
($k e^{ky+1-e^{ky}}$ on $y>0$). See the [law closure classifications](../../law-closure/README.md).
One inward path excludes every finite tangent choice.

## A sharp calculation for GB2 and Feller–Pareto

Follow the [fixed-scale coordinates](../../law-closure/extra-gb2-scale.md).
Subtract the held minimum before taking logs, then subtract log scale.
For Pareto truth hold shape3 $=p$ and put $t=1/\text{shape2}$,
$b=\text{shape1}=at$. For power truth negate this log coordinate
and swap shape1 and shape3. Truth on $S=(0,\infty)$ is
$f_{a_0}(y)=a_0 e^{-a_0 y}$. The ordinary density on the whole line is
$$
 q(y)=a C_p(b)e^{-ay}(1+e^{-y/t})^{-p-b},\qquad
 C_p(b)=\frac{\Gamma(p+b)}{\Gamma(p)\Gamma(1+b)}.
$$
This follows from the log gamma ratio $t\log(G_p/G'_b)$.
Take $u^2=C_p(b) f_a$ on $S$. Write
$$
 A_p=\int_0^\infty(1+e^z)^{-p}\,dz,\qquad
 D_p=\int_0^\infty[1-(1+e^{-z})^{-p}]\,dz.
$$
On changing variables $y=\pm tz$,
$$
 L=b A_p+O(b^2),\qquad \int_S(u^2-q)=b D_p+O(b^2).
$$
For the first integral the extra factor is $(1+e^{-z})^{-b}$.
For the second the integrand after dividing by $b$ is
$e^{-bz}[1-(1+e^{-z})^{-p-b}]$. Its $b$ derivative is bounded by
$C(1+z)e^{-z}$ near zero in $b$. Both constants are finite and positive.
Mass balance gives
$$
 D_p-A_p=C'_p(0)=\psi(p)-\psi(1).
$$
The digamma is strictly increasing by strict positivity of the variance
of log gamma. Thus $D_p/A_p<1$ exactly for $p<1$.

**Necessity.** Hold $a=a_0$. We have $H^2\asymp b$ by leakage and
the upper bound from $\int_S(u^2-q)=O(b)$ and $C_p(b)=1+O(b)$.
Take $I=(0,Kt)$ for each fixed $K$. Divide the shrinking-set inequality
by $b$ and then let $K\to\infty$. This forces $\rho\ge D_p/A_p$.
In particular Burr ($p=1$) needs the full leakage budget.

**Sufficiency.** As $H\to0$, $L=\Pr(G'_b>G_p)\to0$ forces $b\to0$
by gamma additivity. Then $\|\sqrt q-\sqrt{f_a}\|_2=O(\sqrt b)$,
extending $f_a$ by zero. On $H\le r$ we get $b=O(r^2)$ and
$a-a_0=O(r)$ by the exponential survival at 1. With
$g=\sqrt{f_{a_0}}(1/a_0-y)$, the tangent is spanned by $g$ and
$$
 |2(u-\sqrt{f_{a_0}})-(a-a_0)g|
 \le Cr^2(1+y^2)e^{-a_0y/4}.
$$
This follows by two rate derivatives and $C_p(b)=1+O(b)$.
Log upper densities are affine, hence VC-subgraph. The mass slack at
$\rho=D_p/A_p$ is $O(r^4)$. Sharp exponential trials at rates
$a_0+s/\sqrt n$ give full reach. Ordinary trials with $b=n^{-2}$
approximate these in $o(n^{-1/2})$ Hellinger distance.

For $p<1$ the gamma ratio is strictly decreasing in $b$ by the same
digamma comparison. Thus on every positive sample the ordinary
supremum equals the exponential maximum at $a_n=1/\bar Y$ by sending
$b\downarrow0$. No finite $b$ attains it. The total gap dominates
$$
 n[a/a_n-1-\log(a/a_n)]-n\log C_p(b).
$$
Consequently near fits satisfy $\sqrt n(a-a_n)=o_P(1)$ and
$nb=o_P(1)$, giving consistency. Apply (UR) on the family augmented
by its exponential face. The fitted chord is asymptotically Gaussian
on the line, twice the gain over truth and $4nH^2$ converge jointly
to the same $\chi^2_1$, and the rate has root-$n$ variance $a_0^2$.
The [existing selection theorem](../../law-closure/extra-gb2-scale.md)
already proves sharp selection even at $p=1$. Failure of (UR) there
shows it is sufficient only.

**Example.** For $p=1/2$, substitution $v=e^{-z/2}$ gives
$A_p=2\operatorname{arsinh}(1)$ and digamma duplication gives
$D_p=A_p-2\log2$. Thus the optimal coefficient is
$1-\log(2)/\operatorname{arsinh}(1)\approx0.21356$.
Continuity, $D_p=O(p)$ and $A_p\to\infty$ as $p\downarrow0$,
and equality at one give examples for every optimum in $(0,1)$.

## Why the gamma parameterization matters when holding a coordinate

For [generalized gamma](../../law-closure/gamma.md) with $\mu$ held,
let $Y$ be $\mu-\log X$ at power truth or $\log X-\mu$ at Pareto
truth. On the matching branch $k=Q^{-2}$, $a=1/(\sigma|Q|)$ and
$Y=-(k/a)\log(G_k/k)$. Thus on the whole line
$$
 q(y)=a C(k)e^{-ay}\exp(-k e^{-ay/k}),\qquad
 C(k)=k^k/\Gamma(1+k).
$$
Take $u^2=C(k)f_a$ on $S$. The excess is at most
$C(k)k^2/(1+k)$ by $1-e^{-v}\le v$. Consequently
$$
 L=1-C(k)+O(k^2)\sim k\log(1/k).
$$
Here $\log C(k)=k\log k+\gamma k+O(k^2)$ with Euler constant $\gamma$.
The wrong orientation has positive-side mass $\Pr(G_k>k)$, continuous
in $k$, tending to zero at zero by the expansion and to $1/2$ at
infinity by the gamma CLT. Thus it stays bounded away from one.
The normal branch has half its mass there. On the matching branch
the same argument forces $k\to0$ as $H\to0$. On $H\le r$ we have
$1-C(k)=O(r^2)$ and $k=O(r^2)$. The preceding exponential rate,
envelope, VC and reach arguments apply unchanged with $k=n^{-2}$
for ordinary trials. The excess is $O(r^4)$, so $\rho=0$ works.
At fixed $a_0$, the observed squared root distance is
$O(k^2+(1-C(k))^2)=o(L)$, defeating the old support condition.

**Global comparison.** The reflected density is smaller on $y>0$
by $\sinh(v)>v$ for $v=ay/k>0$. For sufficiently small $k$,
$C(k)<1$ and the exponential bound controls both signs. For
$k\ge\epsilon>0$ set $d=a/\sqrt k$. On $y>0$ the matching density is
$$
 d B(k)\exp[-k(v-1+e^{-v})],\qquad
 v=dy/\sqrt k,\qquad B(k)=\sqrt k C(k)e^{-k}.
$$
Stirling gives $B(\infty)=1/\sqrt{2\pi}$ and the limiting density
is normal with precision $d^2$, including the $Q=0$ branch.
Since $v-1+e^{-v}\asymp\min(v^2,v)$ for $v\ge0$, the log density
is bounded above by $\log d+C-c_\epsilon\min((dy)^2,dy)$.
A positive sample fraction above 1 confines competitive $d$ to a
compact positive interval almost surely eventually. On this interval
and $k\in[\epsilon,\infty]$ log densities of the matching sign are
continuous and dominated by $C(1+y^2)$ using $v-1+e^{-v}\le v^2/2$.
The compact uniform strong law follows by finite covers and dominated
convergence of local oscillations. There is a strict expected gap by
positive leakage and compactness. This excludes both signs there.
For small $k$, the same exponential gap as above with $C(k)$ forces
$a-a_n=o_P(n^{-1/2})$ and $nk\log(1/k)=o_P(1)$ for near fits.
Reflection loses order $n$ or more on $y>1$ by the sinh comparison.
The sharp face attains the supremum eventually almost surely, with
ordinary trials approximating it. This gives the same Gaussian and
gain conclusions as for GB2.

**Two controls.** In transformed gamma with held scale and its inverse,
the log coordinate instead gives $Y=-(k/a)\log G_k$ after orientation.
Replace $C(k)$ by $1/\Gamma(1+k)$ and the cutoff by
$\exp(-e^{-ay/k})$. At fixed $a=a_0$, scaling $y=\pm kz/a$ gives
$$
 L/k\to A=\int_0^\infty e^{-e^z}\,dz,\qquad
 \int_S(u^2-q)/k\to D=\int_0^\infty(1-e^{-e^{-z}})\,dz .
$$
Dominating functions are $C e^{z-e^z}$ and $C e^{-z}$ for small $k$.
Thus $D-A=\gamma>0$ by mass balance. Again $H^2\asymp k$ and
$I=(0,Kk/a)$ forces $\rho\ge D/A>1$ by the same two limits as for GB2.

For [exponentiated Weibull](../../law-closure/beta.md) at held scale
$A$, put $y=\log(A/X)$, $t=1/B$, $C=at$ in that note's notation.
With $s=e^{-y/t}$ the ratio on $S$ to $f_a$ is
$$
 \frac{s}{e^s-1}\left(\frac{1-e^{-s}}{s}\right)^{at}\le1 .
$$
At fixed $a_0$, leakage is $1-(1-e^{-1})^{at}\asymp t$, hence
$L\le H^2\le2L$. The ratio differs from one by at most $C' s$
uniformly for small $t$ by smoothness on $0\le s\le1$. Outside
$(0,Kt)$ on $S$ the missing mass is therefore $O(te^{-K})$.
The shrinking-set test forces $\rho\ge1$.
