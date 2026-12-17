# Three observations suffice for two global Lomax maxima

**Unconditional written proof with rational checks.** Three is the smallest sample size for two distinct local maxima and also for two distinct global maxima in the positive, uncensored Lomax model with shape and rate free. The sample
$$
 (a_*,1,191/50),\qquad 1/100<a_*<7/500
$$
has exactly two global maxima. Here $a_*$ is the unique value in that interval where the two peak heights agree. Both peaks strictly beat the exponential limit. Every $a$ in the closed interval gives two strict local maxima, including the endpoints. Multiplying by 500 gives integer examples $(5,500,1910)$ and $(7,500,1910)$ with opposite winning peaks. Rescaling divides both rates by 500 and leaves the shape optima unchanged.

The [prior two-support proof](2026-11-25-lomax-uniq-math-report.md#score-and-a-cheap-uniqueness-condition) excludes smaller samples. The exact tie here is over the reals. Under the [two-exponent case of real Schanuel](2026-12-13-lomax-transcendence.md), $a_*$ must be transcendental.

## Count the peaks

Use $a\in[0.010,0.014]$, $y=3.82$ and exact decimals throughout. For rate $r>0$ put
$$
 D=(1+ar)(1+r)(1+yr),\quad A=\tfrac13\log D,\quad
 U=\overline{1/(1+rX)}=N/D,\qquad N=D-rD'/3 .
$$
The conditional shape $1/A$ is unique. The objective $F=r e^{-A}/A$ has endpoint values $F(0)=1/\bar X$, $F(\infty)=0$. Differentiating in $\log r$ gives
$$
 \frac{d\log F}{d\log r}=\frac{U}{A}H,\qquad
 H=A+1-1/U,\qquad
 \frac{dH}{d\log r}=\frac{P}{DN^2},\qquad
 P=(D-N)N^2-rD(ND'-N'D).
$$
We have $H(0)=0$. The coefficients of $P/r^2$ in ascending powers of $r$ have signs
$$
 +,\quad ?,\quad -,\quad -,\quad +,\quad -,\quad -.
$$
The [rational checker](2026-12-13-crossings/lomax_three.py) expands the displayed polynomial and bounds each required signed coefficient from below. In each monomial $c a^j$ use $a=0.010$ for $c>0$ and $a=0.014$ for $c<0$. The unknown sign cannot raise the number of variations above three. Thus $H$ starts positive, and Descartes' rule followed by Rolle's theorem from zero gives at most three positive roots of $H$.

For each $r>0$,
$$
 \partial_a H=\frac{r}{3(1+ar)}\left(1-\frac1{(1+ar)U^2}\right)<0
$$
since $U\le1/(1+ar)$. The checker gives $H(1)<0$ at $a=0.010$ and $H(10)>0$ at $a=0.014$. Both inequalities therefore hold throughout. Finally $H\to-\infty$ since $1/U$ grows linearly and $A$ grows logarithmically. There is exactly one root in each of $(0,1),(1,10),(10,\infty)$. Each is simple, since a multiple root would give an additional positive zero of $P$ beyond the three supplied by Rolle. The first and last roots $r_-,r_+$ are the only local maxima. The first strictly beats $F(0)$ because $F$ initially increases. The unique conditional shape and its continuity lift the local and global conclusions to the full model.

## Compare and enumerate

Use the [finite comparison](2026-12-13-face-crossings.md#a-finite-comparison) with the separator $r=1$. Neither the separator nor either excluded endpoint can win. The following exact inequalities give opposite endpoint winners.

| $a$ | Bracket for the losing peak | Upper bound there | Competing value |
|---|---|---|---|
| $0.010$ | $0.0888<r_-<0.0890$ | $F(r_-)<0.624$ | $F(40)>0.638$ |
| $0.014$ | $18.55<r_+<18.56$ | $F(r_+)<0.616$ | $F(r_-)>F(0)>0.620$ |

For each bracket $(l,u)$ verify $H(l)>0>H(u)$ and use $F(r)\le(u/l)F(l)$ since $A$ increases. Cubing gives $F(r)^3=r^3/(DA^3)$, so only logarithms of positive rationals need enclosures. Run `python3 dev/research/evaluations/2026-12-13-crossings/lomax_three.py` from the repository root with SymPy installed. It reuses the [rational logarithm bounds](2026-11-25-lomax-uniq-math-data/exact_checks.py) from the earlier construction.

The simple roots vary smoothly. At either peak $H=0$ implies $1+1/A=1/(1-U)$. Hence
$$
 \frac{d}{da}\log F(r_\pm(a))=
 -\frac13\left[\overline{\frac{X(1+ar_\pm)}{1+Xr_\pm}}\right]^{-1}.
$$
The average decreases strictly with rate because $X\ge a$ and some $X>a$. Thus the log height of the right peak minus that of the left decreases strictly with $a$. Its unique zero specifies $a_*$. At this value the entire maximizing set in (shape, rate) coordinates is
$$
 \{(1/A(r_-),r_-),\ (1/A(r_+),r_+)\}.
$$
The checker repeats the two strict comparisons at closer rational endpoints and proves
$$
 0.01280221156<a_*<0.01280221157.
$$
Equivalently the tied sample can be written $(x_*,500,1910)$ with $6.401105780<x_*<6.401105785$. The brackets specify the location without asserting equality at any rounded input.

The rates in the displayed set are evaluated at $a_*$ in the original units. The exclusion of other roots is the extra step beyond proving a crossing.
