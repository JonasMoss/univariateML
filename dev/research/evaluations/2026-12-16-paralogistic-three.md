# Three paralogistic global fits require at least 45 observations

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Let both shape and scale be free on nonconstant positive data. Give the $k$ distinct levels arbitrary positive relative frequencies summing to one. An interior level means any level other than the smallest and largest.

**Theorem.** If each interior level has relative frequency at least $1/44$, there are at most **two global fits**. In particular this holds on every sample of size at most 44. The same conclusion holds for inverse paralogistic by reciprocation. An [exact three-way tie](#an-exact-three-way-tie-at-114-observations) exists at size 114, including on distinct observations. Thus the smallest size is between 45 and 114 inclusive.

The lower bound uses two finite inequality checks. The first bounds the total frequency of observations close to the fitted log scale at an intervening stationary minimum. The second shows that the gaps containing two such minima between global fits cannot be separated by a frequency of $1/44$ or more when both minima have no nearby observations, in the precise sense below.

## A bound on central mass

Use the [profile notation](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile), with $a$ the shape, $u=a/(1+a)$, $\mu=1-u$, $z$ the logit, $h(z)=\log(1+e^z)$, $p=h'$, $q=p(1-p)$, $C=Eq$ and $s=E[pz]/\mu$. At a candidate $F'=0$, $F''\ge0$, take the maximizing $T$ in the curvature formula. Then
$$
 E(p-\mu)=0,\quad E f=0,\quad E g\le0,
$$
where
$$
 f=uh+(p-\mu)z-2\mu,\qquad
 g=q(T-z)^2-2up(T-z)+2\mu .
$$
We claim that
$$
 \Pr\{q>.1\}<1/44
$$
under the empirical frequencies. Suppose the mass is at least $1/44$. Since $q=1/(2+2\cosh z)$, this set lies inside $|z|\le2.064$. By the [shape bound](2026-12-16-paralogistic-shape.md), $u<.138$. We also have $1/440<C\le\mu u^2/2$ and $T\ge s+1/u$, with $s\ge\log(2\mu/u^2)>4.5$. Hence $u>.067$ and $T>11$. The curvature inequality gives
$$
 (T-2.064)^2/440\le E[q(T-z)^2]\le 2\mu u(T-s)-2\mu<.238T,
$$
so $T<110$.

On $.067\le u\le.138$, $11\le T\le110$, the certificate below supplies nonnegative $\alpha,\beta,\gamma$ depending only on $u,T$, such that for every real $z$
$$
 1/44+\alpha f+\beta g+\gamma(p-\mu)>1_{\{|z|\le2.064\}} .
$$
Averaging gives the required contradiction.

### Checking the pointwise inequality

The [coefficient table](2026-12-16-paralogistic/mass.inc) gives 50 rectangles by recursive bisection, with the tree in preorder. The symbols u and t bisect the respective coordinates and a dot is a leaf. Each row consists of four triples in units of $10^{-8}$, in corner order low-low, low-high, high-low, high-high for $(u,T)$. Interpolate each multiplier bilinearly. These numbers were found by linear programming on a mesh. Only the following continuous verification is used.

The [checker](2026-12-16-paralogistic/mass.cpp) expands the inequality on each rectangle in the Bernstein basis of degrees two and three in $u,T$. In detail, the constraint functions before multiplication are affine in $u$ and at most quadratic in $T$. For the two copies of the latter coordinate use endpoints $x,y$ and replace $(T-z)^2$ by $(x-z)(y-z)$ and $2T$ by $x+y$. Index each corner by bits. Sum all products with the same total bit indices separately for each coordinate. Dividing by the number of products would give the normalized Bernstein coefficients. The code leaves the sums unnormalized and adds the corresponding multiple of $1/44$ minus the indicator. Positivity of all twelve coefficients suffices because the basis is nonnegative and sums to one.

For $|z|\le16$ each coefficient is bounded over closed logit intervals with the [outward-rounded arithmetic](2026-12-16-paralogistic-bounds.md#reproducing-the-interval-proofs), using the same exponential enclosure as the independent shape check. The coefficient of $h$ is nonnegative, so the lower bound $\max(z,0)+2e/(2+e)$ with $e=\exp(-|z|)$ suffices. Both sides of each indicator breakpoint are checked.

For $z\le-16$ drop the nonnegative terms in $h$ and $q$, use $p,|zp|<10^{-5}$, and bound the linear contribution in $z$ at $-16$ since its coefficient is nonpositive. This lower bound is checked for each coefficient. For $z\ge16$ use the original expression at fixed $u,T$. Here $f'=(1+u)p-\mu+zq>0$ and
$$
 g'\ge 2up-e^{-z}[(110+z)^2+2(1+u)(110+z)]>0
$$
by the endpoint bound and exponential decay. Hence the check at 16 suffices.

## Gaps between global fits

Under the frequency hypothesis the central mass result implies $q\le.1$ at every level at every candidate, since the two extreme levels always satisfy this by $\min p\le C/u$ and $\min(1-p)\le C/\mu$. The [gap test](2026-12-16-paralogistic-bounds.md#counting-gaps-for-any-number-of-levels) gives at most one candidate per gap. It also implies at most $k$ local maxima under the frequency hypothesis.

Suppose there are three global maxima. Choose one intervening minimum on either side of the middle maximum. The gaps are ordered since the log scale increases through the interval between these two candidates by $a^2\theta'=T\ge 1+\mu+\log\mu>0$ there, where $\theta$ denotes the optimizing log scale. Write $c_1,c$ for their cumulative frequencies on the left. Thus $c-c_1\ge1/44$. At either minimum, with left mass $c'$ and corresponding shape coordinate $u$,
$$
 |u-c'|\le E\min(p,1-p)\le C/.887<.565\mu u^2 .
$$
In particular $1/44<c<.148$.

Let $u_A,u_B$ denote the shape coordinates of the smallest and largest winning shapes. At the first minimum $c_1>.932u$. Hence
$$
 u_A< u\le s_0(c)=\frac{c-1/44}{1-.607(c-1/44)}.
$$
Indeed $u(1-.565u)\le c_1$ and $.565/.932<.607$. For the largest winning shape the [ratio theorem](2026-12-16-paralogistic-width.md) gives $u_B<1.65u_A$, hence $1-u_B>.75$.

### The left group at the larger winner

At the second minimum the left logits satisfy $z<-2.06$. In the curvature formula drop the penalty from the right group. Since $T\ge s+1/u$, we get
$$
 E[1_{\rm left} q]\le\max_{t\ge s+1/u}
 \frac{\mu[2u(t-s)-2]}{(t+2.06)^2}
 =\frac{\mu u^2}{2[1+u(s+2.06)]}.
$$
Since $s>4.5$, the mean of $p$ on these left levels is less than
$$
 \frac{.565\mu u}{.932(1+6.55u)}<.038 ,
$$
where the expression increases up to $.138$. It can only decrease by the time we reach the largest winner, since $az'=z-T$ and $T\ge1+\mu+\log\mu>0$ throughout. This bound on the mean at the larger winner is the key use of nonnegative curvature at the minimum.

## Comparing the extreme heights

At stationarity write $F=2\log a-2+B$ as in the [height identity](2026-12-16-paralogistic-width.md#comparing-heights). We have $B_A<1-1.19u_A$. For the larger winner put
$$
 x=.038,\qquad r=(1-x)c,\quad H=(1-x)(1-c),\quad
 t=u_B-r,\quad m=1-u_B .
$$
Then $0<t<r$ since the left group alone contributes more than $r$ to $u_B$ and $u_B<1.65c/.932<2r$.

Recall $m B_B=E f_m(p)$ for the strictly convex function $f_m(p)=p\log p+(m-p)\log(1-p)$. Apply Jensen separately on the two groups. Increasing the smaller group mean to $x$ while preserving the overall mean $m$ further lowers the sum by convexity. The other group mean is then $1-t/(1-c)$. Thus
$$
 mB_B\ \ge\ cx\log x+(1-c-t)\log(1-t/(1-c))+c(H-t)\log(H/t)
 \ \ge\ -.125c-t+c(H-t)\log(H/t),
$$
using $x\log x>-.125$ and $(1-y)\log(1-y)\ge-y$.

Since $-2\log(u_A/(1-u_A))+1.19u_A$ decreases, the difference $m(F_B-F_A)$ is bounded below by
$$
 m\left[2\log\left(\frac{r+t}{m}\frac{1-s_0(c)}{s_0(c)}\right)-1+1.19s_0(c)\right]
 -.125c-t+c(H-t)\log(H/t).
$$
This is strictly positive. Here is a reproducible rational verification. Take $c\in[l,h]\subset[1/44,.148]$ and $t/r\in[a,b]\subset[0,1]$. Put $R=.962h$, $S=s_0(h)$, $M=1-(1+a)(.962l)$ and $m_0=1-(1+b)R$. A lower bound for the bracket is
$$
 J=2\log\left(\frac R S\frac{(1+a)(1-S)}M\right)-1+1.19 S,
$$
since $c/s_0(c)$ and $2\log(1-s_0(c))+1.19s_0(c)$ decrease. Use $\min(m_0 J,M J)$ for the product and bound the remaining terms below by
$$
 -.125h-bR+l[.962(1-h)-bR]\log\frac{.962(1-h)}{bR}.
$$
The [height check](2026-12-16-paralogistic/height.py) bisects until the sum is positive, using [ten positive series terms](2026-12-16-paralogistic/shape.py) for logarithms of arguments at least one after reduction by powers of two. This contradicts equal heights and proves the theorem.

## An exact three-way tie at 114 observations

There exist log levels $y_1,y_2,0$ with counts **8, 1, 105** giving exactly three global fits. The approximate values are
$$
 y_1\approx-231.790957559984,\qquad y_2\approx-104.093045314651,
$$
with shapes approximately $.071555177697314$, $.083157634158247$, $.090089235733645$. Use $\exp(y_i)$ for the observations. The decimals are for orientation. The exact levels are determined by the equations and enclosure below, and rounding may break the tie.

### Existence and local curvature

The [interval proof](2026-12-16-paralogistic/triple.py) uses eight unknowns $y_1,y_2,a_1,b_1,a_2,b_2,a_3,b_3$ where $b$ is the intercept in $z=ay+b$. For each pair impose the two scores of the mean objective
$$
 L=2\log a+E[z-(1+a)h(z)] .
$$
The last two equations equate the first and second heights to the third. With $r=1-(1+a)p$, the shape and intercept scores are $2/a+E[yr-h]$ and $Er$. Derivatives with respect to a log level of the objective and its two scores are the corresponding frequency times
$$
 ar,\qquad r-ap-(1+a)ayq,\qquad -(1+a)aq .
$$

For this system $G$, numerical Newton iteration proposes a center $x_0$ and approximate inverse $A$. Interval arithmetic then encloses the residual $R=I-A G'(x_0+B)$ for the cube $B=[-10^{-28},10^{-28}]^8$. The checks give $\|R\|_\infty<1/2$ and $-AG(x_0)+RB$ strictly inside $B$. Thus $x\mapsto x-AG(x)$ contracts the closed cube about $x_0$ into itself. The norm bound implies nonsingularity of both $A$ and the true Jacobian. The fixed point solves $G=0$. The code also checks ordering and negative definiteness of all three two-variable Hessians on the box.

### Excluding other maxima

The [monotone bracket](2026-12-16-paralogistic-width.md#a-monotone-bracket-for-all-stationary-shapes) has upper endpoint between $.10$ and $.11$ by two strict tests. Thus every stationary shape is in $(.05,.11)$. The code covers this whole interval with the data coordinates still varying in their certified enclosures.

At a fixed shape bracket the optimizing intercept by opposite score signs. On a shape interval $[l,r]$, $b'=-E_Q y-\mu^2/C\le232$ because the smallest log level exceeds $-232$. Consequently
$$
 b(r)-232(r-l)\le b(a)\le b(l)+232(r-l).
$$
Enclose the profile second derivative by $L_{aa}-L_{ab}^2/L_{bb}$ on this rectangle. Positive curvature excludes local maxima. Negative curvature with strict score signs at the endpoints counts exactly one maximum for a downward crossing and zero otherwise. A score enclosure by the mean value theorem can also exclude the whole interval. Bisect when undecided. The check visits 83 intervals and counts three maxima. There is no gap at an internal endpoint since an endpoint root cannot pass a strict score exclusion and positive second derivative precludes a maximum there. By the profile tails and equality of the three heights these are exactly all global fits.

### All observations can be distinct

Assign a separate small log offset to every observation around its group center. The nonsingular eight-variable Jacobian lets the implicit function theorem adjust both free centers and all three parameter pairs to maintain the eight equations. The three peaks remain nondegenerate. No other global winner can enter for sufficiently small offsets, by compactness outside the three peak neighborhoods and the locally uniform profile tails as in the [general splitting argument](2026-12-16-paralogistic.md#removing-every-repetition). Choose distinct offsets within each group. The groups stay separated. Thus the same upper bound of 114 holds even for samples without repetitions.

## Reproduction

From the [companion directory](2026-12-16-paralogistic/) run the following with Python 3, mpmath and GCC. Keep Python assertions enabled.

```sh
g++ -std=c++17 -O3 -ftrapv mass.cpp -o /tmp/mass && /tmp/mass
python3 height.py
python3 triple.py
```

The first visits 50 rectangles and 175,506 logit intervals. The second proves positivity on 890 rectangles with maximum depth 15.
