# Where the conclusions fail

Each example keeps every assumption but one. The notation is that of [the theorems](theorems.md).
All are written arguments. They rule out particular shortcuts. They do not show that a sufficient
condition is necessary for the limit unless this is stated.

| Assumption | Example without it | What breaks |
|---|---|---|
| Supremal envelope (U-S) | [Free narrow interval](#geometry-and-vc-without-an-envelope), [moving bumps](#two-observation-dimensions) | Local expansion, Wilks |
| Lipschitz or energy bound behind the envelope | [High moving spike](#differentiability-alone-does-not-control-the-envelope), [bounded energy](#bounded-energy-does-not-give-differentiability) | (U), then differentiability itself |
| Complexity (E) | [Half bins](#central-control-without-cells), [arbitrarily slow fits](#arbitrarily-slow-maximum-likelihood) | Wilks, then every rate |
| Reachability at every sample size | [Sparse Bernoulli](#a-tangent-line-without-reach), [projected reach](#projected-reach-is-not-enough) | Gaussian limit |
| Tangents supported on truth, small leakage | [Point mass](#support), [quadratic leakage](#leakage-changes-the-covariance) | Score, covariance |
| Capture and recovery | [Escaping curve](#an-exact-fit-escapes-a-regular-chart), [missing branch](#a-missing-branch) | Reported parameter, gain |
| Vanishing total log gap | [Spurious maximum](#a-consistent-strict-local-maximum-can-have-the-wrong-limit) | Limit of the estimator |
| Common density versions | [Changed diagonals](#density-versions) | Supremum, fit |
| Rank, attainment | [Singular coordinate, irrational model](#rank-and-attainment) | Coordinate limit, existence |
| One-sided mass balance $\rho<1$ | [Interval deletions](#a-sharp-threshold-for-spending-normal-energy) | Chord, then the gain |

Global consistency, restricted fits and pilots have their own examples in
[consistency](consistency.md) and [restricted fits](restricted-fits.md).

## Envelopes

### Differentiability alone does not control the envelope

On $(0,1)$ take
$$
p_t(x)=\frac{1+t(2x-1)+b_t(x)}{1+(t_+)^{15}},
\qquad b_t(x)=t^{-1}(1-|x-t|/t^{16})_+\quad (t>0)
$$
and set $b_t=0$ for $t\le0$, with $|t|<1/4$. Its mass is $t^{15}$. For each fixed observation the section is continuous and the bump disappears near zero. The squared Hellinger distance to the affine density is at most their $L^1$ distance $2(t_+)^{15}$. Thus DQM holds at zero, with score $2x-1$. At any fixed nonzero parameter the square-root sections are locally uniformly Lipschitz with a.e. derivatives, giving DQM by domination. Yet at $t=x$ the squared remainder is bounded below by $c/x$ for sufficiently small positive $x$. Its envelope integral is infinite at every positive small radius.

The pairwise Lipschitz assumption must fail by the [definable equivalence](envelopes.md#tame-geometry-supplies-length).

### Bounded energy does not give differentiability

On $(0,1)$ use the positive kernel $w_t(x)=1+t(2x-1)+(1-x/t^2)_+^2$, omitting the last term at zero. Normalize in $L^2$. Each observation has a smooth neighborhood of zero. The bump derivative is $O(1/|t|)$ on an interval of length $t^2$, giving bounded ordinary energy. Its squared norm before differentiation is $t^2/5$. The normalizer is $1+O(t^2)$ by direct integration. Pointwise differentiation forces the proposed derivative $2x-1$, yet the remainder divided by $|t|$ has norm tending to $1/\sqrt5$. DQM fails. This does not challenge the result assuming DQM separately.

### Two observation dimensions

**A two-dimensional observation.** There is a semialgebraic counterexample in observation dimension two and parameter dimension two. Use the uniform probability measure on $(-1,1)^2$. For $\|h\|<1/4$ let $r=\|h\|$, $\phi(z)=(1-\|z\|^2)_+^2$, and set
$$
w_h(x)=1+h^Tx+\phi((x-h)/r^2),\qquad q_h=w_h/\|w_h\|_2.
$$
Omit the bump at zero. These are positive continuous-in-parameter sections for every fixed $x$, including $x=0$. The bump stays inside the square. Its integral and squared integral are constants times $r^4$, and its first moment is its integral times $h$. Thus the squared normalizer is $1+r^2/3+O(r^4)$ and semialgebraic by the same exact integration. The bump has norm $O(r^2)$, so DQM holds at zero with derivative $h^Tx$ and information $4I_2/3$. Away from zero the bump is $C^1$ in parameters with gradient $O(r^{-2})$ supported on area $O(r^4)$, giving DQM there and uniformly bounded information after normalization. But at $h=x$ the bump equals one. For all small $\delta$, the supremal remainder is at least $1/2$ throughout $0<\|x\|\le\delta$, and its squared integral is at least $\pi\delta^2/16$. Thus (U) fails.
**Continuous information still fails to rescue two observation dimensions.** Strengthen the earlier example on the uniform probability square $(-1,1)^2$. Write $r=|h|$, $d=|x-h|$, $L=\log(1/r^2)$ for $0<r<1/4$. Use
$$
b_h(x)=\begin{cases}1&d\le r^4,\\
\log(r^2/d)/L&r^4<d<r^2,\\0&d\ge r^2,
\end{cases}\qquad w_h=1+h^Tx+b_h,\quad b_0=0.
$$
Normalize in $L^2$. These functions are definable in the real exponential field. The normalizer is definable too, since the radial integrals for the first two bump moments reduce to integrals of $s(\log s)^j$ with $j=0,1,2$ and the centered first spatial moment vanishes. Each observation has a smooth neighborhood of zero. The bump norm is $O(r^2)$, proving DQM at zero. Away from zero the pieces match continuously and have locally bounded slopes, so DQM holds by domination. On the annulus the gradient norm is bounded by $1/(Ld)+4/(rL)$. Polar integration gives
$$
\int |\nabla_h b_h|^2d\mu=O(1/L+r^2/L^2)\to0.
$$
The two boundary circles are null at fixed $h$. Thus the normalized square-root derivative converges strongly in $L^2$ at zero and information is continuous there with value $4I_2/3$. Yet at $h=x$ the bump is one. For small $\delta$ the squared envelope integral is at least $\pi\delta^2/16$. The observation dimension obstruction persists even for $L^2$ continuously differentiable models.

Splitting alternate binary digits of a uniform scalar into two independent uniforms and rescaling to the square pulls this example back to one real observation. All integral estimates and parameter continuity survive. This measurable encoding loses definability and shows why an ordered, tame family matters.

**Strictness and VC together do not help.** Use the logarithmic bump just described. The chart is $C^1$ into $L^2$ near zero, hence strictly differentiable, and definability gives a VC-subgraph class.

Its normalized roots are $q_h=(1+h^Tx+b_h)/N_h$ with $N_h=1+O(|h|^2)$ and $P b_h=O(|h|^4)$. The envelope already fails there. For the empirical bound take $r=n^{-1/2}$. With probability tending to $1-\exp(-\pi/4)>0$ at least one uniform observation $X_i$ lies in $0<|X_i|\le r$. Take $h=X_i$. Positivity gives
$$
 \mathbb G_n b_h\ge n^{-1/2}-C\sqrt n\,r^4.
$$
Centering removes the constant normalizer term. Uniformly on the ball the linear correction $(N_h^{-1}-1)h^T\mathbb G_n X$ is $O_P(r^3)$. Thus the empirical chart remainder exceeds $r/2$ on events with probability bounded away from zero. Projection onto the linear tangent changes it by $O_P(r^2)$ at most, by the uniform individual $L^2$ remainder bound and finite dimension. Since Hellinger distances are $O(r)$ this disproves (E) as well. The binary-digit encoding in that example preserves VC by pullback and gives the same failure with a scalar observation. It loses ordered tameness. The [spurious maximum](#a-consistent-strict-local-maximum-can-have-the-wrong-limit) additionally shows that strict differentiability, even with tameness, cannot replace the estimator comparison.

### Geometry and VC without an envelope

On $(0,1)$ let truth be uniform and $f$ equal $+1$ on the left half and $-1$ on the right. Include all densities
$$
 q=1+t f+\mathbf1_I-|I|,\qquad 0<|t|\le1/8,\quad |I|=|t|^6
$$
for intervals $I$ inside the left half. These positive densities have uniformly bounded pairwise crossings. In norm $d_Q=tf+O(t^2)$ uniformly, since the square-root effect of the spike is $O(|t|^3)$. The tangent cone is the full line and (G) holds. Yet the pointwise residual envelope stays bounded below on the left half. At $t=1/\sqrt n$ place the interval around an observed left-half point, possible with probability tending to one. The correction outside the interval costs $O(nt^6)$ and the gain inside is at least $\log 2-o(1)$ over the smooth background. The projected linear and drift terms differ from the background's by $o_P(1)$ uniformly at that scale. Thus (L) fails.

### Cells without central control

Here each small cell is controlled, but the ball at truth is not. Let $Y$ have two independent fair sign coordinates and independently let $U$ be uniform on $(-1,1)^2$. Use their joint law as truth and reference. For $|h|\le1/8$ in two dimensions set
$$
 w_h=(1+h^\top Y)(1+M b_h(U)),\quad
 b_h(u)=(1-|u-h|/|h|^2)_+,\quad b_0=0,\qquad M=e^{10}.
$$
Use $q_h=w_h^2/\|w_h\|_2^2$. Sections are continuous even at zero, where for any fixed $u$ the bump eventually vanishes. The $Y$ marginal identifies $h$ since the positive root of its density is proportional to $1+h^\top Y$. The model is compact with uniformly bounded log ratios and has consistent attained global fits. The bump norm is $O(|h|^2)$ by its area, so $B h=h^\top Y$ and $I=4\,\mathrm{Id}_2$.

The residual $M(1+h^\top Y)b_h$ has cell width at most $C_M t$ in $L^2$ on every ball of radius $t$ centered at $c$. Write $m=|c|$. If $t\ge m^2/4$, all bump supports in the cell lie in a disk centered at $c$ of radius $t+(m+t)^2=O(t)$ and heights are bounded. Otherwise the supports lie in a disk of radius $O(m^2)$ and along the cell the bump slopes in $h$ are $O(m^{-2})$ by the formula and $|h|\asymp m$. Multiplying the maximum increment by the square root of the area gives $O_M(t)$ again. But choosing $h=u$ for $|u|\le r$ makes the central envelope norm at least a constant times $r$.

**This breaks the actual Wilks limit.** With limiting probability at least $(1-e^{-\pi/4})/2$, some $|U_i|\le1/\sqrt n$ and $|\sum_i Y_i|\le2\sqrt n$, by independence, the disk probability and Markov on the squared norm. Choose $h=U_i$. Almost surely $h\ne0$. The bump contributes at least $2\log(1+M)$ to the total log numerator. Its normalization costs $n\log E(1+M b_h)^2=O_M(1/n)$. For the sign part use $\log(1+z)\ge z-z^2$ for $|z|\le1/2$. Its total gain is at least
$$
 2h^\top\sum_iY_i-2\sum_i(h^\top Y_i)^2-n\log(1+|h|^2)\ge-4-4-1.
$$
Thus the doubled maximum exceeds 20 on this event for large $n$, whereas $\Pr(\chi^2_2>20)=e^{-10}$. The construction is on a standard Borel space as in the theorem. A uniform scalar can also generate the signs and both coordinates by splitting its independent binary digits. That encoding sacrifices tame observation geometry.

### Density versions

On $(0,1)$ with Lebesgue measure take $p_h(x)=1+h(2x-1)+\mathbf1_{\{x=h\}}$ near $h=0$. Its laws are smooth and information locally bounded. The extra value changes the supremum on $(0,\delta)$ by order one. Continuity just at the truth for each fixed $x$ is insufficient.

Similarly, on uniform data change the uniform density indexed by $t$ at $x=t$ to a fixed value above one. Each fixed likelihood agrees almost surely with the original. Choosing $t=X_1$ changes the maximum.

## Complexity

### Central control without cells

Let truth be the product of a fair sign $Y$ and independent uniform $U$ on $[0,1]$. Use truth as dominating measure. On a small compact interval around zero define
$$
 q_t(y,u)=1+ty+|t|^{3/2}b_t(u).
$$
Here $|b_t|\le1$ and $\int b_t=0$. For each sufficiently large integer $j$ set $r_j=2^{-j}$ and $n_j=4^j$. On the disjoint intervals $[r_j,3r_j/2]$ enumerate the finite collection of functions taking $+1$ on any half of $2n_j$ equal bins and $-1$ on the rest. Visit each at an interior parameter value, interpolating linearly between successive functions and starting and ending at zero. Set $b_t=0$ elsewhere. Take half-open bins with the endpoint assigned to the last bin.

The densities are positive and normalized. Sections are continuous, including at zero after multiplication by $|t|^{3/2}$. Since $E_{Q_t}Y=t$, the model is identified. Roots have derivative $y/2$ at zero with central remainder $O(r^{3/2})$ even in sup norm. Information is one. The global maximum exists and is consistent by compactness and the uniform law for bounded continuous log sections (finite nets and dominated moduli).

At $n=n_j$ some choice of half the bins covers all observations. The associated $t$ yields
$$
 \ell_n(t)\ge t\sum_i Y_i+n t^{3/2}-C n t^2
 \ge n^{1/4}-O_P(1).
$$
The first inequality uses $\log(1+z)\ge z-C'z^2$ near zero. The signed term is tight uniformly over the chosen interval. Hence the ordinary maximized gain diverges along this subsequence. **Even a uniform pointwise Taylor error at truth plus consistency and attainment fails to give Wilks.** The missing ingredient is control over subcells. This example does not have pairwise norm Lipschitz control, which would supply the scalar traversal bound.

### Arbitrarily slow maximum likelihood

The tangent projection here is exactly the parameter. For **any** prescribed positive sequence $a_n\to0$ we can make every exact MLE satisfy $|\widehat t_n|/a_n\to\infty$ almost surely while $\widehat t_n\to0$ almost surely.

Take independent fair signs $Y,Z_0,Z_{j,k}$ under the truth, which is also our reference measure. Binary digits on the unit interval give a realization. Put $r_j=2^{-j}$ for sufficiently large $j$. Choose strictly increasing integers $N_j\ge r_j^{-3}$ so that $a_n\le r_{j+1}^2$ whenever $n>N_j$. Block $j$ contains $2^{2N_j}$ fresh signs $Z_{j,k}$. On $[r_j,3r_j/2]$ let $b_t$ visit every sign in the block, starting and ending at $Z_0$. Schedule the visits inside $[r_j,r_j+r_j^2]$. Between consecutive signs $U,V$ use $\cos(\alpha)U+\sin(\alpha)V$ with $\alpha$ increasing continuously from zero to $\pi/2$. Outside the blocks use $Z_0$. Thus $Eb_t=0$, $\|b_t\|_2=1$, $|b_t|\le\sqrt2$, and $b_t$ is independent of $Y$.

On a sufficiently small compact interval about zero set
$$
\sqrt{q_t}=\sqrt{1-t^2/4-|t|^3/4}+\tfrac t2Y+\tfrac{|t|^{3/2}}2 b_t .
$$
The root stays uniformly positive and has squared norm one. The doubled chord projects **exactly** to $tY$, proving identification and reachability. We have $H\asymp|t|$, a uniform $O(|t|^{3/2})$ residual, a bounded gap majorant and continuous root sections even at zero. A finite sup-norm net for the compact log-density curve gives the uniform strong law. Strict Jensen and compactness give strong consistency of all maximizers. Continuity gives attainment and a measurable maximizing choice.

For $N_{j-1}<n\le N_j$ the probability that no sign of block $j$ is positive at every observation is at most $\exp(-2^{2N_j-n})\le\exp(-2^n)$. Almost surely, eventually some visited sign fits the whole sample. Also $|\sum_i Y_i|\le n^{2/3}$ eventually by Hoeffding and Borel–Cantelli. Uniformly in the observations,
$$
\log q_t=tY+|t|^{3/2}b_t+O(t^2).
$$
The successful trial gains at least $(1-o(1))n r_j^{3/2}$ since $n\ge r_{j-1}^{-3}$ makes $n^{-1/3}/\sqrt{r_j}\to0$. Every $|t|\le r_j/4$ gains at most $(\sqrt2/8+o(1))n r_j^{3/2}$. Thus every maximizer has $|\widehat t_n|>r_j/4$, proving the claim. Taking $a_n=n^{-1/2}$ breaks root-$n$ tightness itself.

The VC hypothesis fails in every neighborhood. For any fixed number of observations choose a sufficiently large block and one visited sign per binary labeling. Fix $Y=1$ at all observations and prescribe the visited signs according to the labels. Take the deterministic part of the root at $r_j$ as a common threshold. That part varies across the visits by $O(r_j^2)$, smaller than the signed term of order $r_j^{3/2}$. This proves shattering. The example shows the need for some complexity control, without singling out VC as necessary.

## Directions and support

### A tangent line without reach

Restrict Bernoulli probabilities
to $1/2+t$ with $t\in\{0,\pm a_1,\pm a_2,\ldots\}$,
$a_k=2^{-2^k}$ for $k\ge1$. Both tangent directions occur along sequences,
and the observation space is finite. An exact MLE exists by compactness.
For sample proportion $r$, optimality against the truth implies
$2(r-1/2-\hat t)^2\le D(r\Vert 1/2+\hat t)\le D(r\Vert 1/2)$
by Pinsker's inequality for natural logs. The right side is
$O_P(1/n)$ by Taylor expansion at $1/2$. Thus
$\sqrt n\,\hat t=O_P(1)$, in particular the fit is consistent.

Take $n_k=1/(a_k a_{k+1})$. Then $\sqrt{n_k}a_k\to\infty$
while $\sqrt{n_k}a_{k+1}\to0$. Tightness excludes all trials with
$|t|\ge a_k$ with probability tending to one. The remaining scaled
chords converge uniformly to zero by smoothness around $1/2$.
Hence the scaled fit collapses along this subsequence. A tangent line
obtained along selected sequences cannot by itself supply the trial
competitors needed at every large $n$.

**Regular scales give a different limit.** 

Take the fair coin and alternatives with first-cell probabilities $1/2\pm 2^{-j}$, $j\ge2$. The full tangent line occurs along subsequences. Finite support gives (U-H) and VC. The unit tangent coordinate of the scaled chord is $\pm 2\sqrt n\,2^{-j}+O(\sqrt n\,2^{-2j})$. Along $n=4^k$ its nonzero finite limit points are precisely the signed powers of two. The second line of (G) fails. By localization, (L), and comparison with each fixed grid point, the limit is projection of a standard normal onto this closed grid including zero. Ties have probability zero. This is not a Gaussian. A tangent cone defined through subsequences alone would give the wrong answer.

### Projected reach is not enough

Take a fair sign $Y$ at truth and one unobserved atom $*$. Use the true
sign law plus unit mass at $*$ as dominating measure. Let
$q_t=(1-\kappa t^2)(1+tY)$ on the signs and $q_t(*)=\kappa t^2$ on a
small closed interval about zero, with $\kappa>0$. Use $T=\mathrm{span}(Y)$
with zero at the atom. Then $v_t=(t+O(t^2))Y$, $H\asymp|t|$ and
$D_t=O(t^2)$ on $S$. Even $\alpha=0$ works and every projected direction
is reachable. But the atom in the scaled chord has size
$2\sqrt{n\kappa}|t|$. No nonzero pure tangent direction is reachable.
The strictly concave sign likelihood plus $n\log(1-\kappa t^2)$ has
$\sqrt n\hat t=Z_n/(1+2\kappa)+o_P(1)$ in scalar score coordinates.
Twice the gain tends to $\chi^2_1/(1+2\kappa)$. Adding the clean sign
family $1+tY$ restores full reach and the ordinary limit while retaining
order-$r^2$ worst-case leakage. The clean member dominates each
contaminated trial on every true sample.

### Support

At a point mass on a two-point space, adding probability $a/n$ to the absent point costs asymptotic log likelihood $-a$ on true samples. Its scaled doubled chord tends to a vector of length $2\sqrt a$ supported on the absent point. There is no corresponding Gaussian score under truth. This explains the support condition even on finite spaces.

### Leakage changes the covariance

Add an atom $*$ of true probability zero to Gaussian location and take $q_t=(1-\kappa t^2)\varphi(\cdot-t)+
\kappa t^2\delta_*$ for $\kappa>0$ on a small closed interval. The
on-support score is $x$, the Gram information is one and the root
class on support is VC. The log gain is
$$
 nt\bar X-nt^2/2+n\log(1-\kappa t^2).
$$
It is strictly concave with an interior optimum with high probability.
The score equation gives $\sqrt n\hat t\Rightarrow
N(0,(1+2\kappa)^{-2})$ and twice the gain tends to
$\chi^2_1/(1+2\kappa)$. Even perfect on-support regularity misses this
loss. A dense collection of good rays is sufficient, not claimed necessary.

### Every ray works but joint differentiability fails

Take $P=N_2(0,I_2)$ and add a separate atom $*$ of true probability zero.
On a small closed disk use
$$
 q_h=(1-\lambda(h))\varphi_2(\cdot-h)+\lambda(h)\delta_*,
 \qquad
 \lambda(h)=h_1^2\left(1-\frac{|h_2-h_1^2|}{h_1^4}\right)_+
$$
with zero leakage at $h_1=0$. Use Lebesgue measure plus the atom.
Every fixed ray eventually misses the thin curved strip. On $S$ the
extra factor differs from one by $O(\|h\|^2)$, so the score is $x$.
The on-support root-ratio envelope is bounded by a constant times
$(1+\|x\|)e^{c\|x\|}$ for fixed small $c$, which is square integrable.
The log root ratios are affine in $x$, hence VC-subgraph. Exterior
separation follows by bounding the gain above by the Gaussian gain.
All sections are continuous and a maximum exists.

On $(t,t^2)$ the root at the atom equals $|t|$. All directional
derivatives along straight rays there are zero, so no Fréchet derivative
in $L^2(\mu)$ exists. Nevertheless the ordinary MLE equals the unrestricted
sample mean with probability tending to one. Conditional on its first
coordinate $m$, the chance of landing in the strip is at most
$2m^4\sqrt{n/(2\pi)}$, averaging to $O(n^{-3/2})$. Outside the strip
and inside the disk the Gaussian optimum suffers zero penalty. The
usual Gaussian limit and gain follow. A uniform two-sided LAN expansion
would be false along $h=(1/\sqrt n,1/n)$, where the additional total
log penalty tends to $-1$.

## Capture, recovery and the estimator

### An exact fit escapes a regular chart

In bivariate Gaussian location restrict the mean to the injective curve
$f(t)=(t,t^2)/(1+t^4)$, $t\in\mathbb R$, at $t=0$. The image is compact
because the limit at both ends is already attained at zero. Thus an exact
maximum exists. The derivative at zero is $(1,0)$ and local regularity
is standard. Write $Z=\sqrt n\bar X$. On the fixed positive probability
event $|Z_1|<1$, $2<Z_2<3$, the trial $t=n^{1/4}/\sqrt{Z_2}$ has
$\sqrt n f(t)=(o(1),Z_2+o(1))$. Its gain is $Z_2^2/2+o(1)$.
On any fixed compact parameter interval containing zero, competitive
trials must satisfy $\|f(t)\|\le2\|Z\|/\sqrt n$, hence $t=O(n^{-1/2})$
by compactness, identification and local rank. Their gains are at most
$Z_1^2/2+o(1)$ uniformly on the event. Every global maximizer therefore
escapes every fixed bounded interval on these events for large $n$.
The fitted law remains Hellinger consistent. A smooth injective
immersion at truth cannot replace the exterior check.

### A missing branch

At independent fair signs $(Y_1,Y_2)$ fit the union of $1+tY_1$ and $1+tY_2$ for $|t|\le1/2$. The first branch alone is a perfect one-dimensional patch. Both branches satisfy the global strong law. Maximizing over both gives a doubled gain tending to $\max(Z_1^2,Z_2^2)$ for independent standard normals by joint score convergence. The first patch misses arbitrarily close competitors. Hellinger consistency by itself cannot certify the chosen tangent space.

**Duplicate labels.** Two disjoint copies of the same regular Bernoulli interval have identical likelihoods. Choosing the other copy keeps the law limit and destroys convergence to the original label.

**Capture is substantive.** Let $K$ denote the patch.

Suppose $Q_j$ outside its image satisfy $H(P,Q_j)\to0$. For each fixed $n$, $E_P(\sqrt{q_j/p}-1)^2\le H^2(P,Q_j)$, so the product likelihood ratio converges to one in probability as $j\to\infty$. The probability that some outside trial has gain at least $-1$ is therefore one for every $n$. Thus capture implies one-ball coverage. Under Theorem 1 the two are equivalent. Conversely if a compact patch covers one ball and identifies truth, its closed annulus away from zero maps to a compact set missing truth, hence is at positive distance. This gives coverage for every smaller radius.

### Rank and attainment

* **Singular coordinate.** Fit Bernoulli$(1/2+h^3)$ on a small symmetric compact interval. The sample proportion lies in the image with probability tending to one. Thus $n^{1/6}\widehat h$ converges to the real cube root of $N(0,1/4)$. Wilks survives in probability coordinates. Rank is indispensable for the stated inverse-information formula in $h$.
* **Missing maximizers.** Restrict Bernoulli probabilities to the irrationals in $[1/4,3/4]$, with irrational truth in its interior. The empirical proportion clipped to that interval is rational and uniquely optimal on the closure. The original supremum is finite and never attained. All local directions are reachable by irrational approximations. Compactness of a patch or another attainment argument matters for exact fits.

### A consistent strict local maximum can have the wrong limit

Use Lebesgue measure on $(0,1)$, $|t|\le 1/4$, $\psi(z)=(1-z^2)_+^2$, $c=\int\psi=16/15$. Put
$$
b_t(x)=t^4\psi((x-t)/t^6)\quad(t>0),\qquad b_t=0\quad(t\le0),
\qquad
p_t(x)=\frac{1+t(2x-1)+b_t(x)}{1+c(t_+)^{10}}.
$$
The true parameter is zero. These positive semialgebraic densities are normalized since the bump lies strictly inside the interval. For every fixed observation the parameter section is continuously differentiable, including at zero. The model is identifiable on the upper half of the interval by the ratio of the two affine coefficients.

**Regularity.** On a set of length $2t^6$ the bump derivative in $t$ is $O(t^{-2})$, zero elsewhere. Its squared integral is $O(t^2)$. Since $p_t$ tends uniformly to one and is bounded below, $\partial_t\sqrt{p_t}$ converges in $L^2$ to $(2x-1)/2$. Away from zero ordinary bounded domination applies locally. Hence information is continuous with $I(0)=1/3$. Directly the supremal square-root remainder is $O(\delta^2)$ pointwise uniformly in $x$. Thus (U) holds even without invoking the theorem. A global MLE exists by compactness and is consistent by the bounded continuous compact uniform law and strict KL separation. Its limit is $N(0,3)$ on the root-n scale.

**The spurious peak.** Under uniform sampling put $m=X_{(1)}$. On $t=m+m^6u$, $|u|\le1/4$, only the minimum can hit the bump with probability tending to one. Indeed $nm$ is tight and the probability of any pair within $4(K/n)^6$ is $O(K^6n^{-4})$ for fixed $K$. On this event write $A_t(x)=1+t(2x-1)$. The log likelihood equals
$$
B(t)+\log(1+b_t(m)/A_t(m)),\qquad
B(t)=\sum_i\log A_t(X_i)-n\log(1+ct^{10}).
$$
The first two derivatives of $B$ are bounded by $Cn$. Subtract $B(m)$ and divide by $m^4$. The background term tends to zero in $C^2([-1/4,1/4])$ in probability, with norm $O_P(nm^2)$. The other term tends in $C^2$ to $\psi(-u)$, since
$$
b_t(m)/m^4=(1+m^5u)^4\psi(-u/(1+m^5u)^6).
$$
The $C^2$ statement is only on the displayed interval, separated from the joins of the bump. The limit has strictly negative second derivative on this interval and opposite derivative signs at the ends. Thus there is a unique interior strict local maximum there with probability tending to one. Select the smallest maximizer on this random interval when it lies in the parameter domain and has an interior unique maximizer, falling back to a global fit otherwise. These are measurable by continuous compact maximization after rescaling to a fixed interval. Consequently
$$
n\tilde t_n\Rightarrow\operatorname{Exp}(1),\qquad \sqrt n\tilde t_n\to_P0.
$$
This selection is consistent at the specified truth. It can be made consistent at all fixed truths by using it only if the global fit has absolute value below $n^{-1/4}$ and otherwise using the global fit. Even the local peak is then selected with probability tending to one at zero. Its gain over zero is $o_P(1)$ by uniform LAN. Twice its loss relative to the global fit tends to $\chi^2_1$. This last fact distinguishes a local maximum from an $o_P(1)$ near-maximizer of the total log likelihood.

### Wrong comparisons

* **Slack.** In Gaussian location, $\bar X+c/\sqrt n$ loses only $c^2/(2n)$ on the mean scale. Its root-$n$ limit is shifted by $c$.
* **Boundary.** Restrict Gaussian location to $[0,\infty)$ at zero. The scaled MLE is $\max(Z,0)$ although the ambient model is regular.
* **Parent fit.** In bivariate Gaussian location restricting the mean to the first axis loses exactly $Z_2^2/2$ at zero. An unrestricted parent limit cannot be applied to the child fit.

## One-sided conditions

### A family with one moving hole

Take a fair sign $Y$ and independent $U\sim\mathrm{Unif}[0,1]$ as truth
and reference measure. Fit $t\in[-.01,.01]$. The regular comparison
density is $p_t=1+tY$, with $s=Y$, $I=1$. For $t>0$ define
$$
 H_t(u)=(1-2|u-t|/w_t)_+,\qquad
 q_t=(1+tY)\frac{1-d_t H_t(U)}{1-d_t w_t/2}.
$$
Use $q_t=p_t$ for $t\le0$. All widths below are at most $t$,
so the triangle has integral $w_t/2$. All densities are positive and
uniformly bounded above and away from zero. The parameter sections are
continuous even at zero, by eventual disappearance at each fixed $u$.
The sign marginal identifies $t$. Compactness and continuity give an
attained measurable maximum. Compactness, bounded log sections and
dominated convergence of their local oscillations give a uniform LLN
by finite covers. Strict KL separation gives consistency. The classes
are VC-subgraph by definability in the real exponential field (for signs,
split into two pieces). All comparisons use the same versions.

#### A strict gain over a radial envelope

Take $w_t=t^3$ and $d_t=1/2$. The deleted mass is $t^3/4$. The shortcut
applies. Directly, away from the triangle $R_t=O(t^2)$ uniformly and
the downward error is bounded on a set of probability $t^3$. Thus
$W_r=Cr^2$ works in (U+). At $t=u$ the root drop tends to a nonzero
constant as $u\downarrow0$. Any common radial envelope must dominate
$c/u$ near zero, which is not square integrable. Even
$P\sup_{|t|\le r}|R_t|^2\gtrsim r$, far larger than $r^2$.
One can use a countable dense set of parameters and continuity to reach
the same contradiction for separately almost sure radial bounds.

This distinction affects sample expansions. With probability tending to
one some $U_i\in[1/(2\sqrt n),1/\sqrt n]$. At $t=U_i$ the log gain
relative to the regular criterion is at most $\log(1/2)+O(n^{-1/2})$.
Uniform two-sided LAN fails although the ordinary MLE and Wilks limits hold.

#### Reverse the sign and a sample point buys a fixed gain

Replace the minus signs in the triangular factor and its denominator
by plus signs with the same $w_t=t^3$ and $d_t=1/2$. This has ordinary
DQM, pointwise differentiation, VC complexity and the same tiny average
perturbation. Both the root squared error and the absolute first moment
of the bump contribution are $O(t^3)$. At the smallest observed $U_i$,
$t=O_P(1/n)$ and the sign log gain is $o_P(1)$. The log normalizer
cost is $o_P(1)$, while the bump gives at least $\log(3/2)$ with high
probability. Twice the maximized gain therefore cannot approach
$\chi^2_1$, which puts positive mass below $2\log(3/2)$. Candidate-wise
smallness on the positive side is insufficient.

#### An arbitrarily small quadratic filling budget can break normality

Return to downward holes. Fix **any** $0<c\le1/4$ and set
$$
 w_t=t^2\log(1/t),\qquad d_t=2c/\log(1/t) .
$$
Now $d_t w_t/2=ct^2$. Pointwise differentiation holds, the positive
remainder is bounded by $Cr^2$ on $|t|\le r$, and DQM holds since
$d_t^2w_t=o(t^2)$. There is no support leakage. Taking $W_r=Cr^2$
large enough to cover the ordinary smooth part, the cost is at most
$(1+o(1))cr^2$ by expanding $2(1-\sqrt{1-d_t H_t})$ uniformly. Thus
even a small fixed multiple in place of little-oh would admit this example.

Write $Z_n=\sum_iY_i/\sqrt n$ and use $v=\sqrt n t$. Uniformly for
bounded $v$,
$$
 L_n(v/\sqrt n)\le F_n(v)+o(1),\qquad F_n(v)=v Z_n-v^2/2+c(v_+)^2.
$$
Here $F_n$ denotes just the quadratic terms. The upper bound is attained
up to $o(1)$ for $v\le0$ and wherever the triangle contains no data.
The deterministic Taylor error on bounded sets is uniform in the signs.

**Empty intervals.** Put $a=1/2$ and $\delta=c/4$. With probability
tending to one there is an empty trial with
$v\in[a+\delta/2,a+\delta]$. Indeed the corresponding interval of centers
has length $\delta/(2\sqrt n)$. Here $n w_t\le(1/5)\log n$ eventually
since $(a+\delta)^2/2<1/5$. Pack at least $C_c\sqrt n/\log n$ disjoint
intervals of length $\log n/(5n)$ with centers in that range. Each is
empty with probability $n^{-1/5+o(1)}$. The empty indicators have
nonpositive pairwise covariance since $(1-2w)^n\le(1-w)^{2n}$ for
common length $w$. Their count has diverging expectation and variance
at most its expectation. Chebyshev proves the claim.

**Every maximizing choice fails the predicted limit.** If
$Z_n>(1-2c)a+\delta$, the best $F_n$ on $[-a,a]$ is at $a$.
At every such empty trial the improvement over $F_n(a)$ is at least
$3\delta^2/8$, since for $x\in[\delta/2,\delta]$ it is at least
$\delta x-x^2/2$. If $Z_n<-a-\delta$, the best on $[-a,a]$ is at
$-a$ and the negative trial $-a-\delta$ improves it by at least
$\delta^2/2$. Thus, for $Z\sim N(0,1)$,
$$
 \liminf_n\Pr(|\sqrt n\hat t_n|>a)
 \ge \Pr(Z>a-3c/4)+\Pr(Z<-a-c/4)>\Pr(|Z|>a).
$$
The last inequality follows from the strictly decreasing normal density
on the positive half-line. This disproves the parameter limit itself.
It also explains why throwing away a negative residual **after centering**
is unsafe. The maximizing trial avoids the holes while retaining the
normalization bonus.

#### The deleted-mass shortcut can be conservative

For comparison take $w_t=t$ and $d_t=2ct$ with the same $c$. This
also deletes $ct^2$, but the drop is uniformly $O(t)$ and is zero
eventually for each fixed observation. The old radial criterion holds,
and so does (U+) with the actual supremal absolute error. This example
only violates the simple deleted-mass shortcut. It is the expense of
filling the **uncontrolled** part that matters.

### A sharp threshold for spending normal energy

Take a fair sign $Y$, now with independent uniform $U$ on $[0,1]$
and an extra unobserved atom $*$. Use truth plus unit mass at $*$ as
reference. The model includes the clean family $1+tY$ with no atom,
$|t|\le .01$, so full reach holds for $T=\mathrm{span}(Y)$. Add a second
branch indexed by $t$ and a free start point $z$ of an open interval
$J$ of length $w_t$ in $[0,1]$. For $t\ne0$ put
$$
 c=1/8,\quad w_t=t^2\sqrt{\log(1/|t|)},\quad b_t=ct^2/w_t,
 \qquad 0<\lambda\le2,
$$
$$
 q_{t,z}=(1+tY)\frac{1-\lambda ct^2}{1-ct^2}
             (1-b_t\mathbf1_J(U))\quad\text{on }S,
 \qquad q_{t,z}(*)=\lambda ct^2 .
$$
At zero use truth. The deleted fraction integrates to $ct^2$.
Both branches are normalized. The observed roots are VC-subgraph
by the interval form with two sign levels inside and outside.
On true samples the likelihood is upper semicontinuous on the compact
index set $0\le z\le1-w_t$ (take $w_0=0$), because a hit in the open
interval gives a drop. Maxima exist and admit measurable choices by
compact-section selection. All asymptotics below are under the true law.

**Energy accounting.** On the added branch, uniformly in the interval,
$v_Q=(t+O(t^2))Y$ by expansion and integration. On $S$ the projected
residual is $O(t^2)$ off $J$ and $-b_t(1+o(1))+O(t^2)$ on $J$.
Thus $P D_Q^2=O(t^4+b_t^2w_t)=o(t^2)$,
$A_Q=\lambda ct^2+o(t^2)$ and $H\asymp |t|$. The latter equivalence
extends over the fitted interval by the sign marginal and compactness.
A common $W_r=Cr^2$ covers all positive errors with
$e_{Q,r}=ct^2+o(t^2)$ for $r\asymp|t|$, and
$e_{Q,r}\le ct^2+o(r^2)$ uniformly on $B_r$.
The clean branch costs zero. Thus (U+H) holds at $\alpha=1/\lambda$
if that coefficient is allowed. No smaller coefficient works. To see this
take $t$ a small fixed multiple of $r$ and average over starts uniform
on $[0,1-w_t]$. The average of $P(W_r\mathbf1_J)$ is at most
$w_t PW_r/(1-w_t)=o(t^2)$ for every admissible envelope. Some interval
therefore retains the full first-order filling cost.

**Empty intervals.** With probability tending to one there is an empty
open interval of length $\log n/(2n)$. Pack disjoint intervals of that
length. Their expected empty count is asymptotic to $2\sqrt n/\log n$
and the variance is no greater than the mean by nonpositive pairwise
covariances. This one event gives a free placement for every
$|t|\le M/\sqrt n$ simultaneously for each fixed $M$, since then
$w_t=O_M(\sqrt{\log n}/n)$. Write $Z_n=n^{-1/2}\sum_iY_i$ below.

* **$\lambda=2$.** Half of the normal energy suffices. No added trial
  beats its clean counterpart. This family passes the weighted theorem
  and fails the unweighted test.
* **$\lambda=1$.** An added trial with an empty interval ties its clean
  counterpart. At the exact clean maximizer (the clipped sample mean),
  choose an empty placement when possible, otherwise choose the clean fit.
  This is an exact measurable MLE, for example by using the first largest
  data gap. With probability tending to one it selects the added branch.
  Its scaled chord at $*$ has magnitude $2\sqrt c\,|Z_n|+o_P(1)$.
  The clean choice has zero there. The likelihood gains are identical,
  but the full chord conclusion and Hellinger gain identity fail for the
  added choice. Thus allowing $\alpha=1$ already breaks the joint result.
* **$0<\lambda<1$.** The added branch can beat the clean one. Its
  maximized gain over starts on bounded root-$n$ intervals is, with high
  probability, $uZ_n-[1-2(1-\lambda)c]u^2/2+o(1)$ uniformly for
  $t=u/\sqrt n$. This follows by expanding the deterministic multiplier
  and placing an empty interval. The global optimum is tight on this
  scale because $\log(1+tY)\le tY-0.49t^2$ on this domain and the log multiplier
  is at most $0.13t^2$. Thus all maximizing choices are consistent, and
  twice the gain tends to $\chi^2_1/[1-2(1-\lambda)c]$. Any proposed
  allowance above one admits such an example by taking $\lambda$ close
  enough to one.

The threshold concerns this **uniform sufficient condition** and the
joint guarantee for every competitive fit. The condition is not claimed
necessary for each model. The [common-support stress tests](#a-family-with-one-moving-hole)
still rule out replacing the energy allowance by an unrestricted
$O(r^2)$ budget, however small its constant.

In terms of [upper roots](one-sided.md#upper-square-roots) this family has $L_Q=\lambda ct^2$ and excess mass $b_Q=ct^2(1-\lambda ct^2)/(1-ct^2)$, so $b_Q/L_Q\to1/\lambda$. At $\lambda=1$ the upper density is already normalized. Hence $m\le1+o(r^2)$ alone fails with changing support, and the critical case needs its extra test.

### Infinite VC dimension with two upper values

Take a fair sign $Y$ independent of uniform $U$ on $[0,1]$, using their
joint law as the reference and truth. For $|t|\le .01$ let $B$ run
over finite unions of open intervals inside $(0,1)$ with disjoint closures
and total length $|t|^3$. Use $B=\varnothing$ at zero. Fit
$$
 q_{t,B}(Y,U)=\frac{(1+tY)\mathbf1_{U\notin B}}{1-|t|^3}.
$$
The index is a countable union of Borel sets of endpoints. At every
fixed nonzero $t$, any finite list of distinct interior points at sign
$+1$ can be labeled by tiny intervals covering the chosen subset and
padding to the required length away from all points. This shatters
arbitrarily large sets using thresholds halfway to the nonzero root.
In particular every Hellinger ball has infinite VC dimension.

Just forget the holes and use
$$
 u_{t,B}=\sqrt{(1+tY)/(1-|t|^3)},\qquad w=tY,\qquad T=\mathrm{span}(Y).
$$
Indeed $H^2=2-2\sqrt{1-|t|^3}\,P\sqrt{1+tY}=t^2/4+O(|t|^3)$,
and $t$ is identified by the sign marginal. Thus $|t|=O(r)$ on $B_r$.
The upper root error is uniformly $O(r^2)$, and the excess mass is
$|t|^3/(1-|t|^3)=O(r^3)$. The upper functions depend on just a sign.
The $L^2$ error from removing the holes in the root is $O(|t|^{3/2})$,
so $t=v/\sqrt n$ gives full reach in direction $vY$.

For each sample the holes can avoid all data. The actual profile gain
is exactly $\sum_i\log(1+tY_i)-n\log(1-|t|^3)$, continuous on a
compact interval. An avoiding choice can be made measurably, for example
by taking centered open intervals of fraction $|t|^3$ in every positive
gap of the sorted sample including endpoints. Since
$\log(1+tY)\le tY-0.49t^2$ and $-\log(1-|t|^3)\le0.011t^2$
on this domain, comparison to zero gives the required localization.
These fits have the ordinary Gaussian chord and Wilks limits.

**Why the choice of upper functions matters.** Even the earlier
uniform absolute process test for the canonical clipping fails here.
Fix any admissible (U+H) envelope at small radius $r$. Put
$v_{t,B}=\beta_t Y$. Off the holes $D_{t,B}=-t^2/4+O(|t|^3)$
uniformly by expanding the root and using
$\beta_t=2\sqrt{1-|t|^3}\,P[Y\sqrt{1+tY}]=t+O(t^3)$.
On the holes $D_{t,B}=-2-\beta_tY$. Hence $A_{t,B}=O(|t|^3)$.
At $t=r$ the filling budget forces $W_r\ge r^2/8$ on a set of
probability $1-o(1)$, since each failure there costs at least a
constant times $r^2$. Now fix $t=r/4$. A set of holes covering every
sample point and one avoiding them all are both feasible. The two
clipped residuals $\max(D,-W_r)$ differ in the same direction on the
sample, by at least a constant times $r^2$ wherever $W_r\ge r^2/8$.
Their population means differ by only $O(r^3)$ since the difference is
bounded and supported on the union of the two hole sets. For fixed small
$r$ the LLN for the envelope threshold event shows that the supremum
of the absolute centered process grows at least as $c\sqrt n r^2$
with probability tending to one. Thus the new complexity option strictly
extends that particular process test. The [earlier deletion shortcut](one-sided.md#a-shortcut-for-normalized-likelihoods)
also handles this example.

### The coefficient conversion is sharp

For $0<\rho<1$, fix $L=ct^2$ with small fixed $c>0$. Keep the clean
sign family and add a branch with an atom of mass $L$ off the true
support. On $S$ use
$$
 q=(1+tY)\frac{1-L}{1-\rho L}\mathbf1_{U\notin J},
$$
where $J$ is any open interval of length $\rho L$ in $[0,1]$.
The upper root that ignores the deletion has excess mass
$\rho L(1-L)/(1-\rho L)\le\rho L$, and uniform tangent error
$O(t^2)$. Here $H\asymp |t|$,
$D_Q=-2+O(|t|)$ on $J$ and $O(t^2)$ elsewhere, so
$A_Q=(1+\rho)L+o(t^2)$. For $t$ a fixed small multiple of $r$, averaging
over interval starts gives some $J$ with
$P(W_r\mathbf1_J)\le \rho L PW_r/(1-\rho L)=o(t^2)$.
Thus every common envelope incurs filling cost at least
$2\rho L-o(t^2)$ for some trial. The conversion
$\alpha=2\rho/(1+\rho)$ is sharp. This is a statement about the
analytic criteria, independent of the choice of estimator.

## Conditions that are strictly weaker

### The oscillation bound without a Lipschitz constant

For Bernoulli observations take $p_h=1/2+h+u(h)$ near zero, where $u(0)=0$ and
$$
 u(h)=h^2\sqrt{|\sin(\log |h|)|}\quad(h\ne0).
$$
Use normalized roots on the two-point space. Truth is identified locally since $|u(h)|\le h^2$ and the derivative of $p_h$ at zero is one. Yet there are square-root cusps at $h=e^{-k\pi}$, so there is no pairwise Lipschitz constant on any neighborhood of zero.

On $|h|,|k|\le r$ put $m=\max(|h|,|k|)$ and $s=|h-k|$. If $s\ge m/2$, use $2m^2\le 2\sqrt2 r^{3/2}\sqrt s$. Otherwise the log arguments differ by at most $2s/m$. The square-root sine factor changes by at most $\sqrt{2s/m}$ and the squared prefactor by at most $2ms$. Thus $|u(h)-u(k)|\lesssim r^{3/2}\sqrt s$. The smooth Bernoulli root map has Taylor remainder with Lipschitz constant $O(r)$ on probability displacements of order $r$. Consequently (O) holds with $\alpha=1/2$ and $\eta(r)=O(r)$. Both outcomes have positive mass, so the componentwise bound gives the required envelope. Multiple local representatives away from truth cause no problem for the first-order coordinate limit.

### The square modulus with infinite VC dimension

Let $Y$ have positive mass at
zero and equal positive masses at $\pm1$, independently of $U$ uniform
on $[-1,1]$. Use the base probability as reference and, for
$0<|h|\le1/4$, put
$$
 q_h=(1+hY)(1+h^2\sin(U/h)),\qquad q_0=1.
$$
These are normalized and bounded away from zero. The score is $Y$.
All nonzero parameter derivatives are bounded by a constant, so the
roots are Lipschitz through zero and satisfy (SM). The derivatives
usually oscillate as $h\to0$. At $Y=0$, $U_i=2^{-i}$ for $1\le i\le d$,
threshold the root at one. Taking $1/h=2\pi(m+1/4)$ makes the sign of
the sine at $U_i$ positive exactly when bit $i-1$ of the nonnegative
integer $m$ is zero. Choose the low bits freely and add any large
multiple of $2^d$. This shatters every finite size in every neighborhood.

### Exact rays can all fail

With a fair sign $Y=\pm1$ and
one additional atom, put probability $m(h)$ on that atom and
$(1-m(h))(1+hY)/2$ on each sign, near zero. Let $m$ consist of
triangular peaks centered at $\pm t_j$, $t_j=2^{-j}$, $j\ge3$,
of height $t_j^2$ and half-width $t_j^2/4$, zero elsewhere.
The slopes are bounded by four, so on $S$ the positive roots
are Lipschitz. Take $G_r=S$, score $Y$ and $I=1$. Each nonzero ray
hits infinitely many peaks with omitted mass of quadratic order.
Moving $tv$ to the nearest point outside the open peaks costs
$O_v(t^2)$ and gives zero omitted mass. The theorem applies, while
the root on the extra atom has no derivative at zero. On a small
compact interval consistency follows from the uniform LLN on the
two signs and strict expected loss off zero.

If instead $m(h)=c h^2$ with $c>0$, the same on-support checks pass
and there are no such comparison paths. The exact interior solution
obeys $\sqrt n\,\hat h=Z_n/(1+2c)+o_P(1)$ by differentiating the
two-sign log likelihood plus $n\log(1-ch^2)$. The regular limit with
$I=1$ would be wrong. The [shifted Gamma contact example](quantiles.md)
separately shows why upward gains on the omitted set need control.
