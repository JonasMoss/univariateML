# Huber geometry when the informative observations move

14 December 2026 · Written proof · [Programme](../geometry/README.md)

At either limiting law the Huber shape admits a coordinate in which
the model has Euclidean distance up to fixed factors. Yet the normalized
square-root perturbation has **no strong limit** at either law. The
experiment on the resulting half-line has a curved Gaussian signal.
Thus even a two-sided distance comparison with a half-space need not
give the Gaussian projection rule for the estimator.

We use the exact densities in the [global argument](2026-12-14-huber-global.md).
Use location $\mu$ and log scale $s$, with scale $\sigma$ on the normal
side and $\sigma/\epsilon$ on the Laplace side. Take a standard reference
law $P_0$ with density $p_0$ on either side. Write $E$ for its expectation.
For a trial at fixed standard location and scale the root density is
$\sqrt{p_0}\,w/\|w\|_2$, with norms of $w$ in $L^2(P_0)$. Set
$$
 \begin{array}{c|c|c}
 &w(x)&\rho\\ \hline
 \text{normal},\ a=\epsilon\to\infty
 & \exp((|x|-a)_+^2/4)&\sqrt{\phi(a)/a^5}\\
 \text{Laplace},\ h=\epsilon^2\downarrow0
 & \exp(-(h-|x|)_+^2/(4h))&h^{3/2}
 \end{array}
$$
At $\rho=0$ take $w=1$. Here $\phi$ is the standard normal density.

## A pairwise metric statement

For either chart, uniformly for two laws near the reference,
$$
 H(P,P')\asymp |\mu-\mu'|+|s-s'|+|\rho-\rho'|,\qquad
 H^2=1-\int\sqrt{p p'}.                                         \tag{1}
$$
In particular Hellinger balls of radius $r$ in a small closed
half-box have covering numbers of order $(r/\varepsilon)^3$ at
$0<\varepsilon\le r$ sufficiently small. This follows by comparison
with boxes in Euclidean three-space, with a fixed volume fraction
even at the boundary.

**Shape at fixed nuisance.** Let $G=\|w-1\|_2^2$. The asymptotic
equivalents for the derivative with respect to the displayed direct
shape variable are
$$
 \begin{array}{c|ccc}
 &G&G'&\|w'\|_2^2\\ \hline
 a\to\infty&3\phi(a)/a^5&-3\phi(a)/a^4&\phi(a)/a^3\\
 h\downarrow0&h^3/80&3h^2/80&h/30
 \end{array}                                                     \tag{2}
$$
For the first row substitute $u=a(|x|-a)$ on the tail. Its mass
element is $2\phi(a)e^{-u-u^2/(2a^2)}du/a$.
Here $a^2(w-1)\to u^2/4$ and $aw'=-uw/2$. The squared exponential
cancels the extra quadratic decay, so $w-1\le u^2w/(4a^2)$ gives
integrable polynomial multiples of $e^{-u}$ after rescaling.
Integrate the square, twice the cross term and the derivative square.
For the second row set $u=|x|/h\le1$. The mass element is
$he^{-hu}du$, $(w-1)/h\to-(1-u)^2/4$ and
$w'=-(1-u^2)w/4$ at fixed observation. Bounded convergence gives
the constants. These derivatives are valid in $L^2$ at positive
finite shape by local domination, using exponential tails on compact
positive cutoff intervals on the normal side.

Consequently $\|dw/d\rho\|_2$ is bounded and
$d\sqrt G/d\rho$ tends to a strictly positive constant on either side.
The fundamental theorem of calculus and reverse triangle inequality
give $\|w-w_*\|_2\asymp|\rho-\rho_*|$ for any two sufficiently small
radii, including zero. The unnormalized difference is supported on
a set of $P_0$ probability tending to zero (the larger tail or core).
Thus
$$
 |\|w\|_2-\|w_*\|_2|
 =\frac{|\langle w-w_*,w+w_*\rangle|}{\|w\|_2+\|w_*\|_2}
 =o(\|w-w_*\|_2)
$$
by restriction to that set and $w,w_*\to1$ in $L^2$. Normalization
preserves the leading chord length. The resulting unit chord in
$L^2(dx)$ converges weakly to zero by absolute continuity of squared
integrals on the shrinking core or by the vanishing tail of any
fixed test function. Its norm is one, excluding strong convergence.

**Allowing nuisance changes.** The location-scale transformation
$F\mapsto e^{-s/2}F(e^{-s}(\cdot-\mu))$ is strongly continuous and
unitary on $L^2(dx)$, by approximation by continuous compactly
supported functions. Applying it at common nearby parameters preserves
weak convergence of the unit chords. The two nuisance derivatives of
the root are continuous in $L^2$ up to each limiting law. At standard
coordinates they are $-F'$ and $-F/2-xF'$ for the normalized root $F$.
The spatial log density derivative is the negative clipped normal score
$-\operatorname{sign}(x)\min(|x|,a)$ or the negative clipped Laplace
score $-\operatorname{sign}(x)\min(|x|/h,1)$. The derivatives converge
almost everywhere and admit polynomial times exponential envelopes
by the global density bound. The same bounds justify integration along
nuisance segments, including the absolutely continuous Laplace root.
The limiting columns are independent by parity and nonzero norms.

Split an arbitrary chord into a pure shape difference at common nuisance
and a nuisance difference at common shape. The latter equals its limiting
linearization plus little-oh of the nuisance displacement. The shape
unit chord is weakly orthogonal to both fixed columns in the limit.
Pythagoras up to a vanishing relative error proves (1).

## Experiments at the two faces

Use local coordinates $v=\sqrt n(\mu,s)$ and $r=\sqrt n\,\rho\ge0$.
On every compact parameter set the iid experiments converge in Le Cam
distance to a Gaussian shift with independent nuisance and shape blocks.
The nuisance log likelihood is $v^TZ-v^TIv/2$, $Z\sim N(0,I)$ with
$I=\operatorname{diag}(1,2)$ at normality and $I=\mathrm{Id}_2$ at
Laplace truth. For the shape block observe Gaussian white noise with
signal $f_r$, so its log likelihood under the zero signal is
$W(f_r)-\|f_r\|_2^2/2$ with isonormal $W$. Use $f_0=0$. For $r>0$,
$$
 \begin{aligned}
 \text{normal:}\quad &t=-2\log r,\quad
     f_r(x)=2^{-1/2}(x-t)_+^2 e^{-x/2},\quad x\in\mathbb R,\\
 \text{Laplace:}\quad &u=r^{2/3},\quad
     f_r(x)=-(u-x)_+^2/(2u),\quad x>0 .
 \end{aligned}                                                   \tag{3}
$$
Indeed the [normal likelihood expansion](2026-12-14-huber-normal.md#3-local-likelihood-process)
uses $b$ solving $n\phi(b)/b^5=1$. Here
$-\log(n\phi(a)/a^5)=-2\log r$, hence $b(a-b)\to t$ for each
positive $r$. Its joint finite-dimensional limit and the white noise
representation there give the first row, with $\|f_r\|^2=12r^2$.
The [Laplace expansion](2026-12-14-huber-laplace.md#3-process-limit)
uses $n^{1/3}h=u$ and gives the second row, with
$\|f_r\|^2=r^2/20$. At zero use the ordinary nuisance expansion.

For completeness use the [finite experiment coupling](2026-12-14-geometry-transition.md#4-from-likelihood-convergence-to-experiment-convergence)
with the baseline included. The likelihood ratios under baseline
converge jointly on every finite set, all means equal one before and
after taking limits, and the observations are standard Borel (use a
countable orthonormal basis for white noise). Thus the two deficiencies
tend to zero on every finite net. By (1), the product Hellinger distance
is at most a constant times the local coordinate distance. The limiting
signals are norm-continuous, also at zero. Total variation contraction
then extends the convergence to compact sets by taking finer nets.

In particular for two fixed local trials $(v,r),(v',r')$ the limiting
value of $8nH^2$ for their **one-observation** laws is
$$
 (v-v')^TI(v-v')+\|f_r-f_{r'}\|^2.
$$
To see this, use the finite-set coupling. Its likelihood ratios converge
in $L^1$, hence their roots converge in $L^2$ and their product affinities
converge to the Gaussian affinity. Take the $n$th root. This also checks
the constants in (2). Distinct positive radii give nonproportional signals
by their different supports. The signal curve is not a ray, despite the
one-dimensional shape coordinate in (1). Optimal estimation on these
curves and sharp uniform likelihood calibration beyond compact local
sets remain open.
