# Moving the endpoint in skew-normal and skew-Student fits

[Law inventory](README.md) · [Shape limits](shapes.md#ordinary-scales-and-slant) ·
[Fixed endpoint](held.md) · [Skew-Student theorem](../evaluations/2026-12-13-st-half.md)

The [review](review.csv) has four half-law cases with location free.
One Poisson comparison gives the **same slant decision for a given
true radial law** whether scale or degrees of freedom are known. The
Gaussian part changes with the hold. The earlier skew-Student theorem
already allows the three ST restrictions here. We give their explicit
laws and verify the extension to skew-normal with known scale.

## One experiment

Let $X=\xi_0+\epsilon\omega_0|Z|$ with $\epsilon=\pm1$ and $\omega_0>0$.
Write $f_\nu,F_\nu$ for the standard Student density and CDF, using the
standard normal at infinity. Let $Z$ have density $f_{\nu_0}$.
Fit location $\xi$ and slant $\alpha$ freely. Use exact global maxima
in the closure, with the inclusive density at the half-law endpoint.
A held coordinate always equals its true value. The four cases and
their scalar radial coordinates $q$ are

| Fit | Truth | $q$ | Local constraint on $v=\sqrt n(q-q_0)$ | Information $I$ |
|---|---|---|---|---|
| SN, $\omega$ held | half-normal | absent | absent | absent |
| ST, $\nu$ held | half-Student, any $0<\nu_0<\infty$ | $\log\omega$ | none | $2\nu_0/(\nu_0+3)$ |
| ST, $\omega$ held | half-Student, $1\le\nu_0<\infty$ | $\nu$ | $v\ge0$ only at one | $K(\nu_0)$ |
| ST, $\omega$ held | half-normal | $1/\nu$ | $v\ge0$ | $7/2$ |

Here, with $\psi_1$ the trigamma function,
$$
 K(\nu)=\tfrac14\{\psi_1(\nu/2)-\psi_1((\nu+1)/2)\}
       -\frac{\nu+5}{2\nu(\nu+1)(\nu+3)}.
$$
Thus $K(1)=\pi^2/12-3/8$. The free ST degrees of freedom have the
[fitted floor one](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md)
even at fixed scale. A supplied finite value below one is legal. SN
itself fixes $\nu=\infty$ throughout. The same formulas with no radial
coordinate apply to ST with **both** $\omega,\nu$ held at any finite
positive values, an additional mask outside the original atlas.

Write $Y_i=\epsilon(X_i-\xi_0)$, $c=2f_{\nu_0}(0)/\omega_0$ and
$\kappa=1/\nu$. On the correct side $\epsilon\alpha>0$ define
$$
 d=nc\epsilon(\xi-\xi_0),\qquad
 t=\frac{nc\omega}{\epsilon\alpha\sqrt{1+\kappa}} .
$$
At infinite oriented slant take $t=0$. Let $L_n^*$ denote the optimal
total log likelihood and $L_n^H$ the best value on this hard face.
In both optimize the remaining coordinates under the stated holds.

Draw the arrivals $E_1<E_2<\cdots$ of a unit-rate Poisson process.
Compare $(E_1,0)$ of value $E_1$ with
$$
 (d,t)\longmapsto d+\sum_{i\ge1}\log F_{\nu_0+1}((E_i-d)/t),
 \qquad d\in\mathbb R,\quad t>0.                            \tag{1}
$$
Use the Gaussian CDF at infinity. Denote the almost surely unique
winner by $(D,T)$ and its gain over $E_1$ by $M$. Independently
draw $G\sim N(0,I)$ and take $V=G/I$ without a constraint,
$V=\max(0,G/I)$ at a bound. Omit the Gaussian terms if $q$ is absent.

**Theorem.** With iid sampling the finite-parameter supremum equals
a measurable closed maximum almost surely for all sufficiently large
$n$. Every maximizing choice has the correct sign with probability
tending to one. With arbitrary fallback elsewhere, jointly,
$$
 \begin{aligned}
 (nc Y_{(1)},\hat d,\hat t,L_n^*-L_n^H,
      1_{\{\epsilon\hat\alpha=+\infty\}})
 &\Rightarrow (E_1,D,T,M,1_{\{T=0\}}),\\
 \sqrt n(\hat q-q_0)&\Rightarrow V,\\
 2(L_n^*-L_n(\mathrm{truth}))&\Rightarrow 2(E_1+M)+IV^2 .
 \end{aligned}
$$
At an active bound append $1_{\{\hat q=q_0\}}\Rightarrow1_{\{V=0\}}$.
Both slant outcomes have positive probability. In particular
$n(\hat\xi-\xi_0)\Rightarrow\epsilon D/c$ and
$n/(\epsilon\hat\alpha)\Rightarrow T\sqrt{1+1/\nu_0}/(c\omega_0)$.

For finite $\nu_0$, or SN, the probability of an ordinary maximizer
tends to $\Pr(T>0)$. At $\nu_0=1$ with $\nu$ free, an estimated
$\hat\nu=1$ counts as an ordinary degree value and has limiting
probability $1/2$ independently of slant selection. At the ST half-normal
corner, $\hat\nu/\sqrt n\Rightarrow1/V$ with $1/0=\infty$.
Writing $p=\Pr(T=0)$ for Gaussian smoothing, the half-normal and
half-Student faces each win with probability tending to $p/2$.
Skew-normal and ordinary finite ST each win with probability tending
to $(1-p)/2$. The decisions concern exact mathematical optimization.

## Proof and checks on the restrictions

Set $h=d/(nc)$ and $z_i=(Y_i-h)/\omega$. The unpenalized contribution
is $b_i=\log(2f_\nu(z_i)/\omega)$. At positive width the added term is
$$
 \log F_{\nu+1}\left(\frac{ncY_i-d}
                  {t\sqrt{1+\kappa z_i^2}}\right).             \tag{2}
$$
For SN this formula holds exactly with $\kappa=0$. Hard fits impose
the corresponding half-line and contribute zero extra on it. The
location is free, so occupied contacts are approached by moving it
outward first and then sending slant to infinity. This explains why
the hard value is inclusive even though (2) at an exact zero argument
equals $-\log2$.

For ST use [the global proof](../evaluations/2026-12-13-st-half.md#1-existence-and-global-consistency).
In particular its density envelope is
$C\omega^{-1}(1+|Y-h|/\omega)^{-r}$ with $r=2$ for estimated df
and $r=\min(2,1+\nu_0)>1$ for held df. With scale free the distinct
sample condition $r(n-1)>n$ eventually holds even below one. The
uniform fraction of observations outside each sufficiently short
interval can be chosen greater than $1/r$, excluding scale collapse
in the mean log likelihood. With scale held, only location needs
confinement, by a fixed bounded interval of positive mass. The slant
and reciprocal df ranges compactify. Upper semicontinuity, the log
moment bound at finite df and the population likelihood gap give
consistency of all closed maximizers. The support identifies the
correct orientation and location. The tail exponent and endpoint
density identify the radial law. The compactness and measurable
selection argument applies directly to SN with scale fixed, with a
Gaussian envelope and finite second moment. No free-scale profiling
is used for that case.

For SN with known scale one can check the entire endpoint comparison
directly. Relative to $h=0$ the unpenalized gain is
$$
 H_n(d)=\frac{d\bar Y}{c\omega_0^2}
             -\frac{d^2}{2nc^2\omega_0^2}.
$$
Its derivative tends to one for $d=o(n)$ since $E Y=c\omega_0^2$.
The hard optimum is $d=ncY_{(1)}$. On the coupling
$Y_{(i)}=F_Y^{-1}(E_i/E_{n+1})$ the sample mean converges almost
surely by the summable fourth-moment bound. Scaled depths converge
to the arrivals at fixed ranks and are asymptotic to $i$ along
$i\to\infty$, $i=o(n)$. They are bounded below by a positive
constant times $i$ eventually at all large ranks, by the bounded
density. Consistency gives $|d|+t=o(n)$ and (2) is precisely the
Gaussian penalty of the [smoothing theorem](../evaluations/2026-12-13-smoothing.md#a-common-criterion).
The series tails on compact positive widths are summable by the depth
bound. The [Gaussian penalty checks](../evaluations/2026-12-13-smoothing.md#two-penalties-and-a-probability-bound)
therefore prove (1), including exact hard selection and absence of
asymptotically relevant ties. The hard gain over truth tends to $E_1$.

For ST the [comparison with nuisance coordinates](../evaluations/2026-12-13-st-half.md#3-transferring-the-smoothing-comparison)
applies to (2). At bounded scaled depths the denominator correction
tends to one, giving **$\nu_0+1$** degrees of freedom in (1).
For a held positive df the penalty tail power is $1+\nu_0>1$,
including below one. When $\nu_0=1$ and df is free, the same tail
estimate with up to two logarithmic factors is summable even at the
fitted endpoint. At reciprocal df zero the proof uses the normal
moments and uniform inverse-power tail bounds of arbitrarily high
fixed order in a sufficiently small reciprocal-df neighbourhood.
Consequently on compact positive widths the first two radial derivatives
of the penalty sum are bounded in probability. The comparison also
excludes smooth winners escaping such compacts with arbitrarily high
probability, including collapse of smooth width to zero. On the hard
side the penalty vanishes. Thus holding one radial coordinate preserves
the hard comparison and exact slant decision.

Finally at zero displacement the radial scores are the
[half-Student scores](../evaluations/2026-12-13-ht-fit.md#statistics-and-information).
At finite df, $W=z^2/(\nu+z^2)$ is beta with shapes $1/2,\nu/2$.
The log-scale score is $(\nu+1)W-1$ and the df score is the centred
version of $\{\log(1-W)+(\nu+1)W/\nu\}/2$. Their variances give
the two finite entries in the table by differentiation of the beta
integral. At reciprocal df zero the score is $(z^4-2z^2-1)/4$,
of variance $7/2$. Each information is the direct score variance
because the other coordinate is held.

The [joint expansion](../evaluations/2026-12-13-st-half.md#4-joint-regular-law-and-exact-degree-selection)
then gives the quadratic $Gv-Iv^2/2$ independently of the Poisson
marks. In detail, $h=O_P(1/n)$ changes the total radial score by
$O_P(1)$, as does the smoothing term at winning widths. The scaled
score CLT is independent of bounded-depth counts since the radial
score is bounded near the endpoint and each such cell has probability
$O(1/n)$. The normalized Hessian tends to $-I<0$ on shrinking radial
neighbourhoods. At the lower bound $q_0$ the sign of the radial
derivative there equals the sign of the normalized score up to a
vanishing error probability. The derivative is taken at fixed $d,t$,
varying the free slant as needed. Strict concavity then forces exact
selection on the negative sign. This argument works at both one and
infinite df in their respective coordinates. All maximizing choices
have the same limiting decision, giving the attainment probabilities
and the stated likelihood gains.
