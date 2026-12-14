# Student likelihoods on the eight extra slices

[Law inventory](README.md) · [All masks](slices.csv) · [Shape laws](shapes.md)

These are written pointwise results for iid observations. Use exact
global optimization in the density-bearing closure with all holds
at their stated values. The extra slices each hold a positive scale
or SD. The [closure calculations](shapes.md) show that none has any
atomic limit. Thus the ordinary cases and the following table of
additional laws exhaust their weak closures.

| Family | Held | Free | Additional nonconstant truths |
|---|---|---|---|
| [ST](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md) | $\alpha,\omega$ | $\nu,\xi$ | Skew-normal, slant held |
| ST | $\nu,\omega$ | $\alpha,\xi$ | Either half-Student, endpoint free |
| ST | $\omega,\xi$ | $\alpha,\nu$ | Skew-normal, either half-Student or half-normal |
| ST | $\alpha,\nu,\omega$ | $\xi$ | None |
| ST | $\alpha,\omega,\xi$ | $\nu$ | Skew-normal, slant held |
| ST | $\nu,\omega,\xi$ | $\alpha$ | Either half-Student, endpoint held |
| [SSTD](../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md) | $\nu$, SD, skew $\xi$ | mean | None |
| [LST](../../../univariateML-cpp/include/cppunivariate/distributions/lst/README.md) | $\mu,\sigma$ | df | Normal |

Here ST is Azzalini skew-Student, SSTD the two-piece Student
parameterized by mean and SD, and LST ordinary location-scale Student.
ST estimates $\nu\ge1$ even at fixed location or scale. A held ST
df can be any positive number. LST with location held allows every
$\nu>0$ and SSTD holds $\nu>2$. All remaining scales and skew ratios
are positive, and finite ST slants are real. In particular zero slant
and df one need no exclusions.

## Global theorem at finite parameters

The following argument also handles **all** ST holds at finite df and
finite slant, including all-free ST at the active df floor. Use
$\theta=(\xi,\log\omega,\alpha,\nu)$ in ST, $\theta=\nu$ in the
extra LST slice, and $\theta=M$ (reported mean) in the extra SSTD
slice. Drop held coordinates. Let $S$ be the one-observation score
at truth in the resulting chart, $I=E SS^\top$ and
$U_n=I^{-1}n^{-1/2}\sum_i S_i$. At finite truth the maximum is
ordinary and unique with probability tending to one. For any measurable
global choice, defined arbitrarily on exceptional events,
$$
 U_n\Rightarrow N(0,I^{-1}),\qquad
 \sqrt n(\hat\theta-\theta_0)=\Pi_C^I U_n+o_P(1).
$$
Here $\Pi_C^I$ minimizes squared distance in the information metric.
Use the whole free space unless ST estimates $\nu$ and $\nu_0=1$.
Then $C=\{v:v_\nu\ge0\}$ and, jointly,
$$
 \mathbf 1_{\{\hat\nu=1\}}=\mathbf 1_{\{U_{n,\nu}<0\}}+o_P(1).
$$
This gives exact floor selection with limiting probability $1/2$.
Twice the gain in total log likelihood over truth equals
$\|\Pi_C^I U_n\|_I^2+o_P(1)$.

### Confinement, existence and separation

Write $f_\nu,F_\nu$ for the standard Student density and CDF,
using the standard Gaussian at infinity. At finite slant the ST density is
$$
 p(x)=\frac2\omega f_\nu(z)F_{\nu+1}(\alpha g_\nu(z)),\qquad
 z=\frac{x-\xi}{\omega},\qquad
 g_\nu(z)=z\sqrt{\frac{\nu+1}{\nu+z^2}}.                    \tag{1}
$$
LST uses $\alpha=0$, $\xi=\mu$, $\omega=\sigma$.
In ST include the applicable infinite slant and df faces from
[the closure rule](shapes.md#st). Use the inclusive half density at
a moving contact. It is approached by moving the join outward before
sending slant to infinity. At a held location the data almost surely
avoid exact contact. Thus the closure maximum has the same value
as the ordinary supremum. The extended log density is jointly upper
semicontinuous, using $-\infty$ for zero density. This includes
simultaneous df and slant escape by continuity of the Student CDFs
and the bound one on the selection factor at a contact.

For ST the [radial bound](slant-fits.md#proof-and-checks-on-the-restrictions)
holds over the whole competing set,
$$
 p(x)\le C\omega^{-1}(1+|z|)^{-r}
$$
with $r=2$ for estimated df and $r=\min(2,1+\nu)>1$ for held df.
In fact the slant factor is at most two, and for $\nu\ge1$ use
$(1+z^2/\nu)^{(\nu+1)/2}\ge1+z^2/2$ and the bounded normalizer.
The held subunit bound is immediate from its density.
Since the true density is bounded, for some $d>0$ and $\rho>1/r$
eventually almost surely a fraction at least $\rho$ of the sample
is at distance at least $d$ from every proposed location, by uniform
empirical CDF convergence. Then the average log likelihood is at most
$\log(C/\omega)-r\rho\log(1+d/\omega)$, excluding both scale ends.
On compact positive scales use a fixed bounded interval of positive
true probability to exclude unbounded locations. This last argument
also covers the extra SSTD translation since its two fixed physical
widths give the same polynomial bound relative to its join.

For the extra LST slice only $\nu\downarrow0$ needs exclusion.
The uniform bound $f_\nu(z)\le f_\nu(0)\sim\sqrt\nu/2$ suffices
at fixed scale. In all models the true log density has finite
absolute expectation by the polynomial tails at finite df, the
strictly positive CDF factor bounded away from zero for fixed
finite $\nu,\alpha$, and the finite log moment. The strong law thus
confines every trial within $o(n)$ total log likelihood of truth
or better to a deterministic compact set eventually almost surely.

The closed maximum exists there. Measurable selection follows by
compact exhaustion and Borel compact-section selection as in the
[global ST argument](../evaluations/2026-12-14-st-global.md#global-comparison).
On the compact set log density is bounded above. Apply upper
Portmanteau to the empirical law times a point mass at a converging
sequence of competitive parameters. Its limiting expected log
density is at least the true one, forcing equality of laws by
relative entropy. For finite ST truth half laws have wrong support
and skew-normal has wrong tails. Finite df and slant are recovered
from the two tail powers and the ratio of the leading coefficients
as in [ordinary scales and slant](shapes.md#ordinary-scales-and-slant).
Location and scale then follow by quantiles. The same argument
works for LST and SSTD translation is identifiable. This proves
strong consistency of all selections and eventual exclusion of the
nonordinary faces.

### Scores and local maximization

For ST differentiate (1) in the free coordinates. Write $L(z)$ for
$\log f_\nu(z)+\log F_{\nu+1}(\alpha g_\nu(z))$. In order the
four scores before restriction are
$$
 -L'(z)/\omega,\qquad -1-zL'(z),\qquad
 g_\nu(z)\frac{f_{\nu+1}(\alpha g_\nu(z))}
                 {F_{\nu+1}(\alpha g_\nu(z))},\qquad
 \partial_\nu L(z).
$$
At any finite positive df the last score is $-\log|z|+O(1)$ in
both tails. The first tends to zero, with leading term
$(\nu+1)/(\omega z)$, and the second tends to $\nu$. The slant
score has strictly opposite nonzero limits because
$g_\nu(z)\to\pm\sqrt{\nu+1}$. These statements use
$g_\nu'(z)=O(|z|^{-3})$ and bounded df derivatives of the CDF term.
Any vanishing linear combination thus first eliminates the df score,
then the slant and scale scores, then location. This proves full
rank even at $\alpha=0$. It also gives positive information in
the extra LST slice, using only the last score at $\alpha=0$.

On a small compact neighborhood of any such truth extend through
$\nu=1$ if necessary, keeping df strictly positive. The direct log
derivatives through order three are bounded by
$C(1+\log(1+|x|))$ there. Indeed all derivatives of the argument
in the CDF are bounded since $g_\nu$ is smooth also in $1/z$ on
each tail. The CDF is bounded away from zero and its df derivatives
come from integrating density derivatives, bounded uniformly by
$C(1+|x|)^{-1-\eta}(1+\log^3(1+|x|))$ for some $\eta>0$ by the
Student formula. In the symmetric log kernel only the undifferentiated
logarithmic factor after a df derivative needs logarithmic growth.
Thus differentiation of the mass twice is valid, giving centered
scores and expected Hessian $-I$. The score CLT and a uniformly
negative definite mean sample Hessian near truth follow by the LLN
at truth and the integrable derivative envelope.

For SSTD take $w,W,A$ from the [moment chart](shapes.md#a-common-moment-chart).
The fixed left and right widths are $a=wW$ and $b=(1-w)W$ and
the join is $c=M-WA$. On side $s=a$ or $b$ set $z=(x-c)/s$.
The density is $2 f_\nu(z)/W$, so
$$
 S(x)=\frac{(\nu+1)z}{s(\nu+z^2)},\qquad
 I=\frac{\nu+1}{(\nu+3)ab}.
$$
Indeed the ordinary location score variance at unit width is
$(\nu+1)/(\nu+3)$ by $z^2/(\nu+z^2)\sim
\mathrm{Beta}(1/2,\nu/2)$ under either signed half.
Weight the inverse squared widths by $a/W,b/W$ respectively.
The log derivative is continuous and zero at the join. The second
and third derivatives on each open side are bounded, with possible
jumps. Integrating by parts on both sides gives the same score
identities since the density and its first derivative match. Within
distance $r$ of the true mean, the change in the mean sample Hessian
where defined is bounded by $Cr$ plus $C$ times the empirical
fraction within $r$ of the true join. This is uniformly small for
small $r$ by the LLN, and tends to zero on shrinking intervals.
The slope is continuous across the finitely many cuts, so the Hessian
bounds imply strict concavity there and Taylor estimates by integration.

Finally the global maximizers lie in these local neighborhoods.
Strict concavity gives uniqueness and comparison to truth gives the
root-$n$ bound from a linear score term of order $O_P(\sqrt n)$
times distance and a negative quadratic term of order $n$ times
squared distance. In bounded root-$n$ coordinates $h$ the log gain
has uniform expansion $h^\top I U_n-h^\top I h/2+o_P(1)$, also
through first derivatives. Quadratic separation gives the claimed
projection. At the active floor apply the same argument fixing df
at one. There the scaled inward derivative at the restricted optimum
is $U_{n,\nu}/(I^{-1})_{\nu\nu}+o_P(1)$ by solving the nuisance
score equations. Strict concavity and absence of a Gaussian tie
give the exact selection statement.

## Nonordinary truths

These are the applicable earlier theorems with the coordinates
specialized to the table.

* **Normal in LST.** With $t=1/\nu$ and $G\sim N(0,7/2)$,
  $\sqrt n\hat t\Rightarrow G_+/(7/2)$ jointly with the exact
  normal indicator tending to $\mathbf1_{\{G<0\}}$. The
  [fixed-scale proof](held.md#student-at-normal-truth) includes the
  location hold and allows all positive df.
* **Skew-normal in ST.** Hold $\omega$ and at least one of
  $\alpha,\xi$. Use $\theta=(\xi,\omega,\alpha,t)$, $t=1/\nu$,
  dropping holds. The [regular projection theorem](st-normal.md#regular-cases)
  gives the same root-$n$ projection as above with $v_t\ge0$ and
  the exact face indicator from the negative unconstrained $t$
  component. The covariance is the inverse information from the
  displayed score there. At zero slant the dependent pair is
  location and slant, of which at most one is free. In all three
  masks the ordinary and infinite-df fits each win asymptotically
  half the time.
* **Either half law in ST with location held.** For orientation
  $\epsilon=\pm1$ all observations satisfy $\epsilon(X_i-\xi)>0$
  almost surely. At every radial trial, the factor in (1) strictly
  increases in $\epsilon\alpha$. Hence every closed fit has
  $\epsilon\hat\alpha=+\infty$ exactly. When $\nu$ is held nothing
  remains to fit. For free df at finite truth use
  $\sqrt n(\hat\nu-\nu_0)\Rightarrow G/J$ with
  $G\sim N(0,J)$, $J=K(\nu_0)$ from the
  [radial information formula](slant-fits.md#one-experiment).
  At $\nu_0=1$ replace $G$ by $G_+$, with exact floor indicator
  tending jointly to $\mathbf1_{\{G<0\}}$. At half-normal truth
  use the preceding LST reciprocal-df law, since the remaining
  density is twice a symmetric density on the observed half.
  See the [fixed endpoint proof](held.md#one-sided-selection-with-the-endpoint-held).
* **Half-Student in ST with location free and both radial coordinates
  held.** Use the [moving endpoint theorem](slant-fits.md#one-experiment)
  with its empty radial block. Put $c=2f_\nu(0)/\omega$ and draw
  ordered arrivals $E_i$ of a unit Poisson process. Compare $(E_1,0)$
  with value $E_1$ against
  $d+\sum_i\log F_{\nu+1}((E_i-d)/t)$ at $t>0,d\in\mathbb R$.
  For the almost surely unique winner $(D,T)$,
  $$
   \left(nc\epsilon(\hat\xi-\xi_0),\
    \frac{nc\omega}{\epsilon\hat\alpha\sqrt{1+1/\nu}},\
    \mathbf1_{\{\epsilon\hat\alpha=+\infty\}}\right)
    \Rightarrow (D,T,\mathbf1_{\{T=0\}}).
  $$
  Use arbitrary fallback at a wrong slant sign, whose probability
  vanishes. Both outcomes have positive limiting probability even
  for held df below one. The [proof of the transfer](slant-fits.md#proof-and-checks-on-the-restrictions)
  uses summability of the penalty with tail exponent $\nu+1>1$.

On selection of infinite df or infinite slant the ordinary fit can
only approach the supremum, with the asymptotically decisive comparisons
understood up to events of vanishing probability. These conclusions
make no claim about a numerical fitter.
