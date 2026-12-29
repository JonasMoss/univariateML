# Bounding the Tukey lambda likelihood with location and scale held

[Issue #160](https://github.com/JonasMoss/univariateML/issues/160) concerns
the scalar shape certificate in [certificate.hpp](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/certificate.hpp).
Only the shape is free. Its upper endpoint is one, and the incumbent
determines a finite negative cutoff. The original search gave a valid
upper bound by separately favoring the density at each observation.
Around a stationary point, those separate gains can be substantial even
when the total score vanishes. Summing **signed score bounds** before
bounding the gain accounts for that cancellation.

## One inverse bracket controls the interval

Let $z$ be a nonnegative standardized distance. Fix a shape interval
$[l,h]$ with $h\le1$ and $1-hz>0$. Write $u=e^{-t}\le1/2$ for the smaller
tail probability, $v=1-u$, $a=-\log v$, $d=t-a$. The quantile equation,
including its continuous extension at zero shape, is

$$
 z=F(t,\lambda)=\int_a^t e^{-\lambda x}\,dx,\qquad
 D=u^{\lambda-1}+v^{\lambda-1},\qquad F_t=uD.
$$

The standardized density is $1/D$. Let $M$ be the mean on $[a,t]$
with weight $e^{-\lambda x}$. Differentiating at fixed $z>0$ gives

$$
 t'=\frac{zM}{uD}\ge0,\qquad
 uD-(1-\lambda z)=v^{\lambda-1}-1\ge0.
$$

Since $M\le t$, we have $(1-\lambda z)t'\le zt$. Thus
$t(1-\lambda z)$ is nonincreasing. From any bracket $L\le t(l)\le U$
we obtain the following enclosure on the entire interval,

$$
 L\le t(\lambda)\le R=U\left(1+\frac{(h-l)z}{1-hz}\right).
$$

The bound uses the inverse at $l$ already needed for the original
certificate. For $z=0$, $t=\log 2$ throughout and the shape score is
$\log 2$.

## An upper bound on the shape score

Put $w=u^{\lambda-1}/D=1/(1+e^{-(1-\lambda)d})$.
Then $1/(uD)=w e^{\lambda t}$. Differentiating $-\log D$, including
the change of $t$, yields

$$
 S=a+wd-
 (1-\lambda) w^2 (1-e^{-(2-\lambda)d})\,z e^{\lambda t} M.
$$

Indeed, $a' (t)=-u/v$ and $w-(1-w)u/v=w(1-e^{-(2-\lambda)d})$.
For $d_L=d(L)$ and $d_R=d(R)$ use
$w_-=w(L,h)$ and $w_+=w(R,l)$. The direct term $a+wd$ increases
with $t$ at fixed $\lambda$, because its derivative is
$w-(1-w)u/v+d\,\partial_t w\ge0$. It decreases with $\lambda$ at
fixed $t$. Its upper bound is therefore $a(R)+w_+ d_R$.

All factors of the subtracted term are nonnegative. Use $1-h$, $w_-^2$,
$1-e^{-(2-h)d_L}$ and $\exp(\min(lL,lR))$ as lower bounds on the
corresponding factors, keeping $z$ unchanged. For the remaining factor,

$$
 M=a+d\,B(\lambda d),\qquad
 B(b)=\frac1b-\frac1{\exp(b)-1},\qquad B(0)=1/2.
$$

Here $B$ is the mean of the exponential tilt on $[0,1]$ and has derivative
equal to minus its variance. Consequently
$M\ge a(R)+d_L B(\max(hd_L,hd_R))$. The implementation evaluates $B$
for $|b|<0.05$ as $1/2-b/12+b^3/720-b^5/30240$. The next term at the
switch has magnitude below $7\times10^{-16}$.

## Applying the bound

The original certificate decreases each standardized magnitude by its
geometry margin, clipping at zero. This gives a common surrogate sample
whose log likelihood dominates the true one throughout the fitted range.
Indeed $D$ is nondecreasing in $t$ for $\lambda\le1$, and $t$ increases
with distance. Write $\bar\ell$ for the surrogate log likelihood and
$S_i^+$ for each score upper bound above. Integration gives

$$
 \sup_{\lambda\in[l,h]}\ell(\lambda)
 \le \bar\ell(l)+(h-l)\max\left(0,\sum_i S_i^+\right).
$$

The lower inverse endpoints bound $\bar\ell(l)$ from above. If a support
edge lies in or too near the interval, or an optional score bound is
nonfinite, the original bound stands. If an exponential lower bound would
underflow, its nonnegative contribution can be dropped. An inverse failure
still stops the search. As elsewhere in this fitter the proof is conditional
on the computed comparisons. The code pads the bracket, the score by the
magnitudes of its two terms, and the compensated likelihood by its
uncancelled magnitudes using $512\epsilon(1+|x|)$. The padding is a
floating-point safeguard and does not provide directed rounding.

Only an upper bound **strictly below the incumbent lower bound** can prune
a box early. Every other box keeps its original priority and subdivision
rule. Proposals use the original data, support residuals and likelihood
checks. The work limit still counts one evaluation for each proposal or
box, with a separate inverse iteration cap. The new bound needs constant
extra storage. It makes no assumption about the number of modes. As before,
a completed cover controls the log-likelihood gap at
$n\max(\texttt{tol},10^{-7})$ with arithmetic padding. It does not certify
a unique maximizer or give a shape-coordinate error bound.
