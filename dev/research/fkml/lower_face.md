# Certifying a shape of −1

[Issue #114](https://github.com/JonasMoss/univariateML/issues/114) ·
[Research fitter](certified.md) · [Stress design](shape_stress.md)

All five stress samples whose candidates had $a=-1$ have unique global
maxima over the full shape square $[-1,1]^2$, with location and scale
free. The last column gives an independent numerical check of the
derivative into the square at the fitted point.

| Seed | n | Checks | Depth | b | Log likelihood | Inward score |
|---:|---:|---:|---:|---:|---:|---:|
| 81028 | 80 | 24503 | 12 | 0.069693 | −211.115299 | −1.72769 |
| 81048 | 30 | 33953 | 12 | −0.102174 | −63.768847 | −1.67243 |
| 81058 | 80 | 15910 | 12 | 0.230162 | −208.950285 | −0.56983 |
| 81068 | 12 | 39478 | 17 | 1 | −23.036572 | −1.88454 |
| 81118 | 80 | 11699 | 12 | 0.041279 | −203.315572 | −4.07989 |

Run from the repository root with Rcpp and Python mpmath installed.
Pass individual seed numbers to select a subset.

~~~sh
OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 Rscript dev/research/fkml/lower_sweep.R
~~~

The [replay](lower_sweep.R) uses the default 100,000 nodes. The
four smooth faces now take 11,699 to 33,953 checks with shape splits
alone. The simultaneous contact still starts in hybrid mode. Each replay checks
the global certificate, then independently solves the free score
equations at high precision and checks the enclosures and inward sign.

## Local and global argument

Fix the active coordinate exactly at −1. Apply the [local contraction](local_fit.md)
to the free scores and verify negative definiteness on the face.
The implementation pads the free system with an independent negative
quadratic centered at −1. It then evaluates the original shape score
on the contracted root enclosure and requires its upper endpoint to be
strictly negative. Increasing the shape therefore decreases likelihood.
A zero or uncertain sign fails this test.

For the four smooth fits, normalize the observations to $y$ in $[0,1]$.
Choose a pivot $c$ near the fitted normalized location. Use rate $r=1/s$
and shift $t=(c-m)r$ so the standardized residual is $t+(y-c)r$.
This avoids large cancelling terms near a cluster of observations.
The full interval Hessian is negative definite on a convex neighborhood
clipped at −1. The free scores and inward sign give a strict maximum
throughout that neighborhood by concavity.

Seed 81068 also has $b=1$ and $\mu+\sigma=x_{\max}$. Reflect to
the [minimum contact](contact_fit.md), solve the rate equation and
use the contact gap and shape bounds to exclude departures from contact.
The same inward test applies along the contact face.
The case $a=b=-1$ remains outside this method.

The global search covers the entire square, including the winning edge.
A cell can be discarded when its competitive parameters lie inside the
verified neighborhood or when its upper bound falls strictly below a
feasible witness. A surviving rival prevents certification.

## Eliminating the nonnegative quadrant

For $0\le a,b\le1$, write $z=Q(p)$ and
$D=p^{a-1}+(1-p)^{b-1}$. We claim
$-\log D\le 5/4-\log 2-|z|$.
For $z=-t\le0$, put $u=-\log p$. Then
$t\le (1-e^{-au})/a$ with limit $u$ at zero.
Hence $at\le1$ and $u\ge t+at^2/2$ by the logarithm series.

* For $a\le1/2$, $\log D\ge(1-a)u$, giving
  $t-\log D\le at-a(1-a)t^2/2\le a/(2(1-a))\le1/2$.
* For $a\ge1/2$, AM–GM gives $\log D\ge\log2+(1-a)u/2$.
  The bound $(1+a)t/2-a(1-a)t^2/4-\log2$ on $t-\log D$
  increases up to $1/a$, where it equals $(1+3a)/(4a)-\log2$.

Reflect for positive residuals and take limits at support endpoints.
Pair the outer $k$ observations on each side. For sorted data with
$S_k=\sum_{i=1}^k(y_{n+1-i}-y_i)>0$, the paired absolute residuals
sum to at least $rS_k$. Use $D\ge2$ for the remaining observations.
Maximizing $n\log r-rS_k+5k/2-n\log2$ over rates gives

$$
\ell\le n(\log(n/S_k)-1)+5k/2-n\log2.
$$

The smooth lower-face search tests all such pair counts with outward
rounding. Any strict improvement below the witness excludes the quadrant.
