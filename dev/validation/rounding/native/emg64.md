# Conditional EMG fits

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](emg64.hpp) · [Controls](check_emg64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/emg/README.md#details)

`emg::fit` takes a nonempty finite sample and holds two coordinates
in public order $(\mu,\sigma,\lambda)$, omitting the free one.
Scale and rate must be strictly positive. All three configurations
use native Arb enclosures without numerical Lean replay.

Put $z=(x-\mu)/\sigma$, $k=\lambda\sigma$, $M(s)=\phi(s)/\Phi(s)$,
$B(s)=s+M(s)$ and $V=B'$. The
[fixed-scale analysis](../../../research/evaluations/2026-12-16-emg-rate.md#two-scalar-profiles)
proves $B>0$, $0<V=1-MB<1$ and $V<B^2$. Hence
$B''=M(B^2-V)>0$. Write $E$ for a sample average.

## Location

With scale and rate held, the mean log likelihood derivative times
$\sigma$ is $k-EM(z-k)$. This decreases strictly from $k$ to minus
infinity as location increases. Its sign at each signed rounding cut
therefore identifies the side containing the global maximizer.

## Scale for observations at or below the held location

Set $u=(\mu-x)/\sigma\ge0$, $y=k+u$. The derivative of one log
density with respect to log scale is

$$
k^2-(k-u)M(-y)=u^2-(k-u)B(-y).
$$

The next derivative is
$-2u^2-yB(-y)+(k-u)^2V(-y)<0$, since $V(-y)<B(-y)^2$
and $yB(-y)<1$. If some $x<\mu$, the summed score goes from
positive infinity to $-n$ as scale increases. Indeed
$1=yB(-y)+B(-y)^2+V(-y)$ gives $yB(-y)\to1$ at infinity.
If every $x=\mu$, every term is strictly negative and the
supremum at zero scale is unattained. Samples with any $x>\mu$ defer.

## Rate

Holding location and scale gives score $S(k)=1/k-EB(z-k)$ in
dimensionless rate. When $Ez>0$ the score starts positive.
For $kEz\ge2$, Jensen gives $EB(z-k)\ge B(Ez-k)>1/k$.
Indeed $2B(s)^2-sB(s)>1$ follows from $V<B^2$, and at
$s=Ez-k$ substituting $1/k$ into the left side gives at most one.
On $(0,1]$ the score derivative $-1/k^2+EV(z-k)$ is strictly
negative. For constant data any zero also has strictly negative
derivative by $V<B^2$.

Otherwise the pilot covers the remaining compact interval by doubling
from one and subdividing. On $[l,r]$ the endpoint values of the
increasing functions $B$ and $V$ bound the score and derivative.
Each accepted interval excludes a root or proves strictly negative
derivative. Thus every root crosses down and there is exactly one.
Failure to prove this sufficient condition defers the entire fit.

For $Ez\le0$, the normal limit wins strictly if all $z\le0$ or
the range of $z$ is at most two. For a fixed positive standardized
delay $t$ the density ratio to the normal is $\exp(tz-t^2/2)$.
Its sample average is below one in the first case. In the second,
Hoeffding's lemma gives an average at most one, strictly below one for
large $t$ by boundedness of the sample. Average over the exponential
delay and apply AM–GM to the individual ratios. The normal limit is
unattained. Other nonpositive-average cases defer.

## Numerical checks

The [skew-normal routines](sn64.md#numerical-bounds) provide Mills
bounds, exact binary64 midpoints and nearest-even selection. A rounded
positive scale or rate of zero gives `in_domain=false`. Limits are
128 observations and 4608 bits. The rate cover allows 32 doublings,
2048 nodes and 24 subdivision levels at 192 bits. An unresolved sign
or cover returns no coefficient.

From this directory with FLINT 3, GMP and Python mpmath installed

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  check_emg64.cpp -lflint -lgmp -o /tmp/emg90
python3 check_emg64.py /tmp/emg90
python3 check_emg64.py /tmp/emg90 --campaign
```

Optimized and UBSan builds matched 54 fixed requests (19 certified,
19 invalid, seven unattained, six deferred and three overflow) and
certified all 216 seeded fits. Controls differentiate log densities
at 320 bits. Extreme cases use 5000-bit analytic scores with a
continued fraction in the far negative tail and negligible positive
tails dropped. These are regression checks. The arguments above establish globality.
