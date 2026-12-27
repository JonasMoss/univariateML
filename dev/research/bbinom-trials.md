# Certifying all beta-binomial trial counts

Let $a,b>0$ be held shapes and $M$ the maximum of a nonempty count
sample. For a feasible trial count $j\ge M$, the ratio of masses at
one observation $x$ when increasing the trial count by one is

$$
R_x(j)=\frac{(j+1)(b+j-x)}{(j+1-x)(a+b+j)}.
$$

This includes the change in the binomial coefficient. The sign of
$R_x(j)-1$ is the sign of $x(a+b-1)-a(j+1)$. That expression decreases
strictly with $j$, so two endpoint tests suffice to bound the search.

* At a feasible lower bound $L$, require $L=M$ or $aL<x(a+b-1)$
  for every observation. In the latter case every step up to $L$ gains.
* At $U\ge L$, require $x(a+b-1)<a(U+1)$ for every observation.
  Every further step loses.

Within the interval, compare the exact products of the ratios starting
from $L$. This avoids evaluating any factorials or assuming that the
sample likelihood is unimodal. Strict endpoint tests keep ties inside
the interval. For example, $a=2,b=4$ and data $(0,2,3)$ give exactly
the winners 4 and 5. At $a=1,b=2^{63}$ and data $(1)$ the winners are
$2^{63}-1$ and $2^{63}$. Returning only the representable winner would
omit half the answer.

[BBinomTrials](../lean/UnivariateML/Family/BBinomTrials.lean) proves the
comparison against the full real log likelihood. The [native driver](../validation/rounding/native/betacount64.md)
supplies the search interval and the proposed increasing list.
