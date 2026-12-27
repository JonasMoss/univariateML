# Two observations in the fitted Tukey lambda family

The [family dossier](../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
uses concavity of the inverse square root of the quantile derivative.
The [Lean proof](../lean/UnivariateML/Family/AE10TukeyLambda.lean) gives
another argument using weighted AM–GM. It applies on the fitted all-free
range $-1 \le \lambda \le 1$.

Write $b=(\lambda-1)/2\in[-1,0]$. For fixed $p>0$ let
$H_p(t)=(t-p)p^b t^b$. Weighted AM–GM at $1$ and $p/t$ yields

$$
H'_p(t)=p^b t^b(1+b-bp/t)\ge p^b t^b(p/t)^{-b}=t^{2b}.
$$

Since $Q'(t)=t^{2b}+(1-t)^{2b}$, including at shape zero,
$H_p(t)-H_{1-p}(1-t)-Q(t)$ is nondecreasing on $(0,1)$.
For $0<p<q<1$ this gives

$$
0<Q(q)-Q(p)\le(q-p)\{p^b q^b+(1-p)^b(1-q)^b\}
<\sqrt{Q'(p)Q'(q)}.
$$

The last step uses $q-p<1$ and Cauchy–Schwarz. At observations
$x<y$ corresponding to these probabilities, $y-x=\sigma(Q(q)-Q(p))$.
Thus the product of their densities is strictly below $1/(y-x)^2$.
For shapes below one any admissible boundary contact has zero density.
At shape one the closed uniform on $[x,y]$ attains the bound, and
every other covering uniform is wider.

For equal replication, [Balanced.correct](../lean/UnivariateML/Family/TukeyCheck.lean)
checks an involution exchanging the two values. Multiplying the pair
inequalities over all indices counts every factor twice, bounding the
square of the likelihood. The unique maximizer is the same for every
positive replication count. The [rounding checks](../validation/rounding/native/tlambda64.md)
use the exact midpoint and half-width even when rounding moves a support endpoint.
