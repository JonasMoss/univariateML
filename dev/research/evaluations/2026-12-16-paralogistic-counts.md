# When do the counts alone guarantee a unique paralogistic fit?

For [#80](https://github.com/JonasMoss/univariateML/issues/80). Both parameters are free and the sample has at least two distinct positive levels. Let $w$ be the relative frequency of the smallest level, and $\Delta=\log(\max x_i/\min x_i)$. For inverse paralogistic use the frequency at the **largest** level. Use the [two-level critical point](2026-12-16-paralogistic-folds.md#enclosing-the-critical-point)
$$
 .13252673288818<w_c<.13252673288819,\qquad
 62.47587487392<\Delta_c<62.47587487393.
$$

**Theorem.** For any fixed list of positive counts in increasing level order, there exists a choice of the levels giving multiple global fits **if and only if** $w<w_c$. When this holds one can obtain exactly two nondegenerate global fits. For any number of levels, $\Delta\le\Delta_c$ guarantees uniqueness. No larger universal range cutoff is possible, even for integer counts.

In fact if either $w\ge w_c$ or $\Delta\le\Delta_c$ there is exactly one stationary fit. Its profile curvature is strictly negative except for the quartic maximum at the two-level critical point. The proofs of these tests are analytic. The interval check in the two-level analysis encloses the decimal constants. They classify when multiplicity is possible as spacings vary. At given spacings the two strict inequalities alone do not assert a tie.

## Reduction to two levels

As in the [candidate bounds](2026-12-16-paralogistic-bounds.md#the-intercept-and-the-shape-profile), call a stationary shape with nonnegative profile curvature a candidate. The first step, up to the heading on restoring stationarity, works for the weaker conditions $F'\ge0$, $F''\ge0$, $u<.22$ and uses no sharper shape bound. We show that a sample with a candidate gives a two-level sample with a candidate, at least as much mass at the bottom, and no larger log range. The inequalities can both be made strict when starting with three or more levels.

At the given point use $a$ for shape, $u=a/(1+a)$, $\mu=1-u$, $p$ for the logistic probability at a level, $q=p(1-p)$ and $z=\log(p/(1-p))$ for its logit. Write $E$ for averaging. The optimizing intercept gives $Ep=\mu$. Fix the value $T$ attaining the maximum in the directional curvature formula. By the elementary curvature and Jensen estimates
$$
 u<.22,\qquad T\ge E[pz]/\mu+1/u>1/u .
$$
On $0<p<1$ define
$$
 f(p)=-u\log(1-p)+(p-\mu)z,\qquad
 g(p)=q(T-z)^2-2u p(T-z).
$$
The score and curvature conditions read
$$
 Ef\le2\mu,\qquad Eg\le-2\mu.
$$
In fact $aF'=2-Ef/\mu$ and the profile curvature multiplied by $a^2$ is at least $-2-Eg/\mu$, with equality at the original law.

Restrict the new probabilities to the original closed probability interval (strictly inside $(0,1)$). Minimize $Ef$ among distributions there on at most the original number of levels, subject to
$$
 Ep=\mu,\qquad Eg\le-2\mu,\qquad
 \text{mass at the smallest occupied point}\ \ge w .
$$
The feasible set is nonempty and compact. Use ordered locations with nonnegative masses and require the first mass to be at least $w$, allowing coincidences and zero masses elsewhere. An optimizer exists. Merge coincident points and discard zero masses. One point is impossible since a constant logit has $Eq=\mu u$ and strictly negative profiled curvature. We prove that three or more points are impossible too.

### A shape property of the two functions

For any $\alpha,\beta\ge0$ not both zero, and any $\gamma\in\mathbb R$, the function
$$
 V(p)=\alpha f(p)+\beta g(p)-\gamma p
$$
has second derivative negative on at most one interval and nonnegative elsewhere. More precisely the set where $V''<0$ is an interval, possibly empty.

Indeed differentiation gives
$$
\begin{aligned}
 q^2 f''&=A(p)=\mu(1-p)+u p+u p^2>0,\\
 q^2 g''/2&=1/4+u p-\left[q(T-z)+1/2-p\right]^2 .
\end{aligned}
$$
For $\beta=0$ we are done. Otherwise put $c=\alpha/(2\beta)$ and $h=\sqrt{1/4+u p+cA}$. Negativity is equivalent to
$$
 T>\Phi(p)=z+(p-1/2+h)/q .
$$
To check the other possible sign of the square, $h-1/2\ge up/2$ by squaring. Thus
$$
 z+(p-1/2-h)/q \le z-(u/2)e^z
 \le \log(2/u)-1<1/u<T .
$$

It remains to see that $\Phi$ first decreases and then increases, allowing a missing decreasing part. In fact
$$
 q\Phi'=1/2+(2p-1)h+q h',\qquad
 (q\Phi')'=2h+q h''.
$$
Since $A'=-1+2u+2up<0$, we have $-1/[2(1-p)]\le h'/h\le 2u<1$. The lower bound follows from $A\ge\mu(1-p)$ and $A'\ge-\mu$. For $p\ge2/3$ it gives $q\Phi'\ge1/2+(3p/2-1)h>0$. For $p\le2/3$ we have $|h'/h|\le3/2$ and $h''/h\ge-(h'/h)^2$ since $(h^2)''\ge0$. Thus $2h+qh''>0$ there. This proves the interval assertion.

### Why a third support point is impossible

Suppose the optimizer has support $p_1<\cdots<p_n$ with $n\ge3$. Hold its first mass fixed. All other positive masses may be varied with their sum fixed, and all locations can move locally subject to the interval endpoints. First-order constrained optimality gives a function $V$ as above satisfying
$$
 V(p_2)=\cdots=V(p_n),\qquad V'(p_1)\ge0,\qquad
 V'(p_i)=0\quad(1<i<n).
$$
Here are details to include the case of dependent constraints. Use Fritz John multipliers for minimization of $Ef$ with inequality $Eg\le-2\mu$, equality $Ep=\mu$, the endpoint bounds and the remaining mass sum. The multipliers on the objective and inequality are $\alpha,\beta\ge0$ and the mean multiplier is $-\gamma$. They cannot have $\alpha=\beta=0$, since variation of the interior location $p_2$ would then force $\gamma=0$, followed by zero multipliers for the mass sum and bounds. Variation of the other masses gives the equal values of $V$. The sign at the first point allows an active lower endpoint.

At the third point $V'(p_3)\le0$, allowing an active upper endpoint. Now $V''$ is negative somewhere on $(p_1,p_2)$, since otherwise $V'$ would be nondecreasing from a nonnegative value to zero and thus identically zero there. The analytic function $V$ cannot be constant on any interval, by the strict inequalities in the shape proof. Since $V(p_2)=V(p_3)$, the derivative takes a strictly positive value somewhere in $(p_2,p_3)$. It starts at zero and ends nonpositive, so the mean value theorem gives successively a positive and a negative value of $V''$ inside that interval. This contradicts the interval property of $\{V''<0\}$.

The optimizer is therefore binary. At the same shape, use its two logits as $a$ times the new log data. Their mean probability enforces the intercept equation. Their log range cannot exceed the old one, and their smallest mass in level order is at least $w$. They give nonnegative curvature and $Ef\le2\mu$, with **strict** inequality if the original sample had at least three levels, since it could not have been a minimizer.

## Restoring stationarity without increasing the range

If the binary score is zero we have finished. Otherwise it is positive. We move to zero score while increasing the lower mass and decreasing the log range, keeping nonnegative curvature.

Use the [two-level coordinates](2026-12-16-paralogistic-folds.md#a-direction-along-which-the-curvature-changes-sign) with $w$ now denoting the new lower mass. Keep $uL,uR$ constant while increasing $u$. Thus the derivative in $\log u$ is $E=A-B$ in that note, distinct from the expectation symbol above. Throughout $D\le2,P\le1$ we have the bounds
$$
 u<.138,\quad x<.06,\quad y<.01,\quad L<.54,\quad R<.51,\quad
 M>.935,\quad .989<V<1.011,\quad b>.925,\quad z<2.17 .
$$
Indeed the [analytic small-shape proof](2026-12-16-paralogistic-shape.md) uses only $aF'\ge0,F''\ge0$. For $z$ only the upper bound $zb\le D\le2$ is needed.

With $Z=z/u$ the derivative table gives
$$
 Ew=u+(1-a)S(L-R)>0,\qquad
 E\log x=-a/M,\qquad E\log y=1/V,\qquad
 EZ=-\delta,\quad
 \delta=\frac1{V(1-y)}-\frac a{M(1-x)}>.79 .
$$
Thus $E\log\Delta=-1/\mu-\delta/Z<0$ and $E\log z=1-\delta/Z<1-.36u$. Moreover
$$
 E\log Q<-1+.081u,\qquad E\log N<-1,\qquad
 E\log(1-x-y)<.081u,\qquad E\log(1-u^2L)<0 .
$$
For instance $a x/[M(1-x-y)]<.081u$ by the displayed bounds. Combining shows that each of $Q,N,zL(1-u^2L)(1-x-y),z^2QN$ decreases strictly. Hence $P$ decreases.

The path cannot continue with $D<2$ up to $u=.138$. No coordinate can leave the physical domain first, since $uL,uR$ are fixed positive numbers, $u$ stays away from zero, and the bounds above keep denominators positive and $x+y<1$. Thus we reach $D=2$ with $P<1$, larger $w$ and smaller $\Delta$. This completes the reduction.

## Consequences for fixed counts

By the [two-level theorem](2026-12-16-paralogistic-folds.md#the-least-spacing-for-a-degenerate-stationary-point), any candidate requires $w\le w_c$ and $\Delta\ge\Delta_c$, strictly for three or more levels. In the two-level case equality in either condition requires precisely the critical configuration. Without a candidate all stationary points are strict maxima with negative curvature. There is exactly one by attainment and the intervening minimum argument.

Conversely fix any ordered counts with $w<w_c$. Pool all the upper levels and use the unique two-level tie. Both peaks have negative curvature and their height difference has nonzero spacing derivative. Place the upper log levels at their common center plus small distinct increasing offsets, using the given counts. The implicit function theorem adjusts the center to preserve the tie between the two continued maxima. The profile tails are uniformly below both peaks near the original data, by the [log-density bound](../../../univariateML-cpp/include/cppunivariate/distributions/paralogis/README.md#details) and positive spread. Compactness on the remaining shape interval excludes all other winners by the original strict height gap outside neighborhoods of the peaks.

Finally take rational $w$ tending to $w_c$ from below and clear the denominators. The corresponding two-level tie spacings tend to $\Delta_c$ by the two-level theorem. Arbitrarily small ordered splitting of the upper level shows sharpness at any prescribed number of distinct levels when the counts may vary.
