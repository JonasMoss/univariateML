# Can the empirical CDF band still admit an infinite likelihood?

[Original theorem](cdf-fit.md) · [Simulation results](cdf_stress.csv) · [Generator](cdf_stress.py) · [Independent checks](check_cdf_stress.py) · [Spacing bounds and pilot cap](spacings.md)

Yes. The fixed-truth localization theorem survives. The proposed estimator needs a failure rule on finite samples, and the theorem does not extend uniformly even over some ordinary regular truths. These are written arguments, with no new Lean or production fitter claims.

## 1. A diagnostic in an actual regular slice

Use [nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md) with upper endpoint 1 and upper shape 1 held. Fit lower endpoint $l<1$ and lower shape $a>0$. This is the max+shape2 hold, lower-edge exponent above two in the [regular pool](coverage.csv). In the interior
$$
 F_{l,a}(x)=((x-l)/(1-l))^a,\qquad
 f_{l,a}(x)=a(x-l)^{a-1}/(1-l)^a .
$$
Let $x_1=m<x_2<\cdots<x_n<1$ be sorted. Write $1/n<\tau<1-1/n$ and $y_i=(x_i-m)/(1-m)$. Define
$$
 A=\max_{i\ge2}\frac{\log\min(1,(i-1)/n+\tau)}{\log y_i},\quad
 B=\min\left(1,\min_{i\ge2}\frac{\log\max(0,i/n-\tau)}{\log y_i}\right)
$$
where a zero inside the second log gives ratio $+\infty$.

**If $A<B$, the KS-restricted likelihood is unbounded. If $A>B$, it is bounded on positive-likelihood interior trials.** Thus this diagnoses unboundedness almost surely under an ordinary continuous sampling density. At numerical ties return unresolved. The test concerns a path with $l<m$ throughout and does not require evaluating the density at the endpoint.

For a continuous CDF the KS condition is exactly
$i/n-\tau\le F(x_i)\le(i-1)/n+\tau$ for all $i$, by checking both sides of each empirical jump. Choose $A<a<B$. At contact $l=m$ the inequalities are strict, including at the minimum. They persist as $l\uparrow m$, while the density of the minimum diverges and all other factors tend to finite positive values.

Conversely if $a\ge1$ the density is nondecreasing and $f(x_i)\le1/(1-x_i)$. If $a<1$ it is decreasing and $f(x_i)\le1/(x_i-l)$. Unbounded products thus require a subsequence with $l\uparrow m$ in the sense of approach from below and $a\to a_*\in[0,1]$. At $x_2$ the KS upper bound excludes $a_*=0$. The remaining inequalities imply $A\le a_*\le B$. A tie $A=B$ requires one $y_i$ to equal a fixed interior value or two distinct order statistics to satisfy a fixed power relation after rescaling. Equalities at the same index cannot bind both sides since $2\tau>1/n$. Each exceptional event has probability zero under the joint order-statistic density.

**Positive probability at every such sample size.** Fix $m$ inside $(0,1)$ and arrange $y_i^{1/2}=(i-1/2)/n$ for $i\ge2$. The strict inequalities at contact persist on an open set of samples with positive probability under every Beta$(a_0,1)$, $a_0>2$. Thus shrinking the band at the proposed rate cannot guarantee finite likelihood on every sample.

## 2. How often?

With $\tau_n=\sqrt{\log(n+1)/n}$, true $l=0$ and upper shape one, the following are percentages of samples with a strict witness. Each cell uses 100,000 independent samples. A zero is a Monte Carlo count. The largest possible Monte Carlo standard error per cell is 0.159 percentage points.

| True lower shape | 10 | 25 | 50 | 100 | 200 | 500 |
|---|---:|---:|---:|---:|---:|---:|
| 2.1 | 98.203 | 92.308 | 71.471 | 22.182 | 0.365 | 0 |
| 3 | 96.057 | 76.988 | 33.407 | 1.840 | 0 | 0 |
| 5 | 91.632 | 55.431 | 11.297 | 0.114 | 0 | 0 |

At shape three and size 50, 33,384 of 100,000 samples admitted the spike **and** truth. Only 51 excluded truth. A high-coverage confidence set can be a poor finite-sample filter for this pathology. The script compares strict and weak thresholds using a $10^{-10}$ tolerance. Both counts agreed throughout. The separate check compares against the original CDF inequalities on a grid and evaluates increasing log likelihood at two positive endpoint gaps.

For reproducibility run the following here with Python and NumPy (tested with NumPy 2.3.5).

    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 cdf_stress.py
    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 check_cdf_stress.py

## 3. Failure approaching a boundary

Free the upper shape too, keeping the upper endpoint fixed. Take truth Beta$(3,b_n)$ on $(0,1)$ with $b_n=1/n$. Every truth has a regular moving lower edge. **The band-restricted supremum is infinite with probability tending to one** along this sequence.

For fixed $a>0$ the total variation between Beta$(a,b)$ and Beta$(1,b)$ is $O_a(b)$ as $b\downarrow0$. Under Beta$(1,b)$,
$$
 E|X^{a-1}-1|\le b\int_0^1 |x^{a-1}-1|/(1-x)\,dx=O_a(b).
$$
Normalize the tilt $X^{a-1}$ to obtain the claim. Write $m$ for the sample minimum and $U$ for the true CDF. Then $U(m)=O_P(1/n)$ by the uniform minimum law. Conditioning Beta$(1,b_n)$ on $X>m$ costs exactly its removed mass in total variation, at most $U(m)+O(b_n)$. The resulting law is precisely Beta$(1,b_n)$ rescaled to $(m,1)$. On this interval switch the lower shape to $1/2$, again at cost $O(b_n)$. The trial at contact is therefore within $O_P(1/n)$ of truth in total variation. Its empirical KS distance is $O_P(n^{-1/2})$ so it is strictly feasible with probability tending to one for **any** band with $\sqrt n\,\tau_n\to\infty$. Approach contact from below for the divergence. The same construction works when the upper shape is held separately at each $n$, but the free-upper-shape example already uses one fixed fitted model.

This is a failure of uniformity. The fixed-truth theorem uses a neighborhood whose size may deteriorate with $b$. The example also rules out fixing uniformity merely by choosing a slower divergence of $\sqrt n\,\tau_n$.

## 4. A second failure with no drifting truth

Consider a standard normal truth and a model containing $(1-w)P+wN(m,\sigma^2)$ with arbitrary $0<w<1$. Whenever truth is strictly inside the band, take $w$ smaller than its slack, $m=X_1$ and $\sigma\downarrow0$. Every such trial lies in the band by the total variation bound $w$. The first factor diverges while all others are bounded below by the positive background. Thus failure has probability tending to one at this fixed truth. Here the **local** likelihood theorem fails. Sending $w$ to zero puts unbounded paths arbitrarily close even in Hellinger distance. A topology theorem alone cannot control sample likelihood.

The opposite failure is an empty band. For a normal location model of known unit variance, samples confined to an interval of length $d$ require that interval to have fitted mass at least $1-2\tau_n$. This is impossible for $d/\sqrt{2\pi}<1-2\tau_n$, an event of positive probability for sufficiently small $d$ when $\tau_n<1/2$.

## 5. Two end spacings as additional constraints

For continuous observations impose, in addition to the KS band,
$$
 F_Q(X_{(1)})\ge e_n,\qquad 1-F_Q(X_{(n)})\ge e_n,\qquad
 e_n>0,\quad n e_n\to0 .
$$
One choice is $e_n=n^{-2}$ for $n\ge2$. At truth the probability of violating either inequality is at most $2ne_n$. This retains the ordinary likelihood objective. It is different from maximizing a product of spacings.

**Preservation theorem.** Assume continuous $P$ and the [visible finite-dimensional approximation](diagnostics.md#1-an-exact-intrinsic-criterion) (3) throughout the fitted Hellinger neighborhood. Every fixed $B_{M/\sqrt n}(P)$ satisfies both extra constraints simultaneously with probability tending to one. Thus the original band theorem, including equality of high-gain sets, still applies under its other hypotheses.

For fixed $c>0$ choose a lower tail $E_n=(-\infty,t_n]$ with $P(E_n)=c/n$ for all large $n$. Write $h_Q=\sqrt q-\sqrt p$. For an orthonormal basis $u_j$ of the approximating space supported on $S=\{p>0\}$,
$$
 \sup_{H_Q\le M/\sqrt n}\|1_{E_n}h_Q\|_2
 \le (M/\sqrt n)\left(\sum_j\int_{E_n} u_j^2\,d\mu\right)^{1/2}+o(n^{-1/2})
 =o(n^{-1/2}).
$$
Each basis-square measure is absolutely continuous with respect to $P$. By the reverse triangle inequality for restricted roots, $Q(E_n)=c/n+o(1/n)$ uniformly on the ball. With probability at least $1-c$ no observation lies in $E_n$. On that event $F_Q(X_{(1)})\ge Q(E_n)>e_n$ for every such $Q$ eventually. Repeat with an upper tail, then send $c$ to zero. No estimator independence is needed.

**Power slice.** For distinct data and $n\ge2$ the two constraints bound the likelihood on the slice in Section 1. Any divergent sequence must have $l\to m$ and $a<1$. The minimum constraint forces $a\to0$, so $F_Q(x_n)\to1$, violating the other constraint. This proves boundedness. It does not exclude a finite limiting optimum as $l\to-\infty$.

For an attained version on this particular slice add $1-l\le n(1-m)$. It eventually retains any fixed small patch around the ordinary truth with probability tending to one, since $m$ tends to the true lower endpoint. For fixed data it bounds $l$ below. The upper-tail constraint bounds $a$ away from zero since $(x_n-l)/(1-l)$ is bounded below by $(x_n-m)/(1-m)>0$. The minimum constraint now bounds $l$ away from $m$ and $a$ above since $(m-l)/(1-l)\le1-1/n$. The feasible set is closed within the resulting compact rectangle, and the likelihood is continuous there. Hence a maximum exists whenever feasible. Empty sets still require a declared fallback. This extra bound is specific to the model.

**Limits of this repair.** End spacings cannot prevent a narrow interior mixture spike. If truth passes both constraints and the KS band strictly, a sufficiently small mixture weight preserves all three strict inequalities uniformly in the spike width. The two-tail argument does not assert boundedness for every moving-support family.

## 6. A general finite ceiling if needed

With a fixed strictly positive finite reference density $g$, one can also require $q(X_i)\le e^n g(X_i)$ for every observation. This trivially bounds the sample likelihood by a finite number. At a truth with $P\log^+(p/g)<\infty$, the chance that any $\log(p/g)(X_i)>n/2$ tends to zero by $nP(Y>n/2)\to0$ for integrable nonnegative $Y$. The simultaneous maximum-increment bound in the [intrinsic expansion proof](intrinsic.md#proof) makes $q/p$ uniformly close to one at the observations on fixed scaled balls. Therefore this ceiling also preserves the inner inclusion. It is an existence safeguard, not a guarantee of attainment, robustness, good numerical conditioning or good behavior at moderate sample sizes. A large cap can still reward severe spikes.

## 7. Relation to likelihood methods

A sample-dependent admissible set gives a constrained likelihood estimator. The rule can distinguish proportional likelihoods. For $N(\mu,1)$ at $n=10$ consider the ten standard normal mid-quantiles and a symmetric set of ten distinct points in $[-0.005,0.005]$. Both have mean zero, hence proportional likelihoods as functions of $\mu$. The former admits $\mu=0$ with KS distance $0.05$. The latter gives an empty band since $0.01/\sqrt{2\pi}<1-2\sqrt{\log(11)/10}$. Thus, with a failure flag, the procedure departs from the likelihood principle. It does not generally equal the unrestricted MLE. Data-driven restrictions against singularities are established, for example the covariance constraints of [Rocci, Gattone and Di Mari](https://arxiv.org/abs/1609.03317). For unknown origins and unbounded likelihood, [Cheng and Amin (1983)](https://academic.oup.com/jrsssb/article/45/3/394/7027676) study estimation by spacings, changing the objective. The present proposal uses a KS restriction and optionally guards two end spacings while preserving the log likelihood on feasible trials. A targeted search did not settle priority for this combination or the preservation result.
