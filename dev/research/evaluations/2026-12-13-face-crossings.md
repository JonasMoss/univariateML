# Turning a tie with a limit model into two finite maxima

**Written theorem for a fixed sample construction.** Suppose one end of a continuous path of fitting problems favors an excluded limit and the other favors a finite fit. If finite winners stay uniformly away from that limit, a rare observation can force the limiting competitor into the finite parameter space while preserving the change of winner. This produces a tie between separated finite maxima. The observation can even leave the sample mean asymptotically unchanged.

Below the path varies a held coefficient for the beta negative binomial and an observation for Lomax. A [separate three-observation Lomax example](2026-12-13-lomax-three.md) uses the finite comparison directly. The general result gives a lower bound on multiplicity. [Issue #80](https://github.com/JonasMoss/univariateML/issues/80) tracks enumeration.

## A finite comparison

Let $I=[u,v]$ with $u<v$, let $K$ be a compact metric space and let the feasible domain $\Theta$ be a dense open subset of $K$. The set $B=K\setminus\Theta$ consists of excluded limits. Use a continuous real objective $F(t,z)$ on $I\times K$ that preserves likelihood ordering at each $t$. For example exponentiate a normalized log likelihood to include zero likelihoods. A profiled objective requires that every claimed feasible winner lift to a genuine finite fit. The compactification must cover the **joint** sample likelihood and all competitive escapes. See the [closure lemma](../ml-behaviour.tex#lem:closure).

Take a continuous scalar $s:K\to\mathbb R$ and suppose

1. at $u$ every winner has $s>0$, and at $v$ every winner has $s<0$,
2. throughout $I$, no winner has $s=0$.

Here winners maximize over all of $K$. Then at some $t_*\in(u,v)$ there are winners on both sides. Indeed
$$
 h_+(t)=\max_{s\ge0}F(t,z),\qquad h_-(t)=\max_{s\le0}F(t,z)
$$
are continuous by uniform continuity on fixed compact sets. Their difference changes sign. At equality both sides attain, and the separator loses strictly. The roles of the endpoints may be interchanged.

If all of $B$ loses at the crossing, the two winners are feasible. Also both restricted heights strictly exceed the heights on $B$ and on the separator throughout some open interval about the crossing, by compactness and continuity (ignore empty sets). Thus each side supplies a finite local maximum throughout that interval. These maxima are strict if isolated among the maximizers on their respective sides. Claim distinct laws only after checking identification or separating the corresponding laws.

## Transfer theorem

Suppose the **base** objective $F$ satisfies the two conditions above, and on its entire maximizing set $s>0$ means an excluded limit and $s<0$ means a finite fit. There is already a finite versus limit tie by the finite comparison.

Let $F_M$ be continuous objectives on the same space. Assume the following for every sequence $M\to\infty$, $t_M\to t$.

* **Upper bound.** For $z_M\to z$ in $K$, $\limsup F_M(t_M,z_M)\le F(t,z)$.
* **Recovery.** For each fixed $z\in\Theta$, $\liminf F_M(t_M,z)\ge F(t,z)$.
* **Exclusion.** For all sufficiently large $M$ and every $t\in I$, all maximizers of $F_M(t,\cdot)$ lie in $\Theta$.

Then **for every sufficiently large $M$** there exists $t_M^*\in(u,v)$ with two separated finite global maxima, one on each side. Every subsequential limit of these crossing parameters gives a base tie. Along convergent subsequences, the positive-side winner goes to an excluded winner and the negative-side winner goes to a finite winner. In particular the former leaves every compact subset of $\Theta$. If there is only one base crossing, $t_M^*$ converges to it.

**Proof.** Write $z_M$ for any maximizer at $t_M$ and extract a subsequence with $z_M\to z$. For every fixed $y\in\Theta$,
$$
 F(t,z)\ \ge\ \limsup F_M(t_M,z_M)
 \ \ge\ \liminf F_M(t_M,z_M)\ \ge\ F(t,y).
$$
Continuity and density include all $y\in K$. Thus $z$ is a base winner, and the optimal values converge to the base optimum. In particular this convergence of optimal values is uniform in $t$ by compactness. A sequence violating either endpoint sign or meeting the separator would give a base winner violating the corresponding strict condition. The finite comparison now applies to $F_M$ and exclusion puts both winners in $\Theta$. Extracting a common subsequence of the parameter and both winners proves the limit assertions. No smooth selection of optimizing branches is needed. $\square$

### Checking the hypotheses

* **Separation.** If all base finite winners have distance at least $\delta>0$ from $B$, take $s(z)=\delta/2-\operatorname{dist}(z,B)$. Often one only needs a bound in a single escape coordinate. The separator needs to lose to the best available fit, which may itself be a limit.
* **One added observation.** For a block of $n$ observations replicated $M$ times, divide the total log likelihood by $nM$. If the extra likelihood factor $p_M(t,z)$ can be normalized by a factor independent of the free parameters to lie in $[0,1]$, then $F_M=F\,p_M^{1/(nM)}\le F$ on $\Theta$, hence throughout $K$ by continuity. A cost $-\log p_M=o(M)$ at each fixed feasible point, uniformly in $t$, gives recovery. No such bound near the excluded face is required. For a profile one must check the profiled inequality and recovery, or apply the argument before profiling.
* **Exclusion.** It suffices to beat the best excluded value at each $t$ by some feasible point. A positive inward derivative at the optimizing face is enough if every other escape loses. The gain can tend to zero. A different sufficient check is a uniform strict loss of $F_M$ on $B$ relative to the **base** optimum by a fixed amount, since the optimal values converge uniformly.

**Why require separation?** On $K=[0,1]$, $\Theta=(0,1]$ and $0\le t\le1/2$, take $F=\exp[-(z-t)^2]$. The winner moves from zero to the interior. Multiplying by $\exp[-1/(Mz)]$, extended by zero at $z=0$, satisfies upper bound, recovery and exclusion. Yet the new log objective is strictly concave, so there is always just one winner. The original finite winners approached zero continuously.

## One outlier with negligible effect on the mean

In both applications take $M$ copies of a block of fixed length $n$ and add $y_M$ with
$$
 \frac{y_M}{\sqrt M}\longrightarrow\infty,\qquad
 \log(1+y_M)=o(M).
$$
For example $y_M=\lceil M^{3/4}\rceil$ also satisfies $y_M/M\to0$. For block mean $m$ and variance $V$ with divisor $n$, put $w=1/(nM+1)$. The augmented moments are
$$
 m_M=(1-w)m+w y_M,\qquad V_M=(1-w)V+w(1-w)(y_M-m)^2.
$$
For uniformly bounded blocks, $V_M/(1+m_M^2)\to\infty$ uniformly. Indeed the numerator is bounded below by a positive constant times $y_M^2/M$ and the denominator above by a constant times $1+y_M^2/M^2$. Thus the new variance beats any fixed quadratic threshold in the new mean. The extra condition $y_M=o(M)$ preserves the limiting mean when desired.

### Beta negative binomial

Use the [block and endpoint inequalities](2026-12-13-bnbinom-uniqueness.md#from-a-face-tie-to-two-finite-winners) for $(0,60,60,60)$, $b\in[1/5,3]$, $T=a+r$, $q=r/T$. Use the compact square $(q,T/(1+T))$ and the exponential of the reduced mean log likelihood. At $b=1/5$ only the fitted NB face wins, at $b=3$ a finite pair beats it. Uniform strict underdispersion puts every base finite winner below some $T=A$. Take $s=T/(1+T)-A/(1+A)$.

For integer $y_M$ the additional reduced factor is
$$
 p_0\prod_{j=0}^{y_M-1}\frac{r+j}{T+b+j}\le1.
$$
At fixed positive $a,r$, its negative logarithm is bounded by $-\log p_0+(a+b)\sum_{j<y_M}1/(r+j)$, uniformly $O(1+\log(1+y_M))$ over the held interval. This proves recovery. The moment bound gives $V_M>m_M+m_M^2/b$ throughout the interval for large $M$. At each fixed $M,b$ this makes the first inward correction positive at the best NB fit. Other edges have zero likelihood. The theorem gives a crossing of distinct finite laws, with one winning $T$ tending to infinity and the other bounded. The same conclusion holds with size held by symmetry.

### Lomax

Fix a rational proportion $0<w_0\le1/2$ of observations at $x=e^{-t}$ and the rest at 1 in a block of length $n$ realizing these frequencies. Vary $t$ over $[0,L]$. With $r$ the rate, $m$ the block mean and $A(r)=\overline{\log(1+rX)}$, the [shape optimum](2026-11-25-lomax-uniq-math-report.md#score-and-a-cheap-uniqueness-condition) is $1/A(r)$ for $r>0$. Use
$$
 F(t,r)=r e^{-A(r)}/A(r),\qquad F(t,0)=1/m,\qquad F(t,\infty)=0 .
$$
In terms of the profiled mean log likelihood $\ell$, this is $\exp(1+\ell)$. Compactify by $r/(1+r)$. The zero-rate endpoint is the optimized exponential and the other endpoint follows uniformly from $A(r)\ge\log(1+r e^{-L})$.

At $t=0$ the rate-zero limit alone wins since $(1+r)\log(1+r)>r$ for $r>0$. At $t=L$, take $r=e^L$. Then $A(r)\le\log2+(1-w_0)L$, so $F$ is at least $e^{w_0L}/[2(\log2+(1-w_0)L)]$. Choose $L$ large enough that this beats $1/(1-w_0)\ge1/m$. Throughout this fixed interval,
$$
 V=w_0(1-w_0)(1-e^{-t})^2<m^2,\qquad
 F(t,r)=1/m+\frac{V-m^2}{2m^2}\,r+O(r^2).
$$
The Taylor remainder is uniform since the observations are bounded and $m\ge1/2$. Thus some $r_0>0$ excludes every $0<r\le r_0$ from global optimality. Use $s=r_0/(1+r_0)-r/(1+r)$.

For the augmented profile use the actual new mean of the logs,
$A_M=(1-w)A+w\log(1+r y_M)$. Eventually $y_M\ge1$, so $A_M\ge A$ and $F_M\le F$. At fixed $0<r<\infty$ we have uniform convergence $A_M\to A$. The same Taylor formula at each fixed augmented sample gives a positive inward derivative since $V_M>m_M^2$. This excludes the exponential, and infinity always loses. Thus a single large observation produces two finite global Lomax fits for some $t_M^*$, one with rate tending to zero and the other bounded away from zero and infinity. These give distinct laws since the log density derivative $-(1+\text{shape})r/(1+rx)$ identifies rate and shape.

Here the base crossing is unique. For fixed $r>0$ the log ratio to the exponential satisfies
$$
 \partial_x\log(mF)=w_0\left[\frac1m-\frac{r(1+1/A)}{1+rx}\right]<0 .
$$
Indeed $A<rm$ and $x\le m$. Once a finite rate reaches the exponential height, it strictly beats it for every larger $t$. The base block has only two levels, so the [two-support theorem](2026-11-25-lomax-uniq-math-report.md#score-and-a-cheap-uniqueness-condition) also gives a unique finite winner at that crossing. Consequently the crossing parameters and both selected rates have unique limits. This statement concerns the large-$M$ limit and does not count additional winners at a given $M$.
