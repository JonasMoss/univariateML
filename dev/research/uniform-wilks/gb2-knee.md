# GB2 with a vanishing tail and every other coefficient free

Part of [Uniform Wilks sets](README.md). Extends [scale and knee width lost together](lost-knee.md). [Checks](check_gb2_knee.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included. [Both shapes small](#both-shapes-small) is not yet reviewed.

**Status.** Proved: the closure of the knees, a finite cutoff near this edge while the other shape stays away from zero, and the limit laws there. With written proofs, not yet reviewed: a finite cutoff over the whole GB2, and the limit laws when both shapes vanish and when both are large. Simulated from the limit laws, with small runs: the sizes and quantiles. Not proved: any numerical value of the cutoff.

The log of a GB2 variable has an exponential tail whose rate is power times shape. When that shape $k$ tends to zero with $nk$ bounded, only $O_P(1)$ observations lie near the knee. They must inform about the scale, the power and the other shape $q$ at once.

**Answer.** A finite cutoff exists for the whole parameter, hence for every function of it, uniformly for $q\in[q_*,\infty]$ and any $q_*>0$. [Theorem 36](#both-shapes-small) extends this to all truths. The Burr and the transformed gamma are special cases.

- *All three knee coefficients together* need at least $7.81$, the $\chi^2_3$ value. The largest quantile in our runs is about $8.6$.
- *One coefficient at a time* can be easier than when $q$ is known, because the extra freedom helps the null fit too. The largest quantiles in our few cells are about $5.5$ for the scale at $q_0=.1$ and $6.3$ as $q_0\to0$, $6.8$ for the power at $q_0=50$ and below $3$ for $q$. These cells have $nk_0\le12$; as $nk_0\to\infty$ every one of them returns to $3.84$. So $5.99$ is not enough for the power. The grid is too coarse to call these cutoffs.
- *The corner $nk\to0$*, which forces $5.99$ in [Theorem 9](vanishing-index.md), is harmless here. A null fit with the scale, the power or $q$ held can still place a sharp wall at the smallest observation.

## The knee and its closure

Let $Z=\log X$ with $X\sim$ GB2, scale $e^s$, power $1/w$, upper shape $k$ and lower shape $q$. In the package these are `scale`, `shape2`, `shape1` and `shape3`. For a vanishing lower shape replace $X$ by $1/X$. With $a=k/w$,
$$f(z)=a\,C\,e^{-a(z-s)}\{1+e^{-(z-s)/w}\}^{-(q+k)},\qquad C=\frac{\Gamma(q+k)}{\Gamma(q)\Gamma(1+k)}.$$
The *knee* is $H(z)=\{1+e^{-(z-s)/w}\}^{-q}=e^{-r(z)}$. It is the distribution function of $s+w(\log G_q-\log G_1)$, with $G_q,G_1$ independent gamma variables of these shapes. Use the coordinates
$$m=s+\kappa(q)w,\quad \kappa(q)=\psi(q)+\gamma,\qquad w,\qquad v=w/q.$$
Here $m$ is the mean of $H$, and $1/v$ is the slope of $\log H$ far to the left.

**Lemma 1 (closure).** The nondegenerate limits of knees are exactly the following, and $\theta=(m,w,v)\in\mathbb R\times[0,\infty)^2$ identifies them.

| Coordinates | Limit | $r(z)$ | How it is reached |
|---|---|---|---|
| $w,v>0$ | GB2 knee | $\frac wv\log(1+e^{-(z-s)/w})$ | |
| $v=0<w$ | transformed gamma | $e^{-(z-s')/w}$, $s'=m-\gamma w$ | $q\to\infty$, $s+w\log q\to s'$ |
| $w=0<v$ | one-sided exponential | $(s-z)_+/v$, $s=m+v$ | $q\to0$, $w/q\to v$ |
| $w=v=0$ | wall at $m$ | $0$ or $\infty$ | $w\to0$, $w/q\to0$, $\kappa(q)w+s\to m$ |

*Proof.* $H$ has mean $m$ and variance $w^2\{\psi'(1)+\psi'(q)\}$, which lies between constant multiples of $(w+v)^2$. So knees with a nondegenerate or point-mass limit have bounded $\theta$: the laws are log-concave, hence tight families of them have bounded moments. Along a convergent sequence of $\theta$ the limits are as in the table, by direct computation with $\psi(q)=\log q+O(1/q)$ and $\psi(q)=-1/q+O(1)$.
In the limit law $m$ is the mean, $1/v$ is the left slope of $\log H$ (infinite if $v=0$), and $1/w$ is the exponential rate of $1-H$ to the right (infinite if $w=0$). $\square$

So the limit at each end of $q$ is an ordinary face in the right coordinates. Put $\sigma=w+v$ and $\rho=w/\sigma$, so that $q=\rho/(1-\rho)$. Then $H(z)=G_\rho((z-m)/\sigma)$ with the shape $\rho$ in the compact interval $[0,1]$.

**Held coefficients.** The closed null hypotheses are larger than they look.

- *Power held*, $w=w_0$: also the transformed gamma knee of that width.
- *Shape held*, $w=q_0v$: also every wall.
- *Scale held*, $s=0$: all $w,v>0$ with $m=\kappa(q)w$, the one-sided exponentials with kink at $0$, and the walls at every $m\ge0$. For the last take $w\to0$ and $q=e^{m/w}$. Then $\kappa(q)w\to m$. Negative positions are not reached, since $\liminf\kappa(q)w\ge0$ when $w$ and $w/q$ tend to $0$.

**The full density.** In these coordinates
$$\log f=\log a+am+N-az-(1+av)\,r_\theta(z),\qquad |N|\le a^2\sigma^2.\tag{1}$$
Indeed $k/q=av$, and $N=\{\log\Gamma(q+k)-\log\Gamma(q)-k\psi(q)\}-\{\log\Gamma(1+k)+\gamma k\}$. Both brackets are nonnegative, at most $\frac12k^2\psi'(q)$ and $\frac12k^2\psi'(1)$, and $\psi'(q)\le q^{-2}+\pi^2/6$.

This has the form used in Theorem 10. What replaces a fixed knee shape is uniformity in $\rho$.

**Lemma 2 (uniform bounds).** Let $r_\rho=-\log G_\rho$. With constants independent of $\rho\in(0,1)$:

1. $r_\rho$ is convex and nonincreasing, $|r_\rho'|\le C(1+r_\rho)$, and $r_\rho(y)\ge c|y|-C$ for $y\le0$.
2. $|\partial_\rho r_\rho(y)|\le C(1+|y|)(1+r_\rho(y)^2)$ for $y\le0$.
3. $r_\rho$, $|r_\rho'|$ and $|\partial_\rho r_\rho|$ are at most $Ce^{-y/2}$ for $y\ge0$.
4. $|\partial_\sigma N|\le Ca^2\sigma$, $|\partial_\rho N|\le Ca^2\sigma^2$ and $|\partial_aN|\le Ca\sigma^2$ while $a\sigma\le1$.

*Proof.* Take $m=0$, $\sigma=1$, so $w=\rho$ and $v=1-\rho$.

*$\rho\le\frac12$.* Here $r=\frac1v\,\rho\log(1+e^{-(y-s)/\rho})$ with $s=v-\rho\{\psi(1+q)+\gamma\}$, which is $C^1$ in $\rho\in[0,\frac12]$. The function $\rho\log(1+e^{-x/\rho})$ has slope in $[-1,0]$ in $x$, and its derivative in $\rho$ is $g(|x|/\rho)$ with $g(t)=\log(1+e^{-t})+t/(1+e^t)\le\log 2$. So all derivatives are bounded by $C(1+r)$. They decay like $e^{-x/(2\rho)}\le e^{-x}$ to the right. Also $r\ge(s-y)/v$.

*$\rho\ge\frac12$.* Put $\eta=1/q\in[0,1]$ and $t=e^{-(y-s')/\rho}$ with $s'=\rho\{\log q-\psi(q)-\gamma\}$, which is $C^1$ in $\eta$ on $[0,1]$. Then $r=\eta^{-1}\log(1+\eta t)$, $\log(1+t)\le r\le t$, and $t\,\partial_tr=t/(1+\eta t)\le r$. At fixed $t$, $|\partial_\eta r|=\eta^{-2}\{\log(1+\eta t)-\eta t/(1+\eta t)\}$. It is at most $t^2/2\le Cr^2$ if $\eta t\le1$, and at most $r/\eta\le Cr^2$ otherwise. The dependence of $t$ on $\rho$ adds at most $C(1+|y|)r$. To the right $t\le Ce^{-y}$.

*Part 4.* With $\phi(x)=x-\log(1+x)$, $0\le\phi'(x)\le x$, the first bracket of $N$ is $\sum_{j\ge0}\phi(x_j)$, $x_j=k/(q+j)=a\sigma\,\rho(1-\rho)/\{\rho+j(1-\rho)\}$. The second is the same with $q=1$, where $x_j=a\sigma\rho/(1+j)$.
So $|\partial_\rho N|$ is at most the sum of $x_j|\partial_\rho x_j|$. Divided by $(a\sigma)^2$ the term $j=0$ is $O(1)$. For $j\ge1$ the terms are $O(\rho/j^2)$ if $\rho\le\frac12$, and $O(\epsilon/(1+j\epsilon)^3)$ if $\epsilon=1-\rho\le\frac12$. These sums are bounded in $\rho$. Since $x_j\propto a\sigma$, the derivatives in $\sigma$ and $a$ are at most $\sum x_j^2/\sigma$ and $\sum x_j^2/a$, and $\sum x_j^2=k^2\psi'(q)\le C(a\sigma)^2$. $\square$

**Lemma 3 (when GB2 looks exponential).** Let members of GB2, after changes of location and scale of $Z$, converge in law to a density $\alpha e^{-\alpha(x-m)}$ on $x>m$. Then $a\sigma=k(1+1/q)\to0$.

*Proof.* The law of $Z$ is log-concave, so all moments converge and the skewness tends to 2. Put $x_j=1/(k+j)$ and $y_j=1/(q+j)$. Then the skewness is $2(\sum x_j^3-\sum y_j^3)/(\sum x_j^2+\sum y_j^2)^{3/2}$. This is at most $2x_0/(\sum x_j^2+\sum y_j^2)^{1/2}$.
So $k^2(\sum_{j\ge1}x_j^2+\sum y_j^2)\to0$, which forces $k\to0$ and $k/q\to0$. $\square$

So "near this edge" means $k_0(1+1/q_0)\to0$, and this is exactly the set of truths whose logarithm looks like a shifted exponential.

## A finite cutoff

**Theorem 24 (GB2 knee, finite cutoff).** Let $D$ be the likelihood ratio statistic for all four parameters, with the supremum over the closed model. For every $\lambda<1$ and $q_*>0$ there is $C=C(\lambda,q_*)$ with
$$\limsup P(D>c)\le Ce^{-\lambda c/2}\quad\text{for all }c,$$
as $n\to\infty$ and $k_0\to0$ at any relative rates, for $q_0\in[q_*,\infty]$ that may vary with $n$. Every $D_\varphi$ is at most $D$.

At $q_0=\infty$ the truth is a transformed gamma. So $q_0\to\infty$ at any rate is included, and only $q_0\to0$ is not. That case is in [Theorem 36](#both-shapes-small).

**Special cases.** The transformed gamma (the face $v=0$) and the Burr ($q$ held at 1) are submodels of the closed GB2. If the truth lies in a submodel, its statistic is at most $D$. So Theorem 10 for these two families follows, and so does a finite cutoff for GB2 with $q$ held at any value.

### Proof

Use the coordinates $(a,\theta)$. By a change of location and scale the truth is $\theta_0=(0,w_0,v_0)$ with $w_0+v_0=1$. Since $q_0\ge q_*$, $w_0=\rho_0\ge\rho_*>0$. Put $\mu=na_0$, $b=\sqrt n(a/a_0-1)$ and $\delta=|m|+|w-w_0|+|v-v_0|$. Let $\ell$ be the log-likelihood relative to the truth. The steps are those of [Theorem 10](lost-knee.md#proof). We give what changes. Constants depend on $\lambda$ and $q_*$ only.

**Step 1. Far fits lose.** Fits with $|a/a_0-1|+a_0\delta>\eta$ have $\ell<0$ with probability tending to one. All members are log-concave, so the envelope and bracketing argument of Theorem 10 applies to the whole model, the lognormal and the mirrored limits included. It removes every fit at Hellinger distance at least $\varepsilon_0$ from the truth.
The full supremum may be taken over proper members, since these are dense. Suppose members with $|a/a_0-1|+a_0\delta>\eta$ converged to the truth, measured in units of $1/a_0$. Then $a\sigma\to0$ by Lemma 3. Write $Z=s+w(\log G_q-\log G_k)$ with independent gamma variables. Here $a(s+w\log G_q-m)=k\{\log G_q-\kappa(q)\}$ has mean $-\gamma k$ and variance $k^2\psi'(q)$, which tend to $0$, and $-k\log G_k$ tends in law to a unit exponential. So $a(Z-m)$ does too. By uniqueness of location and scale $a/a_0\to1$ and $a_0m\to0$, and then $a_0\sigma\to0$, a contradiction.

**Step 2. Geometry.** There are $A,c>0$, the same for all $\rho_0\in[\rho_*,1]$, with
$$\int_{|z|\le A(1+\delta)}(\sqrt{H_\theta}-\sqrt{H_{\theta_0}})^2dz\ge c\min(\delta,\delta^2).\tag{2}$$
Suppose not, along sequences $\theta_0\to\theta_0^*$ and $\theta$.

- *$\delta\to0$.* By Lemma 2, $\theta\mapsto\sqrt{H_\theta}$ is $C^1$ into $L^2$ on $w\ge\rho_*/2$, $v\ge0$, the derivative being dominated by $C(1+|y|)(1+r^2)e^{-r/2}$. This region is convex. So the quotient tends to a directional derivative at $\theta_0^*$, and it suffices that the three partial derivatives of $r$ are linearly independent.
  For $v>0$ use $(s,w,q)$ and $y=(z-s)/w$. A vanishing combination reads $(\alpha+\beta y)/(1+e^y)+\gamma'\log(1+e^{-y})=0$. As $y\to-\infty$ this gives $\alpha=0$ and $\beta=\gamma'$, and then $y=0$ gives $\gamma'=0$.
  For $v=0$ put $t=e^{-(z-s')/w}$. The derivatives in $m$, $w$ and $v$ are $t/w$, a combination of $t$ and $t\log t$, and $-t^2/(2w)$ plus a multiple of $t$. They are independent.
- *$\delta\to\infty$.* With $z=\delta x$, and along a subsequence, the two functions tend to $\sqrt{H_{\bar\theta}}$ and $1\{x>0\}$, where $\bar\theta=\lim\theta/\delta\ne0$. This uses $H_\theta(\delta x)=H_{\theta/\delta}(x)$ and Lemma 1. They differ by identification, so the integral is at least $c\delta$.
- *Between.* The integral over $|z|\le A$ is continuous in $(\theta,\theta_0)$ on a compact set, by Lemma 1, and increases with $A$ to a positive limit. So one $A$ serves all.

**Step 3. Hellinger distance.** For small $\eta$ and $k_0$
$$\mathcal H^2\ge c\{b^2/n+a_0\min(\delta,\delta^2)\}.\tag{3}$$
The proof of Theorem 10 applies with (1) in place of its density. For the index, $r_\theta(x/a_0)$ with $x\in[1,2]$ is at most $Ce^{-c/\{a_0(1+\delta)\}}$ by Lemma 2, part 3. What enters is the difference $(1+av)r_\theta-(1+a_0v_0)r_{\theta_0}$. For $\delta\le\delta_0$ the derivative bounds of Lemma 2 make it at most that factor times $C(\delta+|b|/\sqrt n)$. For $\delta>\delta_0$ its size alone is enough, as $e^{-c/t}$ is small against $t=a_0(1+\delta)$. For the knee, the factor in front of $\sqrt{H_\theta}$ is $e^{\{am+N-az\}/2}$, and the exponent is $1+av$ with $av\le Ca_0(1+\delta)$.
For $\delta\le\delta_0:=\rho_*/4$ the gradient in $\theta$ of $H^{(1+av)/2}-H^{1/2}$ is $O(a_0)$ times $(1+r)|\partial_\theta r|e^{-r/2}$, whose $L^2$ norm is bounded by Lemma 2.
By the inequality before (3) in Theorem 10, $(\int f^\lambda f_0^{1-\lambda})^n\le\exp[-c\{b^2+\mu\min(\delta,\delta^2)\}]$.

**Step 4. Near the truth: $\delta\le\delta_0/2$ and $\mu\ge\mu_1$, a large constant.** Use $\xi=(b,\sqrt\mu(\theta-\theta_0))\in\mathbb R^4$ and unit cubes $Q$, aligned so that none crosses $v=0$. Sobolev's inequality with exponent $6>4$, applied to $e^{\lambda\ell/6}$, gives $E\sup_Qe^{\lambda\ell}\le C\int_QE\,e^{\lambda\ell}(1+|\nabla_\xi\ell|^6)d\xi$. Let $p\propto f^\lambda f_0^{1-\lambda}$.

- *Moments.* One observation contributes $\mu^{-1/2}\{\psi+O(a_0)(1+a_0|z|)\}$ to the score for $\theta$, where $\psi=-(1+av)\partial_\theta r$. By Lemma 2, $|\psi|^6f^\lambda f_0^{1-\lambda}\le Ca_0(1+|y|)^6(1+r_\theta)^{12}e^{-\lambda r_\theta/2}$ on the left and decays to the right. So $E_p|\psi|^j\le Ca_0$ for $j\le6$. By Rosenthal's inequality the centred sum has sixth moment at most $C\mu^{-3}\{\mu+\mu^3\}\le C$.
- *Mean.* The score $S$ of one observation has mean zero under $f$, and $E_f|S|^2+E_p|S|^2\le C/n$. So $|E_pS|\le\int|S||p-f|\le Cn^{-1/2}\|\sqrt p-\sqrt f\|$. Here $f^{\lambda/2}f_0^{(1-\lambda)/2}$ lies between $\sqrt f$ and $\sqrt{f_0}$, so the norm is at most $C\|\sqrt f-\sqrt{f_0}\|\le Cn^{-1/2}|\xi|$, integrating the score along a segment. The sum of $n$ terms has mean at most $C|\xi|$.

Hence $E\sup_Qe^{\lambda\ell}\le C(1+|\xi|)^6e^{-c|\xi|^2}$, which has a bounded sum over the cubes.

**Step 5. The other near fits: $\delta>\delta_0/2$ or $\mu<\mu_1$.** Cut $(m,\sigma)$ in squares of side $1/\mu$ and, where $\delta$ is about $d$, cut $\rho\in[0,1]$ in intervals of length at most $1/\{\mu(1+d)\}$. For such a cell $B$ let $U_B=\sup_BH_\theta$ and bound $f$ by
$$e^{C/n}\,a\,e^{am_B+N(a,\theta_B)-az}\,U_B(z)^{1+av_-},$$
with $\theta_B\in B$ fixed and $v_-$ the smallest $v$ in $B$. By Lemma 2, part 4, $am+N$ varies by at most $C/n$ over $B$.

- *The bound costs a constant.* Let $I$ be the interval for $\rho$. The function $G_I=\sup_{\rho\in I}G_\rho$ is increasing. So $U_B$ is attained at the smallest $m$ and, on each side of it, at an extreme $\sigma$, as in Theorem 10. This costs $C/\mu$ in $\int|U_B^\varepsilon-G_I^\varepsilon((z-m)/\sigma)|dz$.
  Next $\sigma\int|G_I^\varepsilon-G_\rho^\varepsilon|dy\le\sigma|I|\int\sup_\rho\varepsilon|\partial_\rho r_\rho|e^{-\varepsilon r_\rho}dy\le C_\varepsilon/\mu$, by Lemma 2. Uniformity over all $\rho\in(0,1)$ matters here, since the fitted $q$ may be anywhere. The variation of $v$ over $B$ is $O(1/\mu)$ and changes the exponent by $O(1/n)$.
  So the $n$-th power of $\int(\cdot)^\lambda f_0^{1-\lambda}$ is at most $C\exp[-c\{b^2+\mu\min(\delta,\delta^2)\}]$.
- *The index* is handled as before. The new terms in the derivative, from $\partial_aN$ and $v_-\log U_B$, are at most $C\sqrt n\,a_0(1+\delta)$.
- *Counting.* In the cells with $j\le\mu\delta<j+1$ there are at most $C(1+\mu+j)$ choices of $\sigma$ and as many of $\rho$. Given both, $|m|$ is fixed up to $C/\mu$, which leaves boundedly many $m$. So these cells number at most $C(1+\mu+j)^2$. If $\mu\ge\mu_1$ then $\delta>\delta_0/2$, and $\mu\le C(j+1)$. If $\mu<\mu_1$ then $\mu$ is bounded. So there are at most $C(j+1)^2$, while $\mu\min(\delta,\delta^2)\ge cj$ for $j\ge1$. The sum
$$\sum_{b\in\mathbb Z}\sum_{j\ge0}(j+1)^2(2+|b|+j)e^{-c(b^2+j)}$$
is finite. Markov's inequality finishes the proof. A truth with $\sigma_0=0$ is a limit at fixed $n$, as in Theorem 10. $\square$

**The conditions named at the end of Theorem 10's proof.** Inequality (1) there is (2) here. It holds uniformly for $q_0\ge q_*$ and fails at $q_0\to0$, where [(8)](#both-shapes-small) replaces it. Condition 3 is Lemma 3, with no restriction on $q$. The moment bound needs $q_0\ge q_*$. The bracketing bound holds for all $q$.

**A shorter route.** The referee notes that [Theorem 13](finiteness.md#the-theorem) gives more: a bound for all $n\ge n_1$ instead of a limit superior. Its condition (F$_\lambda$) holds for the whole GB2 because the densities are log-concave. Condition (N) should follow from (3) and the cell bounds in Step 5, by the two cases in the last part of [Corollary 1](finiteness.md#three-families-over-their-whole-space). [Theorem 36](#both-shapes-small) carries this out, for all truths.

## The limit law

Let $0<\mu<\infty$, and let $u_i$ be Poisson points with intensity $\mu e^{-r_{\theta_0}(u)}$, in units with $\sigma_0=1$. Put
$$L_\mu(\theta)=\mu(m-m_0)-\sum_i\{r_\theta(u_i)-r_{\theta_0}(u_i)\}.$$
In the original coordinates this is $\mu\{s+\kappa(q)w\}-q\sum_i\log(1+e^{-(u_i-s)/w})$ up to a constant. For $\mu=0$ let $U_i$ be Poisson points with rate 1 on $(0,\infty)$ and $L_0(\theta)=m-\sum_ir_\theta(U_i)$. For a closed null $F$ in the coordinates $\theta$ write
$$\Lambda^F_\mu=2\{\sup L_\mu-\sup_FL_\mu\},$$
with the suprema over the closure in Lemma 1.

**Theorem 25 (GB2 knee, limit law).** Let $n\to\infty$, $k_0\to0$ and $q_0\to\bar q\in(0,\infty]$, and let $n a_0\sigma_0=nk_0(1+1/q_0)\to\mu$.

1. *$0<\mu<\infty$.* The statistics for the scale, the power, $q$, and all three together tend jointly to $\Lambda^F_\mu$ for the closed nulls $s=s_0$, $w=w_0$, $w=q_0v$ and $\theta=\theta_0$. For the scale let $\bar q<\infty$. The statistic for $k$ has the same limit as the one for the power.
2. *$\mu=0$.* The same holds with $L_0$ and the nulls $s=0$, $w=0$, $w=\bar qv$ and $\theta=0$, again with $\bar q<\infty$ for the scale. Each of the first three statistics is at most $2(\sup L_0-U_{(1)})$ in the limit, for the scale also when $\bar q=\infty$.
3. *$\mu=\infty$ and $\bar q<\infty$.* The limits are $\chi^2_1$ for each of scale, power, $q$ and $k$, and $\chi^2_3$ for the three together.
4. For all $\mu$ (with $\bar q<\infty$ if $\mu=\infty$) the statistic for the index $a$ tends to $\chi^2_1$ and the one for all four parameters to $\Lambda^{\{\theta_0\}}_\mu+\chi^2_1$, with independent terms.

**Consequences.**

- Near this edge, with $q_0$ in a compact subset of $(0,\infty)$, any cutoff above the supremum over $(\mu,q_0)$ of the 95 percent quantiles of $\Lambda_\mu^F$ is valid, and none below it is. The argument is that of the corollary to Theorem 11. By Theorem 24 this supremum is finite.
- The cutoff is at least $3.84$ for each coefficient, at least $7.81$ for the three together and at least $9.49$ for all four parameters, from part 3.

### Proof

*$0<\mu<\infty$.* Follow Theorem 11. The sum in Step 5 above over $|b|>K$ or $\mu\delta>K$ tends to $0$ as $K\to\infty$, so all suprema are reached in the compact set $\mathcal K=\{|b|\le K,\mu\delta\le K\}$. The observations below $T$ and the $u_i$ can be coupled to agree with probability tending to one. Beyond $T$ the sums of $r_\theta$ are at most $C_K\mu/T$ in mean, uniformly on $\mathcal K$, by Lemma 2, part 3.
By (1), with $G_n=n^{-1/2}\sum(1-a_0z_i)$,
$$\ell=\Bigl(bG_n-\frac{b^2}2\Bigr)+L_\mu(\theta)+o_P(1)\tag{4}$$
uniformly on $\mathcal K$ where $\ell\ge-1$ or $L_\mu\ge-1$. Indeed $n(am-a_0m_0)=\mu(m-m_0)+O(n^{-1/2})$, $n|N|\le Cna_0^2\to0$, and the factor $1+av$ changes the sum by $O(a_0)\sum r_\theta(z_i)$, where the sum is $O_P(1)$ in that region. $G_n$ tends to a normal variable independent of the $u_i$ as before.

The nulls for the scale, the power, $q$ and all three are the same sets of $\theta$ for the sample and for the limit, and contain the truth. So (4) gives the suprema over them without any continuity argument when $q_0$ is fixed. When $q_0$ varies, the sets move and converge, the intensities converge in $L^1$, and the suprema converge: $L_\mu$ is upper semicontinuous on the closure, and it is continuous except at a wall placed exactly on a point $u_i$. Such a wall is approached by walls just to its left.

If $k$ is held then $w=k_0/a=w_0/(1+b/\sqrt n)$, which tends to $w_0>0$ uniformly in $|b|\le K$. On $w\ge w_0/2$ the function $L_\mu$ is uniformly continuous on compacts. So the null supremum is that for $w=w_0$ up to $o_P(1)$.

*$\mu=0$.* Use the scale of the smallest observation, $U=\mu_nu$. The truth is then a knee of size $\mu_n\to0$ and tends to a wall at $0$. The nulls for the scale and for $q$ do not change under a change of scale. The null for the power becomes $w=\mu_nw_0\to0$. The function $L_0$ is upper semicontinuous on the closure, since $\theta\mapsto r_\theta(u)$ is continuous except at the wall with $m=u$, where its value $0$ is the smallest possible.
This bounds the null supremum above. Below, approximate a one-sided exponential knee directly and a wall at $U_{(1)}$ by one at $U_{(1)}-\varepsilon$. Each of the three nulls contains all walls at $m\ge0$, and the wall at $U_{(1)}$ has $L_0=U_{(1)}$.
If $q_0\to\infty$ the true wall lies $\mu_n\rho_0\kappa(q_0)$ above the scale. This can have any limit, so the scale null need not be $s=0$. But it still contains all walls at $m\ge0$, which gives the bound.

*$\mu=\infty$.* Step 5 excludes $\delta>\delta_0/2$ and Step 4 gives $\xi=O_P(1)$ for all maximizers. By Lemma 2 the map $\theta\mapsto\sqrt{H_\theta}$ is $C^1$ in $L^2$ near the truth, so Le Cam's expansion holds as in Theorem 11, with information $1$ for $b$ and $J_0=\int\partial_\theta r\,\partial_\theta r^\top e^{-r}du$ for $\sqrt\mu(\theta-\theta_0)$, and no cross term. The Sobolev bound in $W^{1,6}$ makes it uniform on compacts.
$J_0$ is nonsingular by Step 2. For $\bar q<\infty$ the truth is inside the closure and $s$, $w$ and $q$ are smooth functions of $\theta$ with nonzero gradients. So the local nulls are hyperplanes. For $k=aw$ the term from $a$ is of lower order on this scale. $\square$

## Every function of the parameters

Written 2027-01-02. Reviewed once by an independent AI agent, corrections included. The argument of [Theorem 33](lost-knee.md#every-function-of-the-parameters) carries over. Write $\theta=(m,w,v)$ and let $na_0\sigma_0=nk_0(1+1/q_0)\to\mu$.

**Theorem 34 (GB2 knee type).** Let $n\to\infty$, $k_0\to0$ and $q_0\in[q_*,\infty]$ with $w_0/\sigma_0\to\rho$. Truths with $\sigma_0=0$ are allowed and have $\mu=0$. Then (H1) to (H3) of [Theorem 27](interest.md#any-function-one-limit-per-family) hold with $\delta=\sqrt n\log(a/a_0)$, and every closed set is visible. The limits are $G\delta-\frac12\delta^2$ plus an independent term:

1. *$\mu<\infty$.* In $\vartheta=na_0(m-m_0,w,v)\in\mathbb R\times[0,\infty)^2$ it is $L(\vartheta)-L(\vartheta_o)$. Here $L(\vartheta)=\vartheta_1-\sum_ir_\vartheta(U_i)$ and $\vartheta_o=\mu(0,\rho,1-\rho)$, with Poisson points of intensity $e^{-r_{\vartheta_o}}$.
2. *$\mu=\infty$.* In $h=\sqrt{na_0\sigma_0}\,(\theta-\theta_0)/\sigma_0$ it is $\Delta\cdot h-\frac12h^\top J_0h$, on $\mathbb R^3$ if $\sqrt{na_0\sigma_0}\,v_0/\sigma_0\to\infty$, and otherwise on $\{h_3\ge-d\}$ with $d$ the limit.

*Proof.* *$\mu<\infty$.* The expansion (4) holds with any constant $-K$ in place of $-1$. So the truncated functions converge uniformly on compact sets, as in (5) of Theorem 33. By the proof of Theorem 25, $\theta\mapsto r_\theta(u)$ is continuous except at the wall with $m=u$, where its value $0$ is the smallest. So the limit is upper semicontinuous and jumps only at $(\delta,U_{(1)},0,0)$, and $U_{(1)}$ has a density. This gives (H1) and (H2) at every fixed point, those with $w=0$, $v=0$ or both included. (H3) is Steps 1 and 5 of Theorem 24. For visibility split into $w+v>0$, where $\ell$ is continuous by Lemma 2, and $w=v=0$, with one wall. Truths with $\sigma_0=0$ are limits at fixed $n$ as before.
*$\mu=\infty$.* Step 2 of Theorem 24 shows that $\theta\mapsto\sqrt{H_\theta}$ is $C^1$ into $L^2$ up to $v=0$, on a convex set, and that $J_0$ is nonsingular there. The Sobolev bound uses cubes that do not cross $v=0$. So the expansion in Theorem 25 holds on the half-space as well. $\square$

- *A face at infinity.* So the case $\mu=\infty$, $q_0\to\infty$ is settled. Holding the scale, $m-\kappa(q)w$ is constant with $\kappa(q)=\log(w/v)+O(1)$. So $v=v_0\exp\{O(\log q_0/\sqrt{na_0\sigma_0})\}$. If the exponent is bounded, $h_3$ changes by $O(q_0^{-1}\log q_0)$. Otherwise $\sqrt{na_0\sigma_0}=O(\log q_0)$ and $h_3\le q_0^{-1+o(1)}\log q_0$. Both tend to $0$. Holding $q$ gives $h_3=0$ too. These nulls are parallel to the face, so $3.84$ is enough there. Holding the power or $k$ gives the plane $h_2=0$, and at most $4.23$.
- *Quantiles and tail probabilities.* A fixed quantile gives $\delta=0$ and $\chi^2_1$ for every $\mu$. For $P(X>x_0)$ with $\zeta=\lim na_0(z_0-m_0)$ in $\mathbb R$ and $\mu<\infty$ the null is $\int_{-\infty}^\zeta H_\vartheta=\int_{-\infty}^\zeta H_{\vartheta_o}$, if this is positive. For $\zeta=\infty$ it is $\vartheta_1=c\,\delta$ with $c=\lim\sqrt n\,a_0(z_0-m_0)$, since $H$ has mean $m$. For $\mu=0$ and $\zeta\in(-\infty,0]$ it is the set of walls $w=v=0$, $\vartheta_1\ge\zeta$, as in Theorem 33. The nulls for $\zeta\to-\infty$ are not worked out.
- *All four coefficients* have the law $\Lambda^{\{\theta_0\}}_\mu+\chi^2_1$, whose cutoff is valid for every function near this edge.

## Both shapes small

Written 2027-01-02. Not yet reviewed. Simulations: `check_gb2_knee.py --both`.

**Answer.** All truths of the GB2 are now covered. The full statistic has a finite cutoff over the whole family, and (H1) to (H3) of [Theorem 27](interest.md#any-function-one-limit-per-family) hold along a subsequence of every sequence of truths. When both shapes vanish, $\log X$ looks like an asymmetric Laplace variable whose kink is rounded on the width $w$. The width is learned at the rate $n^{-1/3}$, and $w=0$ is not an ordinary face. The limit there is a Gaussian shift along a curve. It costs little: the largest quantile for the width is about $3.94$.

**Notation.** Let $a=k/w$ and $b=q/w=1/v$ be the two rates of $Z$ and $x=z-s$. With $g(u)=\log(1+e^{-u})$ and $\Phi_w(x)=w\,g(|x|/w)$, $\Phi_0=0$, the density is exactly
$$\log f=\log\frac{ab}{a+b}+B-ax_+-bx_--(a+b)\Phi_w(x),\qquad B=\log\frac{\Gamma(1+k+q)}{\Gamma(1+k)\Gamma(1+q)}.\tag{5}$$
Here $0\le B\le\frac{\pi^2}6kq$, since $\partial_k\partial_qB=\psi'(1+k+q)$. So $f$ is a Laplace density with rates $a,b$, times a rounding of its kink. By reflection let $k_0\le q_0$, and choose units with $b_0=1$, $s_0=0$. Then $a_0=k_0/q_0\in(0,1]$ and $w_0=q_0$. Put
$$\nu_n=na_0(1+a_0),\qquad\tau_n=\nu_nw_0^3=n\,k_0q_0(k_0+q_0).$$
Up to constants, $\nu_n$ is the expected number of observations on the lighter side of the kink, $\nu_nw_0$ the number in the kink itself, and $\tau_n$ the information about its width.

**The curve.** $\Phi_{\alpha w}(\alpha x)=\alpha\Phi_w(x)$, so $\|\Phi_w\|^2=c_0w^3$ and $\|\partial_w\Phi_w\|^2=c_1w$ in $L^2(\mathbb R)$, with $c_0=\frac12\zeta(3)=.601$ and $c_1=1.518$. Moreover
$$c\,(w^{3/2}-w'^{3/2})^2\le\|\Phi_w-\Phi_{w'}\|^2\le C(w^{3/2}-w'^{3/2})^2 .\tag{6}$$
The quotient depends on $w/w'$ only. It is continuous and positive, with the limits $c_0$ at $0$ and $\infty$ and $\frac49c_1$ at $1$.

**Lemma 4 (geometry).** Let $\theta=(m,w,v)$ and $\delta=|m-m_0|+|w-w_0|+|v-1|$. For a small $\delta_0$ let $d^2=(m-m_0)^2+(v-1)^2+(w^{3/2}-w_0^{3/2})^2$ if $\delta\le\delta_0$, and $d^2=\delta$ otherwise. There are $\varepsilon,\eta,c>0$ such that for all truths with $k_0\le q_0\le\varepsilon$ and all members $p$ with $h(p,p_0)\le\eta$
$$h(p,p_0)^2\ge c\,\{\log^2(a/a_0)+a_0d^2\}.\tag{7}$$

*Proof.* Otherwise there are truths with $w_0\to0$, $a_0\to a_*\in[0,1]$, and members with $h\to0$ for which the quotient of the two sides tends to $0$. For small $\delta$ one may replace $m$ by $s$. Indeed $m+v-s=O(w^2)$, and its change is at most $C(|w^2-w_0^2|+w_0^2|v-1|)=o(d)$.

*$a_*>0$.* All members are log-concave in $Z$, so $p$ tends to the Laplace law with rates $(a_*,1)$. Limits with a shape bounded away from $0$ are smooth or exponential. So both shapes of $p$ tend to $0$, and $(a,b,s,w)\to(a_*,1,0,0)$. Let $e$ be the change in $(a,b,s)$. By (5), $\log(p/p_0)$ is the change of a Laplace density, which is differentiable in quadratic mean with nonsingular information, minus $(a+b)(\Phi_w-\Phi_{w_0})(x)$, plus a rest with $L^2(p_0)$ norm $o(d)+o(|e|)$. For the rest use $\|\Phi_{w_0}(\cdot-s)-\Phi_{w_0}\|^2\le Cs^2(w_0+|s|)$ and $|w^2-w_0^2|\le C(w+w_0)^{1/2}|w^{3/2}-w_0^{3/2}|$. The kink term has the norm in (6) and lives on a stretch of length of order $w+w_0\to0$. So its correlation with the other scores tends to $0$, and $h^2\ge c(|e|^2+d^2)$.

*$a_*=0$.* By Lemma 3 and Step 1 of Theorem 24 $a/a_0\to1$ and $a_0\delta\to0$. The same argument for the knees alone, where $\log H_\theta=-\{x_-+\Phi_w(x)\}/v$, gives
$$\int_{|z|\le A(1+\delta)}(\sqrt{H_\theta}-\sqrt{H_{\theta_0}})^2dz\ge c\,d^2\tag{8}$$
as $\delta\to0$. The scores $1\{x<0\}$ and $x_-$ of $s$ and $v$ are independent. For $\delta$ bounded below, (8) follows as in Step 2 of Theorem 24, by Lemma 1. Now repeat Step 3 there with $d^2$ in place of $\min(\delta,\delta^2)$. For $\delta\le\delta_0$ the errors have to be small against $d$ and not only against $\delta$, which is larger. They are: the far part of the knee changes with $w$ by at most $Ce^{-c/a_0}|w-w_0|(w+w_0)^{1/2}$, $N$ by $Ca_0^2|w^2-w_0^2|$, and $H^{av/2}$ by $Ca_0d$ in $L^2$, by (6). $\square$

**Theorem 35 (large shapes are regular).** Let $Z$ have its mode at $m$ and $-(\log f)''=\sigma^{-2}$ there, and put $y=(z-m)/\sigma$, $Q=-\log f+\text{const}$ with $Q=0$ at the mode. Then
$$Q''=1+\varsigma\,Q'-\varkappa\,Q'^2,\quad Q'(0)=0,\qquad\varsigma=\frac{k-q}{\sqrt{kq(k+q)}},\quad\varkappa=\frac1{k+q}.\tag{9}$$
The map $(k,q)\mapsto(\varsigma,\varkappa)$ is a homeomorphism of $(0,\infty]^2$ onto $\mathbb R\times[0,\infty)$, with the gamma edges and the lognormal on $\varkappa=0$. Along truths whose shapes converge in $(0,\infty]^2$, (A1) to (A3) of [Theorem 30](recipe.md#the-regular-type) hold in $(m,\sigma,\varsigma,\varkappa)$. The type is $\mathbb R^4$, or a half-space at $\varkappa=0$.

*Proof.* With $\pi=q/(k+q)$, $Q$ is a multiple of $\log(1-\pi+\pi e^t)-\pi t$. Its derivative $M$ satisfies $M'=\pi(1-\pi)+(1-2\pi)M-M^2$, which gives (9) after scaling. For the inverse, $\pi(1-\pi)=\varkappa/(\varsigma^2+4\varkappa)$.

*(A1).* Let $E=Q'$ and $y>0$; $y<0$ is the same with $-\varsigma$. By (9) $E''=(\varsigma-2\varkappa E)E'$. So $\log E'$ is concave and $E'\ge\min\{1,E'(y)\}$ on $[0,y]$. Differentiate (9) in $\varsigma$ and $\varkappa$ and use $E'$ as the integrating factor:
$$\partial_\varsigma E=E'\int_0^y\frac E{E'},\qquad\partial_\varkappa E=-E'\int_0^y\frac{E^2}{E'}.$$
Both are at most $Cy(1+E)^3$, as $E'\le1+|\varsigma|E$. This also gives $E\le1+(1+|\varsigma|)Q$. Since $E$ increases and $E(1)$ is bounded below on compact sets, $Q\ge c|y|-C$. So the scores are at most $C(1+|y|)^2(1+Q)^3$, and times $e^{-Q/2}$ they have a common square integrable envelope near each parameter, $\varkappa=0$ included.

*(A2).* Near $y=0$ the derivatives of $Q$ in $m,\sigma,\varsigma,\varkappa$ start with the powers $y,y^2,y^3,y^4$, the last two with $y^3/6$ and $-y^4/12$. So they and the constant are independent at every $(\varsigma,\varkappa)$.

*(A3).* All members are log-concave. By (9) the Taylor coefficients of $Q$ identify $(\varsigma,\varkappa)$. If a shape tends to $0$ the limits are exponential or Laplace laws, which are not in this set. Use [Lemma 2](recipe.md#the-regular-type). $\square$

This proves the limit experiment that [the lognormal chapter](gb2.md) assumes. There $h=\varsigma^2+4\varkappa$.

**Theorem 36 (finite cutoff for the whole GB2).** For every $\lambda<1$ there are $C,n_1$ with $P(D>c)\le Ce^{-\lambda c/2}$ for all $c$, all $n\ge n_1$ and **all** truths. So every function of the four parameters has a finite uniform cutoff. The same holds for every submodel, such as the beta prime, the Burr, the Lomax and the transformed gamma.

*Proof.* Use [Theorem 13](finiteness.md#the-theorem). (F$_\lambda$) is Lemma 1 there. For (N) let $k_0\le q_0$ and take $\varepsilon$ from Lemma 4, then $k_1$ small given $\varepsilon$.

*$q_0>\varepsilon$, $k_0>k_1$.* The shapes are compact, so Theorem 35 gives the conditions of Lemma 3 of that chapter.

*The other truths.* If $q_0>\varepsilon$ and $k_0\le k_1$, then (7) holds with $d^2=\min(\delta,\delta^2)$ and $\sigma_0=1$, by (3). So it holds for all truths that are left. Consider $B(p_0,\varrho)$ and brackets of size $u\le\varrho$. Cut $\log a$ in intervals of length $cu$; by (7) there are at most $C\varrho/u$.

- *$\varrho^2\le c'a_0$.* Then $\delta\le\delta_0$ in the ball. Cut $s$, $v$ and $w^{3/2}$ in intervals of length $cu/\sqrt{a_0}$. This makes at most $C(\varrho/u)^3$ cells. By (5) $f$ depends on $w$ only through $B$ and the factor $e^{-(a+b)\Phi_w}$, which decreases in $w$. So the smallest $w$ gives a bound, and by (6) it costs $Ca_0u^2/a_0$ in $h^2$. The other coordinates have square integrable scores, of norm $C\sqrt{a_0}$ for $s$ and $v$. For $q_0>\varepsilon$ use Lemma 2 and cut $(m,w,v)$.
- *$\varrho^2>c'a_0$.* Then $1+\delta\le C\varrho^2/a_0$. Cut as in Step 5 of Theorem 24 with $\epsilon=cu^2/a_0$ in place of $1/\mu$: $(m,\sigma)$ in squares of side $\epsilon$, and $\rho$ in intervals of length $\epsilon a_0/\varrho^2$. Lemma 2 holds for all $\rho\in(0,1)$, so the bound there costs $Ca_0\epsilon\le Cu^2$. There are at most $C(\varrho/u)^6$ cells.

So (N) holds with $d=7$. Truths in the closure, and then submodels, follow as in [Corollary 1](finiteness.md#three-families-over-their-whole-space). $\square$

**Lemma 5 ((H3) from brackets).** Under (N) and (F$_\lambda$), for every $\epsilon>0$ there is $J$ with $\limsup_n\sup_{p_0}P_0(\ell_n\ge0\text{ for some }p\text{ with }\sqrt n\,h(p,p_0)>J)\le\epsilon$, if the integrals in (F$_\lambda$) stay below some $1-\eta'$.
*Proof.* In the proof of Theorem 13 the near fits with $j\le\sqrt n\,h<j+1$ add at most $C(j+1)^Ce^{-cj^2}$ to the bound on $E\sup(p/p_0)^\lambda$, and the far ones at most $A(1-\eta')^{n-n_1}$. Sum over $j\ge J$ and use Markov's inequality. In Lemma 1 there the integrals can be kept below $1-\eta'$ by taking the compact set larger. $\square$

**Theorem 37 (both shapes small).** Let $n\to\infty$, $k_0\le q_0\to0$, $k_0/q_0\to r\in[0,1]$, $\nu_n\to\nu$ and $\tau_n\to\tau$. Then (H1) to (H3) hold and every closed set is visible. The limits are:

1. *$\nu<\infty$* (so $r=\tau=0$). That of Theorem 34, part 1, with $\mu=\nu$ and $\rho=0$: the true knee is a one-sided exponential.
2. *$\nu=\infty$, $\tau<\infty$.* Use $h=(\sqrt n\log(a/a_0),\sqrt{\nu_n}\,s,\sqrt{\nu_n}\log b)\in\mathbb R^3$ and $t=\nu_n^{1/3}w\ge0$, with true value $t_0=\tau^{1/3}$. Then
$$\ell(h,t)=\Delta\cdot h-\tfrac12h^\top J_rh+W(\Phi_t-\Phi_{t_0})-\tfrac12\|\Phi_t-\Phi_{t_0}\|^2 .\tag{10}$$
Here $W$ is Gaussian white noise on $\mathbb R$, independent of $\Delta\sim N(0,J_r)$, and $J_r$ is nonsingular.
3. *$\tau=\infty$.* With $h$ and $y=\sqrt{\tau_n}\,(w/w_0-1)$: $\ell=\Delta\cdot h-\frac12h^\top J_rh+\Delta'y-\frac12c_1y^2$ on $\mathbb R^4$, with independent $\Delta'\sim N(0,c_1)$.

*Proof.* *(H3).* By Lemma 5 and Theorem 36 it is enough that $\sqrt n\,h(p,p_0)\le J$ confines $p$ to a compact set. By (7) $n\log^2(a/a_0)$ and $na_0d^2$ are bounded. If $\nu<\infty$ then $na_0\delta$ is bounded. If $\nu=\infty$ then $\delta\to0$, so $h$ and $\nu_n^{1/2}(w^{3/2}-w_0^{3/2})=t^{3/2}-t_0^{3/2}$ are bounded. In part 3 the latter is $\sqrt{\tau_n}\{(w/w_0)^{3/2}-1\}$.

*Part 1.* The proof of Theorem 34 for $\mu<\infty$ uses $q_0\ge q_*$ only for (H3). The coupling, Lemma 2 and the bound on $N$ hold for all $\rho$, and $r_\theta(u)$ is continuous at $w=0<v$.

*Parts 2 and 3.* Let $D=\log(f/f_0)$ for one observation, and let the coordinates be bounded. By (5)
$$D=\{\text{linear in }h\}-(1+a_0)\{\Phi_w(z)-\Phi_{w_0}(z)\}+R,\qquad nE_0R^2\to0 .$$
The parts of $nE_0R^2$ are: $\nu_ns^2(w+w_0+|s|)$ from moving the kink, $w^3+w_0^3$ from changing $a+b$ in front of $\Phi_w$, and $na_0^2(w^2-w_0^2)^2$ from $B$. Each tends to $0$, since $w=O(\nu_n^{-1/3})$ in part 2, and $|w-w_0|=O(w_0\tau_n^{-1/2})$ with $w_0\to0$ in part 3.
The density near the kink is $a_0/(1+a_0)$ up to a factor $1+o(1)$. So $n(1+a_0)^2E_0$ of the product of two kink terms tends to $\langle\Phi_t-\Phi_{t_0},\Phi_{t'}-\Phi_{t_0}\rangle$, respectively $c_1yy'$. A kink term and a linear one have a product of order $\nu_n\cdot\nu_n^{-1/2}\cdot w^2\to0$, respectively $\sqrt{\nu_n}\,w_0^2/\sqrt{\tau_n}=\sqrt{w_0}\to0$.
Also $nE_0|D|^3e^{|D|}\to0$. As $E_0e^D=1$, this gives $nE_0D=-\frac n2E_0D^2+o(1)$, and the central limit theorem gives the finite-dimensional laws. By Rosenthal's inequality the sixth moment of an increment of the centred sum is at most $C|\Delta(h,t)|^6$. Six exceeds the dimension four, so the convergence is uniform on compact sets by Kolmogorov's criterion. The limit is continuous. $\square$

- *What the curve means.* The guess that $w^{3/2}$ is the right coordinate is correct for distances, by (6). But the limit is not Gaussian in it. $\Phi_t$ turns as $t$ grows, so near $\tau=0$ the model is a curve that starts at the truth and not a half-line. It straightens as $\tau\to\infty$.
- *Coefficients for $\nu=\infty$.* Holding the power, $k$ or $q$ gives $t=t_0$, as $a$ and $b$ are learned faster than $w$. So $D_w\Rightarrow\Lambda_\tau=2\sup_t\{W(\Phi_t-\Phi_{t_0})-\frac12\|\Phi_t-\Phi_{t_0}\|^2\}$. Holding the scale, the index or a fixed quantile gives a plane that contains all $t$, hence $\chi^2_1$: the width moves a quantile by $O(w^2+w_0|w-w_0|)=o(n^{-1/2})$. All four give $\chi^2_3+\Lambda_\tau$, with independent terms.
- *Coefficients for $\nu<\infty$.* The power, $k$ and $q$ give $w=0$, an exact Laplace kink. The scale gives $s=0$.

**Theorem 38 (the GB2 is complete).** Every sequence of GB2 truths has a subsequence under one of these types, after reflection if needed. So [Theorem 29](recipe.md#gluing) gives $c^*(\varphi)$ for every function $\varphi$.

| $k_0\le q_0$ | Near law of $\log X$ | Type |
|---|---|---|
| both in $(0,\infty)$ | GB2 | regular, $\mathbb R^4$: Theorem 35 |
| $k_0\to k_*\in(0,\infty)$, $q_0\to\infty$ | transformed gamma, or inverse | regular, half-space $\varkappa\ge0$: Theorem 35 |
| both to $\infty$ | normal | the same |
| $k_0\to0$, $q_0\to q_*\in(0,\infty]$ | exponential | Theorem 34, $\mu\in[0,\infty]$, $\rho>0$ |
| both to $0$, $k_0/q_0\to0$, $nk_0/q_0$ bounded | exponential | Theorem 37, part 1 |
| both to $0$, $nk_0/q_0\to\infty$ | Laplace, or exponential if $k_0/q_0\to0$ | Theorem 37, part 2 or 3 |

*Proof.* $[0,\infty]^2$, $r$, $\nu$, $\tau$ and $\mu$ range over compact sets. Truths with $w_0=0$ or $\sigma_0=0$ are limits at fixed $n$ and belong to $\tau=0$ or $\mu=0$. $\square$

With the power known, as in the beta prime, part 3 of Theorem 29 applies with $t=t_0$, or $w=0$ if $\nu<\infty$. That is the double Pareto limit of the [survey](survey.md).

**Numbers.** The 95 percent quantiles, with standard errors about $.02$ for the first table and $.05$ to $.25$ for the second.

| $\tau$ | 0 | 1 | 2 | 4 | 6 | 8 | 11 | 16 | 40 | $\infty$ |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| width, power, $k$, $q$ | 2.81 | 3.08 | 3.43 | 3.79 | 3.93 | 3.94 | 3.92 | 3.88 | 3.86 | 3.84 |
| all four | 8.83 | 9.15 | 9.26 | 9.40 | 9.49 | 9.51 | 9.50 | 9.53 | 9.50 | 9.49 |

| $\nu=\lim nk_0/q_0$ | .3 | 1 | 2 | 3 | 4 | 6 | 8 | 12 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| scale | 1.7 | 3.2 | 4.4 | 5.4 | 5.9 | 5.9 | 6.3 | 4.8 |
| power, $k$, $q$ | .0 | .0 | .4 | .7 | 1.0 | 1.5 | 1.8 | 2.5 |
| all four | 8.2 | 9.1 | 9.6 | 9.7 | 9.9 | 10.2 | 10.5 | 9.9 |

So $3.84$ is not quite enough for the power and the shapes near this edge. Its largest size is about $5.3$ percent, at $\tau\approx8$. The scale is the hard one, when $k_0/q_0\to0$ with a handful of observations left of the kink. Full fits with 2000 samples give for the width and all four $3.5$ (.14) and $9.6$ (.2) at $n=250$, $k_0=q_0=.2$, and $3.7$ (.10) and $9.4$ (.2) at $n=2000$, $k_0=q_0=.1$. Both have $\tau=4$, where the limits are $3.79$ and $9.40$. Only the worst value on each grid was looked for, so none of these numbers is a proved cutoff.

## Simulation

Small runs of the limit law, maximized over the whole closure: 2000 samples per cell. Size in percent of $3.84$ and the 95 percent quantile. The standard error is about $.5$ for a size of 5 percent and $.2$ for a quantile. The theorem's $\mu$ is $nk_0(1+1/q_0)$. The referee's separate optimizer confirms the cells it ran. With 6000 samples it gives $3.99$, $4.51$, $1.77$ and $8.48$ at $nk_0=4$, $q_0=1$, and its full fits at $n=1000$ give $3.94$, $4.55$, $1.81$ and $8.67$.

| $nk_0$ | $q_0$ | Scale: 3.84 | quantile | Power: 3.84 | quantile | Shape $q$: 3.84 | quantile | All three: quantile |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 0 | any | .0 | .00 | .0 | .00 | .0 | .00 | 6.1 |
| .4 | .1 | 14.7 | 5.5 | .4 | 1.6 | .3 | 1.1 | 8.1 |
| 1 | .3 | 14.3 | 5.4 | .3 | 2.6 | .1 | 1.1 | 7.6 |
| 3 | .3 | 8.3 | 5.1 | 1.8 | 2.8 | .9 | 2.3 | 8.5 |
| 2 | 1 | 2.3 | 3.4 | 6.2 | 4.0 | .0 | 1.2 | 7.7 |
| 4 | 1 | 4.7 | 3.7 | 7.5 | 4.4 | .1 | 1.7 | 8.6 |
| 12 | 1 | 2.5 | 3.1 | 3.4 | 3.4 | 1.5 | 2.9 | 7.8 |
| 4 | 5 | .1 | 1.2 | 18.2 | 5.8 | .1 | 1.2 | 8.1 |
| 8 | 50 | .4 | 1.8 | 16.0 | 6.8 | .4 | 1.8 | 8.6 |

**Full fits.** Four-parameter GB2 likelihoods, by a separate optimizer with random starts, on the same 40 samples as the limit statistics at $nk_0=4$, $q_0=1$. The points enter the limit statistics after the time change $(1-e^{-k_0z})/k_0$, which flattens the exponential tail.
The gap shrinks as $n$ grows. The median of $|D_{\rm fit}-D_{\rm limit}|$ over the samples is

| $n$ | Scale | Power | $q$ | All three |
|---:|---:|---:|---:|---:|
| 100 | .11 | .21 | .08 | .23 |
| 1000 | .03 | .09 | .01 | .13 |

## What it shows

- **A free shape makes single coefficients easier here.** With $q=1$ known, the Burr scale has quantile $6.1$ and its width $7.1$ at $nk_0=4$ ([table](lost-knee.md#simulation)). With $q$ free they are about $4.0$ and $4.5$. So the cutoff of a coefficient need not grow with the number of nuisance parameters that are lost.
- **Which coefficient is hard depends on $q_0$.** The scale is hard for small $q_0$, where the truth is close to a one-sided exponential with its kink at the scale. The power is hard for large $q_0$. At $q_0=50$ the cutoff $5.99$ has size about 7 percent, nearly as in the transformed gamma. The shape $q$ itself is never rejected too often in these cells.
- **The corner is empty.** At $nk_0\to0$ the full fit beats the wall at the smallest observation in about 4 percent of samples. In all others the statistics for the scale, the power and $q$ tend to $0$. The approach is slow: at $n=300$ and $nk_0=.1$ the referee's quantiles for the scale and the power are still about $.6$ and $.7$.
- **Regularity returns slowly.** At $nk_0=12$ the shape $q$ is still far from $\chi^2_1$. At $nk_0=30$ its quantile is $3.9$ in the referee's run of 1000 samples. We have not checked whether it overshoots $3.84$ further out.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- **Every cutoff of a coefficient over the whole GB2.** The types are complete. Still missing are the limits of the level sets along all truths with large shapes, for the scale, the power and the shapes. The [lognormal chapter](gb2.md) and the [survey](survey.md) give them at the edges. For the mean and $P(X>x_0)$ they are missing everywhere except near the [lost knee](#every-function-of-the-parameters).
- **Uniform numbers when $q_0\to0$.** The scale needs about $6.3$ on a coarse grid of $\nu$, with standard error $.2$. Small positive $q_0$ were tried in two cells only.
- A proved number. Our grid of truths is too coarse to call the largest value in the table the cutoff.
