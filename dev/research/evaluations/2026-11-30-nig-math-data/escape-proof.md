# NIG likelihood escape proof

All limits are subsequential. The sample is finite and nonconstant. Write $P=\prod f(x_i)$, $y=x-\mu$, $q=\sqrt{\delta^2+y^2}$, $h=\alpha\delta^2$, $a=\alpha\delta$, $t=\alpha-|\beta|$, and $s=\operatorname{sign}\beta$ (either sign at zero). A competitive sequence has $\liminf P>0$.

## Density bounds

Write $f=(\alpha\delta/\pi q)K_1^e(\alpha q)e^{-E}$, where $K_1^e(z)=e^zK_1(z)$ and $E=\alpha q-\beta y-\delta\gamma\ge0$. Its minimum is at $c=\mu+\delta\beta/\gamma$, and $E''=h/q^3$. The Laplace integral for $K_1$, after substituting $1+u/z$, gives
$$
 K_1^e(z)=\sqrt{\pi/(2z)}\ \mathbb E\sqrt{1+U/(2z)},\qquad U\sim\mathrm{Gamma}(3/2,1).
$$
Thus the prefactor of $e^{-E}$ is bounded above and below by positive absolute multiples of $\delta/q^2+\sqrt h/q^{3/2}$. By Jensen its upper bound is $\sqrt{h/q^3+3\delta^2/(4q^4)}/\sqrt{2\pi}$. At zero $zK_1(z)\to1$, and at infinity $K_1^e(z)\sim\sqrt{\pi/(2z)}$. Taylor expansion under the gamma expectation gives the large-argument expansion with differentiated remainders.

Since $\delta\gamma=\sqrt{ht(2-t/\alpha)}$ and $\alpha(q-|y|)=h/(q+|y|)$,
$$
 E\ge t|y|-\sqrt{2ht},\qquad E\ge h/(2q)-\sqrt{2ht}.
$$
In particular
$$
 \sup_x f(x)\le C h^{-1}(1+\sqrt{2ht})^{3/2}. \tag{1}
$$
For (1) use $\delta/q^2\le1/q$, put $u=h/q$, and bound $(u+u^{3/2})\exp[-\max(0,u/2-\sqrt{2ht})]$ by splitting at $u=4(1+\sqrt{2ht})$.

## Nondegenerate traces

Set $Q=\sqrt{\delta^2+\mu^2}$.

1. **$Q\to\infty$.** On bounded $x$, $q/Q\to1$ uniformly. Let $\kappa=h/Q^3$. Prefactors are comparable to $\delta/Q^2+\sqrt\kappa$. If $\kappa\to0$, all factors vanish. If $\kappa\to\infty$, strong convexity gives $E(x_{\min})+E(x_{\max})\ge(1-o(1))\kappa(x_{\max}-x_{\min})^2/4$ and exponential suppression wins. For $\kappa\to\kappa_*>0$, a competitive sequence has bounded $E$ at both extremes, so $E'$ at their midpoint is bounded by convexity. Since $E''\to\kappa_*$ on every fixed compact interval, its zero $c$ stays bounded. Extract $c\to c_*$ and integrate $E''$ from $c$, where $E=E'=0$. The density converges to $N(c_*,1/\kappa_*)$.
2. **Bounded $Q$, $\delta$ bounded below.** For bounded $\alpha$ the only parameter boundaries are $\alpha\to0$ (Cauchy), and $\alpha\to\alpha_*>0$, $\beta\to\pm\alpha_*$ (skew-Cauchy). For $\alpha\to\infty$ the midpoint argument forces exponential suppression in $\alpha$ with polynomial prefactors.
3. **Bounded $Q$, $\delta\to0$, $\alpha\to\infty$.** If $h\to\infty$ and $t/h$ is bounded, (1) is polynomial in $h$ and strong convexity on the sample interval forces exponential decay in $h$. If $t/h\to\infty$ and $h$ stays bounded below, a point at distance at least half the data span from $\mu$ has $E\ge c_1t$ for some $c_1>0$, so (1) again excludes competition. For $h\to h_*>0$, $t\to t_*<\infty$, the density tends to $g_{h_*,t_*}(s(x-\mu_*))$, where
   $$
    g_{h,t}(y)=\sqrt{h/(2\pi)}\,y^{-3/2}\exp(\sqrt{2ht}-h/(2y)-ty),\quad y>0.
   $$
   This is IG for $t>0$ and Lévy at $t=0$. It is zero at and below zero. At contact, the bound $E\ge h/(2q)-\sqrt{2ht}$ dominates both singular prefactors. On the wrong side, $\alpha q-\beta y\to\infty$ while $\delta\gamma$ is bounded. On the favored side use the large-argument Bessel limit and $\alpha(q-|y|)=h/(q+|y|)$.

The normalized pointwise density limits imply $L^1$ convergence. To reach a normal with center $c$ and variance $v$, take $\mu=c,\beta=0,\delta\to\infty,\alpha=\delta/v$. Reach Cauchy at fixed $\delta,\mu$ by taking $\alpha\downarrow0,\beta=0$, or skew-Cauchy by taking $\beta\to s\alpha$ with fixed $\alpha>0$. Reach IG/Lévy at fixed $\mu$ by setting $\delta^2=h_*/\alpha,\ \alpha\to\infty,\ t\to t_*$.

**Weak closure.** In case 1, $\kappa\to0$ gives uniform local vanishing. For $\kappa\to\infty$, extract the extended limit of $c$. On any compact interval separated from that limit, integrate $E''$ on a bounded segment towards $c$, using the sign of $E'$ there. This gives exponential suppression, so any tight limit is a point mass. The same argument applies to case 2 with $\alpha\to\infty$. For finite positive limiting $\kappa$ and escaping $c$, the segment can be arbitrarily long but fixed; $E(x)\to\infty$. In case 3 with $h\to\infty$ and $t/h\to0$, the second bound for $E$ gives local vanishing. If $t/h\to r>0$ finite, the characteristic function below converges to a point mass at $\mu_*+s/\sqrt{2r}$. If $t/h\to\infty$ and $h$ stays bounded below, (1) gives uniform local vanishing away from $\mu_*$. For $h\to0,\delta\to0$ and finite $\mu_*$, the characteristic function gives a point mass at $\mu_*$. Indeed the absolute difference of the two square roots in
$$
 \phi(u)=\exp(i\mu u+\delta[\gamma-\sqrt{\gamma^2+u^2-2i\beta u}])
$$
is bounded by $\sqrt{2|u^2-2i\beta u|}$, using the principal roots. This also applies when $\alpha$ stays bounded. The characteristic function follows from the Gaussian and IG Laplace transforms. Thus the listed laws and point masses exhaust the weak closure. The point masses are reachable by ordinary collapse.

## Concentrating traces

The remaining case has $\delta\to0$, bounded $\mu$, and either bounded $\alpha$ or $\alpha\to\infty,\ h\to0$. A competitive sequence must have $\mu\to z$ for a sample atom $z$, since all densities tend to zero away from $z$. Let $m$ be its multiplicity and $d_i=|x_i-z|$ for remote observations.

If $\alpha$ is bounded, extract $\alpha_*,\beta_*$ in the closed cone. Exactly,
$$
 P\sim \delta^{n-2m}\{\pi[1+((z-\mu)/\delta)^2]\}^{-m}
       \prod_{x_i\ne z}\frac{\alpha_*K_1(\alpha_*d_i)}{\pi d_i}e^{\beta_*(x_i-z)}. \tag{2}
$$
Use $1/(\pi d_i^2)$ when $\alpha_*=0$. The small-argument Bessel limit at the contact applies even with diverging scaled offsets. The pole is unbounded when $2m>n$, using $\mu=z$. At $2m=n$ optimize the displayed remote product with zero offset. For held $\alpha$ and free $\beta$ the tilt is linear. For held $\beta$ and free $\alpha$ the product is decreasing in $\alpha$, so use $\alpha=|\beta|$ on the boundary of the closed cone. If both are free and the atom is interior, optimize the tilt at $\beta=\pm\alpha$ according to the sign of $\sum(x_i-z)$. The remaining score is $|\sum(x_i-z)|-\sum_{x_i\ne z}d_i R(\alpha d_i)$ with $R=K_0/K_1$. It is strictly decreasing with negative limit since observations lie on both sides. The maximum is at zero if the sum is zero, and at the unique positive score root otherwise. To see $R$ increases from zero to one, use $K_1/K_0=\mathbb E_z\cosh U$ under the density proportional to $e^{-z\cosh u}$ on $u>0$. The derivative is minus the variance.

For $\alpha\to\infty,\ h\to0$, a necessary and sufficient path test, also at supercritical ties, is that the following expression has positive lower limit:
$$
 \left(\frac{\delta}{q(z)^2}+\frac{\sqrt h}{q(z)^{3/2}}\right)^m
 h^{(n-m)/2}\exp(-\textstyle\sum_i E(x_i)). \tag{3}
$$
Indeed the density bounds put the product between positive constant multiples of (3). Keeping the exact exponent accounts for trades between a diverging contact and remote exponential losses. Every such escape has the point-mass weak limit at $z$.

For $a$ bounded away from zero, (1) bounds (3) by a constant times $h^{(n-3m)/2}(1+\sqrt{2ht})^{3m/2}$ before the remote exponential penalty. If $t\to\infty$, one remote factor has penalty at least $c_2t$ since $h\to0$. If a remote observation is on the wrong side and $t$ is bounded, its penalty is at least $c_3\alpha$; even in the supercritical case $h\ge c_4/\alpha$ excludes the path. In fact for wrong-side observations and any $t$, $\alpha q-\beta y\ge\alpha |y|$ and $\delta\gamma\le a=o(\alpha)$, giving the same exclusion. With $a\to0$ the contact prefactor is at most $C/\delta$, giving an upper product bound of $C a^{(n-m)/2}\delta^{(n-3m)/2}$. With a wrong-side observation sharpen this to $C\delta^{n-2m}\alpha^{(n-m)/2}e^{-c_5\alpha}$. If $\beta$ is held, the same sharpening holds on either side, because $t\sim\alpha$. A held $\beta$ also forces exponential decay when $a$ is bounded away from zero, which dominates all prefactors by $h\ge c_4/\alpha$ and (1). These estimates prove the one-third extreme and one-half interior critical masses when $\alpha,\beta$ are free, and the one-half mass rule everywhere when either is held. The supercritical one-third construction is below. Holding $\delta>0$ excludes these concentrating traces.

## The one-third contact value

At $n=3m$ on an extreme $z$, along concentrating sequences ($\delta\to0$, $h=\alpha\delta^2\to0$, $\mu\to z$), positive limits with $\alpha\to\infty$ require $t$ bounded, $a$ bounded away from zero and the favored orientation. (Scope corrected 2026-11-30 after [lean-nig](../2026-11-30-lean-nig-report.md#scope-of-the-written-proof): without the concentrating regime the statement is false, e.g. the centered normal path $\beta=0$, $t=\alpha\to\infty$ keeps a positive likelihood limit, also on samples with a one-third extreme atom. The conclusions of this section are unaffected.) For $a\to a_*>0$ finite and $u=s(z-\mu)/\delta$ tending to a finite value, the limit of $h f(z)$ is
$$
 M(a_*,u)=\frac{a_*^2}{\pi\sqrt{1+u^2}}K_1(a_*\sqrt{1+u^2})e^{a_*u}.
$$
It vanishes if $|u|\to\infty$. For $a\to\infty$ and $s(z-\mu)/h\to w>0$ the limit is $M_\infty(w)=e^{-1/(2w)}/(\sqrt{2\pi}\,w^{3/2})$ and it vanishes at all other offsets. Use $q(z)/h=\sqrt{a^{-2}+w^2}$ and the bound $E\ge h/(2q)-o(1)$ at zero scaled distance. In both cases $f(x_i)/\sqrt h\to e^{-t_*d_i}/(\sqrt{2\pi}\,d_i^{3/2})$ remotely. The powers of $h$ cancel and $t_*=0$ is the largest envelope.

With free location the largest contact factor is $M_*=(3/e)^{3/2}/\sqrt{2\pi}$, reached at $w=1/3,\ a\to\infty$. For the upper bound at finite $a$, reflection permits $u\ge0$. Write $r=u/\sqrt{1+u^2}$, $S=1+r$, and $V=a\sqrt{1+u^2}(1-r)>0$. The Jensen bound gives
$$
 2\pi M^2\le(SV)^3e^{-2V}\left[1+\frac{3(2-S)}{4V}\right].
$$
For $V\ge1/2$, the right side is increasing in $S\in[1,2]$ by differentiation. At $S=2$ its maximum is $27e^{-3}$ at $V=3/2$. For $V<1/2$ both $V^3e^{-2V}$ and $V^2e^{-2V}$ increase up to $1/2$, which bounds this range strictly below the maximum. If $\mu=z$ is held, both offsets are zero and $M_*=\max_{a>0} a^2 K_1(a)/\pi$. Its unique maximizing root has $aR(a)=1$, since the log derivative is $1/a-R(a)$. The full envelope is $M_*^m\prod_{x_i\ne z}1/(\sqrt{2\pi}d_i^{3/2})$.

For a constructive path, take $\alpha=h^{-3},\,\delta=h^2,\,|\beta|=\alpha-h,\,\mu=z-sh/3$ with $h\downarrow0$. It reaches the envelope at equality and diverges if $3m>n$. For held $\mu=z$, use fixed $a>0$, $\delta=h/a,\,\alpha=a^2/h,\,|\beta|=\alpha-h$ instead.

## Reachability under holds

Cauchy requires free $\alpha$ and free $\beta$ or $\beta=0$. Skew-Cauchy requires at least one of $\alpha,\beta$ free. IG and Lévy require $\alpha,\beta,\delta$ free, with threshold $\mu$ if held. The contact constructions preserve the compatible holds.

A normal trace requires free $\alpha$ since $\kappa\le\alpha/Q$. For target center $c$ and variance $v$, put $d=c-\mu$, $q_0=\sqrt{\delta^2+d^2}$, $\alpha=q_0^3/(v\delta^2)$ and $\beta=\alpha d/q_0$. If $\delta$ is free take $\delta\to\infty$. For held $\beta$, solve the exact equation $d(1+d^2/\delta^2)=\beta v$, so that $d\to\beta v$. Conversely with held $\beta$, finite positive limiting $\kappa$ gives $\alpha\to\infty$ and bounded $c-\mu=\delta\beta/\gamma$ because $\delta/\alpha\le1/\kappa$. Thus $\mu$ stays bounded, $\delta\to\infty$, and $c-\mu\to\beta v$. If $\delta$ is held, normal requires $\mu,\beta$ free. Take $d\to\pm\infty$ in the construction with $\mu=c-d$.
