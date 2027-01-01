# Log-concave location models: 5.99 at every sample size

Part of [Uniform Wilks sets](README.md). [Numerical check](check_lomax.py). Written 2027-01-01; reviewed once by an independent AI agent, corrections included.

**Theorem 7.** Let $X_i=\theta+e_i\in\mathbb R^d$, where $(e_1,\dots,e_n)$ has a known joint density and the likelihood is log-concave in $\theta$ for almost every sample. Independent errors with log-concave densities are enough. Let $D$ be the likelihood-ratio statistic for the whole of $\theta$. Then for every $n$, every $\theta$ and every $c$,
$$P(D>c)\le P(\chi^2_{2d}>c),$$
also conditionally on the configuration, that is, on the differences $X_i-X_1$. For $d=1$ the bound is $e^{-c/2}$, so $c=5.99$ always gives at least 95 percent coverage.

*Proof.* Given the configuration, the error of an equivariant estimator has, up to a reflection, density proportional to the likelihood, by Fisher's and Pitman's argument. The likelihood is integrable for almost every configuration, so its maximum is finite. So $D/2$ has the law of $T=-\log\{f(V)/\max f\}$, where $V$ has density $f$ proportional to the likelihood on $\mathbb R^d$, a log-concave function.

Let $v(t)$ be the volume of $\{f\ge e^{-t}\max f\}$. By Brunn–Minkowski $\phi=v^{1/d}$ is concave on $t\ge0$, and it is nonnegative. Then $T$ has density proportional to
$$e^{-t}v'(t)=e^{-t}\,d\,\phi^{d-1}\phi',$$
plus an atom at $0$ if $v(0)>0$. Both $\phi/t$ and $\phi'$ are nonincreasing, so $v'(t)/t^{d-1}$ is nonincreasing. Thus $T$ is below $\Gamma(d)$ in likelihood-ratio order, and $D=2T$ is below $\chi^2_{2d}$. $\square$

**Sharp.** When the $d$ coordinates are independent shifted exponentials with known rates, $D\sim\chi^2_{2d}$ exactly.

**Limits of the theorem.** It survives restricting $\theta$ to a subset that contains the truth, because $D$ only falls. It says nothing about one coordinate with the others profiled out.

**Scales.** If $\log X$ has a log-concave density, $\log\sigma$ is such a location. So with the other parameters known, $5.99$ is valid at every $n$ for the scale of the gamma, Weibull, lognormal, Lomax and GB2, and for the endpoint of the uniform. [Lemma 1](gamma.md#step-1-the-known-shape-statistic-is-below-chi2_2) is the gamma case.

**What it is good for.** When an index tends to zero, the information about the scale vanishes but the index is still estimated at rate $\sqrt n$. In the limit it is known, which suggests the cutoff of Theorem 7. The far tails still have to be controlled. [Gamma](gamma.md) and [Lomax](lomax.md) are worked out.

**An exact cutoff.** The proof also gives the conditional law of $D$. With the other parameters known, let $c$ be the smallest value for which the normalized likelihood has mass at least 95 percent on $\{D\le c\}$. Coverage is then exactly 95 percent at every $n$, also given the configuration. The exception is a likelihood whose flat top has more mass than that, as for a uniform on $(\theta,\theta+1)$; then $c=0$ and coverage is higher. This set is also the highest-density credible set under a flat prior for $\theta$.

**Prior work.** Both halves of the proof are known; we have not found them put together. For $d=1$ the bound $P(T>t)\le e^{-t}$ is Lemma 3.5(a) of Lovász and Vempala (2003), and for larger $d$ the $\Gamma(d)$ tail appears inside the proof of their Lemma 3.11. Our likelihood-ratio order is slightly stronger. That the normalized likelihood of a location gives exact confidence sets goes back to Fisher and Pitman; Hora and Buehler (1966) treat general groups. Sources and the nearest statistical results are in the [README](README.md#prior-work).
