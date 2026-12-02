# Skew-normal symmetry: groundwork for the singular route

TASK-637 · 2026-12-02 · all three parameters free

## Corrections and conclusions

The requested earlier report is actually dated [2026-12-01](2026-12-01-sn-singular-report.md). Its information, joint limits and eventual attainment argument check out. The important correction is to the wording of the [machinery plan](../../roadmap/2026-11-30-pointwise-asymptotics.md#singular-points-machinery-plan-2026-12-02): the **log density is $C^1$, not the score**. The score is continuous, in general only Hölder of order $1/3$ in skewness, and not locally Lipschitz in $L^4(P_0)$ at symmetry. A hypothesis literally requiring a $C^1$ score or Lipschitz score increments cannot be discharged. The class to chain is the first-order log-likelihood remainder, not the score. This report gives its explicit envelope, vanishing local Lipschitz constant, expected curvature, and the localization argument they permit.

No conflict was found with the scalar centred chart or the sixth-root shape rate in the literature. The two-sided likelihood ratio has the usual $\chi^2_1$ limit despite the absence of a pointwise centred shape Hessian. The signed cubic is onto a neighborhood of zero, not a half-line. All derivations below are written mathematics, not Lean results; the simulation is numerical evidence with conditional global likelihood-gap bounds, not a coefficient enclosure.

## 1. Chart and information (proved)

Write
$$
f_{\xi,\omega,\alpha}(x)=2\omega^{-1}\phi(z)\Phi(\alpha z),\quad z=(x-\xi)/\omega,\qquad
b=\sqrt{2/\pi},\quad c=1-b^2,\quad k=(4-\pi)/2.
$$
Truth is $(\xi_0,\omega_0,0)$, $\omega_0>0$. With independent standard normals $U,V$, the standardized direct variable has the law $\delta |U|+\sqrt{1-\delta^2}V$, $\delta=\alpha/\sqrt{1+\alpha^2}$, by conditioning a bivariate normal on its first coordinate being positive. The half-normal raw moments $b,1,2b,3,8b$ give the exact chart
$$
v=\sqrt{1-b^2\delta^2},\quad t=b\delta/v=b\alpha/\sqrt{1+c\alpha^2},\qquad
\mu=\xi+\omega b\delta,\quad \sigma=\omega v,\quad \gamma_1=kt^3 .
$$
Here $\mu,\sigma,\gamma_1$ are mean, sd and signed standardized third central moment. The open centred domain is $\mathbb R\times(0,\infty)\times(-g_*,g_*)$, with $g_*=k(b/\sqrt c)^3$. For the real cube root $t=\operatorname{cbrt}(\gamma_1/k)$ the inverse is
$$
\xi=\mu-\sigma t,\qquad \omega=\sigma\sqrt{1+t^2},\qquad
\alpha=t/\sqrt{b^2-ct^2}.
$$
Thus $\alpha\sim b^{-1}\operatorname{cbrt}(\gamma_1/k)$ and $\gamma_1=kb^3\alpha^3+O(\alpha^5)$. The smooth chart through $t$ is a diffeomorphism; its final cubic is a homeomorphism but not a diffeomorphism at zero. Maximizer sets correspond exactly.

For $y=(x-\mu)/\sigma$, set $z=(y+t)/\sqrt{1+t^2}$, $a=\alpha(t)$, $u=az$, $r(u)=\phi(u)/\Phi(u)$. The log density is
$$
\ell_\theta(x)=-\log\sigma+\log\phi(y)+L(y,t),\quad
L=-\tfrac12\log(1+t^2)-\tfrac12(z^2-y^2)+\log(2\Phi(u)).
$$
Away from $t=0$, put $D=(-z+a r(u))/\sqrt{1+t^2}$. The score is
$$
S_\theta=\left(-D/\sigma,\;-(1+yD)/\sigma,\;
 \frac{-t/(1+t^2)+(-z+a r(u))z_t+r(u)a_t z}{3kt^2}\right),
$$
where $z_t=(1-ty)/(1+t^2)^{3/2}$, $a_t=b^2/(b^2-ct^2)^{3/2}$.
At zero the removable score singularity, established below, gives
$$
S_{(\mu,\sigma,0)}=(y/\sigma,(y^2-1)/\sigma,H_3(y)/6),
\qquad H_3(y)=y^3-3y.
$$
For $Y=(X-\xi_0)/\omega_0\sim N(0,1)$ the score at truth has mean zero. Normal Hermite orthogonality $EH_i(Y)H_j(Y)=\mathbf1_{i=j}j!$ gives
$$
I=E_0 S_0 S_0^\top=\operatorname{diag}(\omega_0^{-2},2\omega_0^{-2},1/6).
$$
This is positive definite in the actual signed skewness coordinate. The direct score is $(Y/\omega_0,(Y^2-1)/\omega_0,bY)$, with information rank two.

## 2. Local hypotheses (proved)

### Smooth auxiliary chart; failure after cubing

Put $W=(|U|-b)/b$. The centred standardized variable has law $tW+\sqrt{1-ct^2/b^2}\,V$. From the half-normal moments, its third through fifth cumulants are $kt^3,jt^4,dt^5$, where
$$
j=2(\pi-3),\qquad d=3\pi^2/4-10\pi+24\ne0.
$$
For example the fifth cumulant of $|U|$ is $3b-20b^3+24b^5$. The first two cumulants are zero and one. Its mgf consequently has expansion
$$
e^{q^2/2}\{1+(k/6)t^3q^3+(j/24)t^4q^4+(d/120)t^5q^5+O_q(t^6)\}.
$$
Density Taylor coefficients divided by $\phi(y)$ at zero are polynomials. Integration by parts gives $E[e^{qY}H_i(Y)]=q^i e^{q^2/2}$, so the mgf identifies their polynomial coefficients uniquely. The log and density coefficients agree through order five because the first nonzero term is cubic. Thus
$$
L(y,t)=\frac{k}{6}H_3(y)t^3+\frac{j}{24}H_4(y)t^4+
\frac{d}{120}H_5(y)t^5+O_y(t^6),
$$
where $H_4=y^4-6y^2+3$, $H_5=y^5-10y^3+15y$. In particular $L_t(y,0)=L_{tt}(y,0)=0$. Taylor for $L_t$ gives
$$
\partial_{\gamma_1}L=H_3/6+\frac{j}{18k}H_4 t+\frac{d}{72k}H_5 t^2+O_y(t^3).
$$
The nuisance scores extend continuously by the explicit formula. The difference quotient of the shape score diverges in magnitude at order $|\gamma_1|^{-2/3}$ if $H_4(y)\ne0$. At a root of $H_4$, $H_5\ne0$ (successive Hermites have no common root by their recurrence), and the divergence is of order $|\gamma_1|^{-1/3}$. There is no finite second pure shape derivative at **any** observation on the symmetry plane. Nuisance and mixed derivatives of the log density exist there (differentiate the $H_3$ score or the nuisance expansion). Off that plane the criterion is smooth. In $L^4(P_0)$ the shape score increment at fixed nuisance is of exact order $|t|$, since $H_4$ is nonzero in $L^4$. Thus a Lipschitz score or pointwise Hessian route fails.

### Explicit envelope

Use the compact convex box
$$
K_0=\{|\mu-\xi_0|\le\omega_0/2,\quad
\omega_0/2\le\sigma\le3\omega_0/2,\quad |\gamma_1|\le k/64\}.
$$
Then $|t|\le1/4$ and $F=1+|y|\le2(1+|Y|)$. A deliberately loose explicit envelope is
$$
B(x)=10^{14}(1+\omega_0^{-1})(1+|Y|)^6,\qquad E_0B^p<\infty
$$
for every finite $p$.

To verify it, integrate $\phi$ from $a$ to $a+1/(1+a)$ to get $\Phi(-a)\ge e^{-3/2}\phi(a)/(1+a)$ for $a\ge0$. Therefore $r(u)\le5(1+|u|)$ and $|\log\Phi(u)|\le C(1+u^2)$. The identity $r'=-ur-r^2$ gives polynomial derivative bounds at every fixed order. On complex discs of radius $1/4$ around real $|t|\le1/4$, the explicit analytic functions $z=(y+t)/\sqrt{1+t^2}$ and $u=t(y+t)/\sqrt{(b^2-ct^2)(1+t^2)}$ have modulus at most $4F$ by bounding the denominators using $|t|\le1/2$ (square root branches positive at zero); also $|\log(1+t^2)|<1$ by its series. Cauchy's estimate gives $|\partial_t^m(z,u)|\le4F m!4^m$ componentwise. On the real interval $|r|\le25F$, $|r'|\le725F^2$, $|r''|\le40000F^3$, the last by $r''=-r-(u+2r)r'$. In the third derivative of $\log\Phi(u(t))$ use $r''(u)(u')^3+3r'(u)u'u''+r(u)u'''$; these bounds give less than $10^{10}F^6$ including the other terms of $L_{ttt}$ (for $z^2$ the modulus bound is $16F^2$). Hence $|L_t|\le10^{10}F^6 |t|^2/2$ by the two vanishing derivatives. Dividing by $3kt^2$ bounds the shape score uniformly through zero. The nuisance formula has $|D|\le150F$, since $|a|<1$, and $1/\sigma\le2/\omega_0$. Together these give $\|S_\theta(x)\|_2\le B(x)$ on $K_0$. Real product differentiation is an alternative to Cauchy estimates for formalization.

For the Taylor identities at higher fixed orders, the Mills identity and bounded derivatives of the explicit analytic factors on a real compact $t$-interval give polynomial bounds in $F$ for all needed derivatives of $L$, also with $y$ derivatives. The density itself obeys $\phi(y)e^{L(y,t)}\le C e^{-c_1 y^2}$ with some $C,c_1>0$ by $\Phi\le1$ and the explicit $z$. Its differentiated forms have polynomial-Gaussian domination, justifying differentiation of normalization and Laplace transform integrals. The square-root density derivative $S_\theta\sqrt{f_\theta}/2$ has a polynomial-Gaussian $L^2(dx)$ envelope, so integration along segments and dominated convergence also give DQM. DQM is not needed separately below.

### Remainder class for KC

Let $\theta_0=(\xi_0,\omega_0,0)$ and
$$
R_h(x)=\ell_{\theta_0+h}(x)-\ell_{\theta_0}(x)-h^\top S_0(x),\qquad
B_r(x)=\sup_{\|h\|\le r}\|S_{\theta_0+h}(x)-S_0(x)\|,
$$
for sufficiently small $r>0$. $B_r$ is measurable by a countable dense subset, bounded by $2B$, tends pointwise to zero by continuity, and $\|B_r\|_4\to0$. Integration on segments gives, for $\|h\|,\|h'\|\le r$,
$$
|R_h-R_{h'}|\le B_r\|h-h'\|,\qquad |R_h|\le B_r\|h\|.
$$
For the compact unit ball $K\subset\mathbb R^3$ define the rescaled class $F_{r,u}=R_{ru}/r$, $u\in K$ (zero for $r=0$). It satisfies
$$
|F_{r,u}-F_{r,v}|\le B_r\|u-v\|,\qquad F_{r,0}=0.
$$
This is the two-point $L^4$ Lipschitz class with a vanishing local constant. It does not assert Lipschitz dependence on $r$ of the quotient. For $G_n=\sqrt n(P_n-P_0)$, independence and centering give
$$
E|G_n(F_{r,u}-F_{r,v})|^4\le64\|B_r\|_4^4\|u-v\|^4.
$$
Indeed a normalized centred sum has fourth moment at most $4E|A|^4$ and centering costs at most $16 E|F_{r,u}-F_{r,v}|^4$. Dimension three, exponent four: KC chaining on the unit ball (any Hölder exponent below $1/4$) gives
$$
E\sup_{\|u\|\le1}|G_n F_{r,u}|^4\le C_K\|B_r\|_4^4,
$$
with $C_K$ independent of $n,r$. Continuous paths and the countable dense subset handle separability. This is the exact needed form of the planned KC lemma. The same bound with $2B$ is uniform for arbitrary sufficiently small $r$.

### Expected criterion

Write $A_i$ for the coefficient of $t^i$ in $L$. Taylor to degree six has remainder bounded by $C|t|^7(1+|y|)^D$ by the fixed-order derivative bounds. Differentiating normalization of $\phi e^L$ gives
$$
EA_3(Y)=EA_4(Y)=EA_5(Y)=0,\qquad
EA_6(Y)=-\tfrac12 EA_3(Y)^2=-k^2/12.
$$
Let $q=(\mu-\xi_0,\sigma-\omega_0)$, so under truth $y=(\omega_0Y-q_1)/(\omega_0+q_2)$. The expected $A_3(y)$ and its first nuisance derivatives vanish at $q=0$ since $EH_3'=E[YH_3']=0$. Consequently $EA_3(y)=O(\|q\|^2)$; $EA_4(y),EA_5(y)=O(\|q\|)$; $EA_6(y)=-k^2/12+O(\|q\|)$. These are uniform locally by the polynomial coefficients and smooth dependence on $q$. The terms $t^3\|q\|^2,t^4\|q\|,t^5\|q\|,t^6\|q\|,|t|^7$ are all $o(\|h\|^2)$ since $\gamma_1=kt^3$ (e.g. $|t|^4\|q\|\le |t|(|t|^6+\|q\|^2)/2$). The normal log density gives its usual quadratic expected expansion by direct integration of $y^2$. Combining,
$$
P_0(\ell_{\theta_0+h}-\ell_0)=-\tfrac12 h^\top I h+o(\|h\|^2).
$$
This is an expected criterion expansion, not an interchange of expectation with an undefined pointwise Hessian. The earlier report also obtains differentiability of the expected score by expanding it in $t$; the chaining route does not require that extra step.

## 3. Closure and consistency (proved)

The two probability faces are translated signed half-normal laws at $t=\pm b/\sqrt c$ (equivalently $\alpha=\pm\infty,\gamma_1=\pm g_*$), finite location and positive finite scale. The representation in §1 proves weak convergence; at bounded convergent location and positive scale the densities converge in $L^1(dx)$ by domination away from the single join. Scale tending to zero at a converging finite location gives a point mass uniformly in shape. These exhaust the proper weak closure on the real line: tightness forces bounded scales by the density supremum $2/(\omega\sqrt{2\pi})$; then bounded locations by uniform tightness of the direct standardized variable (Gaussian envelope). Extract subsequences with limits in the closed nuisance ranges and compactified shape interval. Scale going to infinity or location escaping with bounded scale gives vague zero, not a probability limit on the real line. Density values at a moving face endpoint can depend on rates; the closed half-normal envelope is the appropriate upper value for likelihood comparison, not a uniquely defined pointwise density limit.

Atlas: [atlas.csv](../existence-atlas/atlas.csv), sn/all free row; [proofs.csv](../existence-atlas/proofs.csv), sn empty-hold criterion, failure, path:1 and path:2; [strict-tail proof](2026-11-25-sn-math-report.md#strict-tail-exclusion-and-exact-sample-criterion); [dossier](../../../univariateML-cpp/include/cppunivariate/distributions/sn/README.md). These give constant-data collapse, two optimized face values, and finite-stationary comparison including equality.

**Wald envelopes.** The global single-observation upper log envelope is infinite at every $x$ (take $\xi=x,\alpha=0,\omega\downarrow0$); even a neighborhood of a collapse atom with free location has infinite envelope on an open interval. For the all-path compactification use blocks of size two. A nonconstant block of size $m$ with mean $\bar x$ and variance $v_m>0$ satisfies
$$
m^{-1}\sum_i\ell_\theta(x_i)\le C-\log\omega-
(v_m+(\bar x-\xi)^2)/(2\omega^2)
\le C-\tfrac12-\tfrac12\log v_m,\quad C=\log(2/\sqrt{2\pi}).
$$
For two normal observations $v_2=(X_1-X_2)^2/4>0$ a.s., and the upper bound has integrable positive part (bounded difference density near zero and $\int_0^1-\log s\,ds=1$). Block likelihood tends to zero on small-scale collapse and non-tight nuisance paths. The half-normal faces use the closed-support upper envelope, zero on the wrong side; their block expected log likelihood is $-\infty$ under full-support truth. These provide the upper envelope and separation ingredients for global block Wald. No integrable *absolute* log-envelope through the faces is asserted.

Alternatively, for this family one can first confine the competitive set, then use ordinary single-observation compact Wald. SLLN gives $v_n\to\omega_0^2>0,\bar X_n\to\xi_0$, $P_n\ell_0\to P_0\ell_0$ finite. The same Gaussian envelope confines every point with $P_n\ell_\theta\ge P_n\ell_0-1$ eventually a.s. to a deterministic nuisance rectangle $a\le\omega\le A,L\le\xi\le U$: drop the location square to exclude small and large scales, then exclude large location. The empirical fractions below $L-1$ and above $U+1$ are eventually at least a deterministic $p>0$ by full support and SLLN. For positive $\alpha$ the first group contributes at most $p\log\Phi(-\alpha/A)$ to the average log-CDF term; for negative $\alpha$ the second group gives the reflected bound. All other log-CDF terms are nonpositive. This excludes large $|\alpha|$ uniformly. The atlas's optimized average face log likelihoods are
$$
C-\tfrac12-\tfrac12\log[v_n+(e-\bar X_n)^2],\qquad e=\min X_i,\max X_i;
$$
both tend to $-\infty$ a.s. because the extrema diverge. The competitive set is thus eventually contained in a deterministic compact interior rectangle and a maximum is attained by continuity.

On that rectangle the log density is continuous with absolute envelope $C'(1+X^2)$ by the Mills bound. Finite covers, dominated convergence on pointwise oscillations, and SLLN on countably many covers give a compact uniform SLLN. KL inequality gives the unique population maximum: equality of densities implies equality of moments; skewness zero forces $\alpha=0$ and mean and sd identify the rest. Compact separation gives consistency of every global maximizer. The chart transports it to centred coordinates. Deficits $o_P(n)$ in summed log likelihood also suffice for consistency in probability; eventual a.s. statements hold for a.s. deficits. A measurable choice can be made by the countable compact exhaustion and measurable selections described in the earlier report, using a fixed fallback if no maximum exists. Neither proof requires finite-sample uniqueness.

## 4. Limits and Lean handoff (proved using generic KC chaining)

Let $Z_n=G_n S_0$, so $Z_n\Rightarrow N(0,I)$ by the vector CLT. Consistency restricts to a sufficiently small ball where the expected contrast is at most $-c_0\|h\|^2$ for some $c_0>0$. For any small radius $r$,
$$
G_n(\ell_{\theta_0+ru}-\ell_0)/r=u^\top Z_n+G_nF_{r,u}
$$
has a uniformly bounded fourth moment of its supremum by independence, finite fourth score moments and chaining. On the shell $r/2<\|h\|\le r$, a competitive maximum requires this supremum to exceed $c_0\sqrt n r/4$. Its probability is bounded by $C/(n^2r^4)$. Cover the range from $M/\sqrt n$ to the consistency radius by doubling shells and sum the geometric series: probability at most $C'/M^4$ plus the probability of leaving the consistency ball. Hence root-$n$ tightness. The same comparison applies with summed objective deficit $o_P(1)$, absorbing it into the shell curvature for large $M$.

For fixed $M$, taking $r=M/\sqrt n$ in §2 yields
$$
\sup_{\|v\|\le M}|n(P_n\ell_{\theta_0+v/\sqrt n}-P_n\ell_0)-
(v^\top Z_n-\tfrac12v^\top I v)|\to_P0.
$$
The stochastic remainder is $\sqrt n r G_nF_{r,u}$ with vanishing supremum by $\|B_r\|_4\to0$; the expected expansion is uniform by its little-o definition. The quadratic maximizer $I^{-1}Z_n$ is tight and deflation from its maximum equals half the squared error in the $I$-norm. Compare the MLE with that trial point on fixed high-probability balls:
$$
\sqrt n(\hat\theta-\theta_0)=I^{-1}Z_n+o_P(1)
\Rightarrow (M,S,G)\sim N(0,\operatorname{diag}(\omega_0^2,\omega_0^2/2,6)).
$$
The components are independent. The constrained plane $\gamma_1=0$ has the same argument (or the explicit normal fit).

Let $T=\operatorname{cbrt}(G/k)$. The identity $n^{1/6}\hat t=\operatorname{cbrt}(\sqrt n\,\hat\gamma_1/k)$ gives joint convergence by continuous mapping. Centred mean and sd errors vanish on the slower direct scales. Applying the inverse chart, with $\sqrt{1+t^2}-1=t^2/(1+\sqrt{1+t^2})$, gives
$$
(n^{1/6}(\hat\xi-\xi_0),\ n^{1/3}(\hat\omega-\omega_0),\ n^{1/6}\hat\alpha)
\Rightarrow (-\omega_0T,\omega_0T^2/2,T/b).
$$
The limiting omega error is nonnegative; leading xi and alpha errors are deterministically proportional. The limits hold jointly with $(M,S,G)$, agreeing with the earlier report. No differentiable inverse delta method is needed.

For testing $H_0:\alpha=0$ with both nuisances free, the null is $\gamma_1=0$. The maximized quadratic gains are $Z_n^\top I^{-1}Z_n/2$ and the same expression omitting the skew component. Tightness and uniform expansion justify substituting the random maximizers. Thus
$$
2(\ell_n(\hat\theta)-\ell_n(\hat\theta_{H_0}))
=6 Z_{n,3}^2+o_P(1)\Rightarrow\chi^2_1,
$$
with $\ell_n$ the summed log likelihood. This is $G^2/6$ in the joint limit, the square of the standardized Hermite skew score. No even-power boundary or branch selection is involved.

Lean handoff: use the compact-ball remainder class and increment moment in §2, KC maximal inequality (dimension 3, $p=q=4$), geometric peeling above, quadratic comparison, and homeomorphism transfer. Reuse block Wald if the whole compactification is desired; direct competitive-set confinement plus compact Wald is another verified route. The family-specific algebra is Taylor in the smooth auxiliary variable and normalization, not a centred Hessian. The finite-polynomial score route of the earlier report is an alternative, not a requirement. No further family mathematical hypothesis is open for the specified truth; formalizing the generic chaining and these discharges is subsequent work.

## Literature

Eleven web searches plus searches within retrieved sources; proofs above are from the scalar density, not imported from a multivariate theorem.

- Azzalini (1985), *A class of distributions which includes the normal ones*, Scand. J. Statist. 12, 171–178. [Institutional record](https://www.research.unipd.it/handle/11577/142107). Original family and scalar centred proposal, also documented in Hallin–Ley §6.1.
- Azzalini and Capitanio (1999), *Statistical applications of the multivariate skew normal distribution*, JRSS B 61, 579–602. [Author's paper](https://www.azzalini.it/SN/paper98e.pdf). Scalar profile geometry improvement and difficulties extending the chart to the multivariate setting.
- Azzalini and Capitanio (2014), *The Skew-Normal and Related Families*, Cambridge University Press. [Publisher contents](https://www.cambridge.org/core/books/abs/skewnormal-and-related-families/contents/6526F9248803B762A62965679F009EAB) and [excerpt](https://assets.cambridge.org/97811070/29279/excerpt/9781107029279_excerpt.pdf). Bibliographic scope checked, not the full inference chapter.
- Arellano-Valle and Azzalini (2008), *The centred parametrization for the multivariate skew-normal distribution*, J. Multivariate Anal. 99, 1362–1382. [Publisher abstract](https://doi.org/10.1016/j.jmva.2008.01.020); corrigendum 100 (2009), 816. Extension and corresponding information; scalar matrix computed directly here.
- Rotnitzky, Cox, Bottai and Robins (2000), *Likelihood-based inference with singular information matrix*, Bernoulli 6, 243–284. [DOI](https://doi.org/10.2307/3318576). Odd leading order yields signed root rates; scope and theorem distinction reviewed in the earlier report. Their simple-null LR differs from our nuisance-free-to-vary symmetry null, derived directly above.
- Chiogna (2005), *A note on the asymptotic distribution of the maximum likelihood estimator for the scalar Skew-normal distribution*, Stat. Methods Appl. 14, 331–342. [Institutional abstract](https://cris.unibo.it/handle/11585/647098); [publisher](https://link.springer.com/article/10.1007/s10260-005-0117-7). Scalar singularity, rate and alternative chart; sixth-root behavior corroborated in Hallin–Ley.
- Hallin and Ley (2012), *Skew-symmetric distributions and Fisher information: a tale of two densities*, Bernoulli 18, 747–763. [Paper](https://arxiv.org/abs/1207.0282). General information rank-loss characterization. Hallin and Ley (2014), *The double sin of the skew-normal*, Bernoulli 20, 1432–1453. [Full paper](https://arxiv.org/pdf/1209.4177), §§3, 6.1: double singularity, sixth-root rate, centred formulas and regular root-$n$ centred rates. Their Gram–Schmidt chart is distinct from the moment chart; their scalar CP formulas agree with §1.

## 5. Numerical checks

The workstation run simulated 120 independent samples each at $n=128,1024,8192$, seed 637, under $N(0,1)$. Affine equivariance reduces arbitrary normal truth to this case. No package build. [Simulation script](2026-12-02-sn-ground-data/simulate.py) maximizes the exact normal-log-CDF expression using the direct and centred profiles separately. At fixed shape the nuisance coordinates are related by an invertible affine location/positive-scale map, so the optimizer in inverse scale and scaled location solves both fixed-shape problems; it uses a negative definite Hessian and checks the score. The two outer scalar optimizations are in $\alpha$ and $\gamma_1$ respectively (mapped grid nodes, shared nuisance cache, separate bounded scalar searches). This tests invariance of profile maximization, not independent full three-dimensional optimizer implementations.

The dossier's quadratic tail bound goes below the normal value and its concave log-CDF tangent bound covers the finite profile. On standardized data the average objective omitting the normalizing constant is $\log\eta+P_n[-z^2/2+\log(2\Phi(\alpha z))]$. Bound the log-CDF by its tangent at an anchor; the upper objective after maximizing over nuisance is bounded on a shape interval by its endpoint values, using the explicit optimizer in the dossier. Bisect until no remaining bound is more than 0.005 in **total** log likelihood above a feasible candidate. A failed inner score check, uncovered tail, exhausted interval budget, missed candidate or coordinate disagreement is a reported failure rather than a capped estimate. All 360 searches passed; both coordinate candidate heights agree within $10^{-6}$ total log likelihood. These are exact-arithmetic inequalities conditional on computed special functions/comparisons (allowance $2\cdot10^{-12}$ per datum for tangent upper bounds), not outward-rounded interval arithmetic. They bound the likelihood gap, not exact coefficient errors or uniqueness. The LR is within about 0.01 of the exact value conditional on these bounds. Coordinates are compared descriptively. The high-precision check also differentiates the closed form in $t$ at five $y$ values, checking Taylor coefficients through degree five with 60-digit arithmetic.

Marginal empirical KS distances to the predicted limits (descriptive, not convergence tests):

| n | bounded fits | centred mean | centred sd | centred skewness | direct xi | direct omega | direct alpha | LR vs chi-square(1) |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|
|128|120|0.0893|0.0967|0.0456|0.0585|0.1543|0.1780|0.0426|
|1024|120|0.0644|0.0945|0.1067|0.1069|0.1236|0.1204|0.0587|
|8192|120|0.0746|0.0532|0.0757|0.0732|0.0517|0.1059|0.0610|

| n | mean LR (limit 1) | rejection at 5% | max coordinate shape difference | max interval splits |
|---:|---:|---:|---:|---:|
|128|0.9573|0.0500|2.18e-6|56|
|1024|0.9403|0.0667|6.67e-7|142|
|8192|0.9434|0.0333|2.49e-6|300|

At the largest size the standardized centred empirical SDs are 1.015, 1.087, 0.970 and corresponding correlations 0.050, -0.093, 0.078 (mean–sd, mean–skew, sd–skew). Sampling variation at 120 replications is substantial (binomial SE for a 5% rejection fraction about 0.020). The direct shape approaches more slowly, consistent with the $O(t^2)$ relative inverse-map correction. LR tracks its one-degree-of-freedom limit well at these sizes. This does not prove a convergence rate for the approximation. No conditioning on failed fits was necessary.

Reproduce from the repository root, single-threaded slot and foreground for each:

    d=dev/research/evaluations/2026-12-02-sn-ground-data
    /tmp/umvl-cpu/run nice -n 10 python "$d/simulate.py"
    /tmp/umvl-cpu/run nice -n 10 env PYTHONDONTWRITEBYTECODE=1 python "$d/check.py"

[Raw fits](2026-12-02-sn-ground-data/fits.csv) · [Check script](2026-12-02-sn-ground-data/check.py) · [Check output](2026-12-02-sn-ground-data/check.txt).

Final checks on workstation: simulation and summary exited zero; the requested targeted test-changed --no-long-double recipe through run4 exited zero, selecting zero families (research-only changes). No code, dossier, fitter or golden changed. No package build, simbox run or Lean compilation was necessary.
