# Population curvature from log increments

[Checked proof](Contrast.lean) · [422 settings](screen.csv) · [Earlier compression experiment](../pair/README.md)

The [intrinsic continuation](roots.md) connects this gap bound to the Gaussian MLE theorem and tests the complexity requirement.

## One bound to check

Fix a truth $p$ in a normed parameter space and a reference measure $\mu$ on a fixed carrier. In a neighborhood of $p$ let $f_q=\exp(\ell_q)$ be measurable probability densities with real log densities. Write $h=q-p$ and $u=\ell_q-\ell_p$. Suppose that almost everywhere $\ell$ is Fréchet differentiable **at $p$** with derivative $A_x$, with measurable evaluations $x\mapsto A_x h$. Assume that for some integrable $W$ and all sufficiently small $h$, almost everywhere

$$
\max(f_p,f_q) u^2 \le W\|h\|^2.
$$

Then
$$
E_p[\ell_{p+h}-\ell_p] =
-\tfrac12 E_p[(A_X h)^2]+o(\|h\|^2).
$$

The Lean statement `Contrast.quadratic` also asks explicitly for $f_p(A_xh)^2\le W\|h\|^2$. This follows on paper by applying the first inequality to $h/n$ and passing to the limit for each fixed $h$. Only a countable union of null sets is involved for that $h$. No common null set over all directions is needed. The Lean lemma `secants` supplies both bounds together whenever $f_t\le D$ and $\|D\ell_t\|^2\le B$ on a parameter ball, by the mean value theorem with $W=DB$. Take both bounds at the same observation, with separate suprema over trial parameters. A bound on $f_t\|D\ell_t\|^2$ at matching parameters alone does not imply this argument.

### Proof

Use $g(u)=e^u-1-u$. The inequalities $e^u\ge 1+u$ and $e^{-u}\ge1-u$ give

$$
0\le g(u)\le u(e^u-1)\le \max(1,e^u)u^2.
$$

For the last step bound the exponential derivative on the segment from zero to $u$. Thus $f_p g(u)$ is integrable, and so is $f_p u=f_q-f_p-f_p g(u)$. Normalization gives $-E_p u=E_p g(u)$. Pointwise, $u=A_xh+o(\|h\|)$ and $g(u)=u^2/2+O(|u|^3)$. Hence

$$
\frac{f_p[g(u)-(A_xh)^2/2]}{\|h\|^2}\to0,
\qquad
\left|\frac{f_p[g(u)-(A_xh)^2/2]}{\|h\|^2}\right|\le 2W.
$$

Apply dominated convergence. This proves a full neighborhood limit, including changing directions. It requires neither a derivative of the score nor a separate centering argument. Centering and a score CLT remain relevant to the random linear term of an MLE theorem.

## Screen of the ordinary likelihood table

The [script](screen.py) preserves each mask, truth restriction, global verdict and comparison status from [the raw table](../raw_table.csv). The 627 rows already outside that regular ledger remain outside. Counts concern the population calculation in an ambient chart. They do not certify efficient limits or imply that every estimator uses the ambient chart.

| Argument | Rows | Families | Examples |
|---|---:|---:|---|
| Exponential families and fixed transformations | 47 | 23 | Beta, gamma, Poisson |
| Location and scale | 22 | 8 | Weibull, slash |
| Power edges with fixed endpoints | 70 | 15 | GB2, Burr, beta prime |
| Other smooth tail bounds | 47 | 9 | Transformed gamma, fixed-location Fréchet |
| Student tails | 40 | 5 | Student, skew Student, two-piece Student |
| Joins and skew normal | 34 | 6 | Huber, Laplace, triangular |
| Moving cusps | 40 | 2 | GED, skew GED |
| Other count laws | 18 | 4 | Negative binomial, Yule–Simon |
| **Direct written arguments** | **318** | **72** | **301 interior candidates, 5 interior and bound, 9 bound only, 3 within cell** |
| Marginalization by conditional Jensen | 35 | 9 | NIG, EMG, binned distributions |
| **Combined written coverage** | **353** | **81** | **336 interior candidates, 5 interior and bound, 9 bound only, 3 within cell** |
| Mixed support regimes deferred | 13 | 3 | GEV, GPD, Tukey lambda |
| Moving endpoints | 56 | 7 | Free endpoints of nonstandard beta and Pareto models |

Seven families occur in both fixed and moving rows. Among the combined rows 346 have dimension at most three. This only screens the dimension restriction of the previous chaining theorem.

### Why the direct bounds work

Use the parameterizations and tail calculations in [the chart notes](../applications.md). Work on a sufficiently small closed parameter box in the interior, or on a smooth ambient extension at a fitted bound. Smooth parameter changes with bounded derivative preserve the increment test locally. Restricting to held coordinates preserves it as well. A fixed change of data can absorb its Jacobian in the reference measure.

* **Exponential.** Enlarge a compact natural-parameter box slightly. The sum of the unnormalized kernels at the outer vertices absorbs the inner density supremum times $1+\|T\|^2$ for the sufficient statistic $T$. This covers all strictly positive beta shapes. The restriction that both shapes exceed two concerns moving endpoints. Fixed scale or threshold reductions include half-normal, Pareto and power.
* **Location.** On a bounded location and positive scale box, Cauchy and slash have quadratic reciprocal tails and bounded scores. Logistic scores grow at most linearly against exponential tails. On the thin side of Gumbel the largest score grows at most exponentially times a polynomial and the largest density decays double exponentially. On the other side polynomial growth suffices. Taking logs covers Weibull, its inverse and log-logistic.
* **Power.** For the fixed-threshold kernel in section P of the chart notes take $D$ proportional to $y^{c-1}$ near zero and $y^{-1-c}$ at infinity for some $c>0$, and $B=C(1+\log^2 y)$. Bounded beta edges, including Kumaraswamy and generalized beta, use the analogous positive powers at each end and both squared logs. For example $1-y^a$ is uniformly comparable to $1-y$ near one, and $y^a\log y/(1-y^a)$ remains bounded there.
* **Thin.** Use section W with the smallest tail exponent for decay and largest exponent for polynomial or exponential score growth. For generalized gamma at Prentice shape zero, $H(t)=\int_0^1(1-v)e^{vt}dv$ gives $D\le Ce^{-c|z|}$ uniformly for small shapes. The score bound grows at most polynomially times $e^{\epsilon |z|}$ by shrinking the shape interval. Choose $2\epsilon<c$. Away from zero the side with $Qz<0$ has polynomial scores against exponential tails and the other has double exponential decay. Differentiation of the normalizer is justified by the same bounds. Only fixed locations enter for fatigue and Fréchet.
* **Student.** Use $D=C(1+|x|)^{-1-\nu_*}$ and $B=C(1+\log^2(1+|x|))$ for a positive local lower bound $\nu_*$. The skew multiplier in section T is bounded away from zero on its compact argument range. The two-piece version uses bounded positive widths and matching heights at its knot. Reported mean and SD require the existing $\nu>2$ restriction.
* **Join.** For continuous pieces, telescope log increments across the join using the larger of the two slope bounds. Laplace, log double Pareto and Huber admit polynomial score growth against exponential tails. Two-piece normal and skew normal use polynomial growth against a Gaussian bound, by the Mills ratio for skew normal. With fixed triangular endpoints and interior mode the parameter slopes are bounded. A single exceptional observation at the truth is harmless.
* **Cusp.** The derivative supremum over moving knots may be infinite. Freeze the exponent at its truth value $v$ for the knot displacement $d$. For $1/2<v<1$ and $z=x-m\ne0$, the power increment is bounded by $C|d||z|^{v-1}$. Use the mean value theorem when $|d|<|z|/2$, and the bound $C|d|^v$ otherwise. This also handles a change of side with separate bounded coefficients. For $v\ge1$ use a polynomial bound. Vary widths and exponent at the new knot using bounded $t^a|\log t|$ near zero for $a$ bounded away from zero. A stretched exponential dominates the tails. Near the true knot the squared singularity is integrable precisely for $v>1/2$ when the knot moves. The restrictions on fitting the shape still apply.
* **Counts.** Use the uniform gamma-ratio and digamma bounds in section D. Polynomial tails with exponent strictly above one absorb squared logarithms for beta-negative-binomial and Yule–Simon. Negative binomial has exponential decay and at most linear scores. Beta-binomial on each fixed finite design is immediate.

### A weaker bound that survives marginalization

In the proof the actual requirement is $f_p g(u)\le W\|h\|^2$, together with the linear term bound. The latter follows with $2W$ by taking directional limits as above. The distinction matters because the maximum of two densities times a squared log ratio need not behave well under averaging.

Write $k_t(x,y)$ for a positive joint density on fixed fibers and $f_t(x)=\int k_t(x,y)\,dy$. At fixed $x$ take expectation under the conditional law with weights $k_p(x,y)/f_p(x)$. Put $U=\log(k_q/k_p)$ and $v=\log(f_q/f_p)$. Then $E[e^U\mid x]=e^v$. Convexity of $r-1-\log r$ gives

$$
f_p(x)g(v)\le\int k_p(x,y)g(U)\,dy\le\|h\|^2\int W(x,y)\,dy.
$$

This proves the needed domination for the observed contrast by Tonelli. The conditional integral is well defined almost everywhere because the joint bound is integrable. On a small box let $D$ dominate joint densities and $B$ dominate squared joint log derivatives with $D(1+B)$ integrable. Then $D\sqrt B$ dominates the joint density derivatives. Differentiate under the fiber integral almost everywhere and divide by $f_p>0$ to get the observed log derivative. Conditional Cauchy–Schwarz bounds its squared evaluation times $f_p$ by $\|h\|^2\int DB\,dy$.

The joint bounds in [section M](../applications.md#m-integrating-out-a-latent-variable) apply with these separate majorants. For the uniform–Gaussian convolution (`bhatt`), exponentially modified Gaussian and folded normal use polynomial factors against Gaussian or Gaussian–exponential tails. For NIG use the joint bound with exponential suppression in $y+1/y+x^2/y$, absorbing all polynomial factors. For Poisson–inverse Gaussian keep the conditional Poisson mass in $D$ and sum it first. Skellam uses two Poisson counts and factorial tails. Discrete gamma, normal and Weibull use fixed bins with the continuous bounds above. Fibers can carry counting measure, and values on common null sets can be discarded.

### Where to stop

Some mixed rows may split into fixed-carrier subcases. When arbitrarily close trials remove a set of positive true probability the expected log contrast is minus infinity. A Hellinger expansion can still make sense there.

The [pair experiment](../pair/README.md) remains the benchmark for measured savings. The Student [free](../../../lean/Asymptotics/Families/StudentRegular.lean#L930) and [held](../../../lean/Asymptotics/Families/StudentHeldSmallDf.lean#L194) proofs still consume Hessian data. [Two-piece Student](../../../lean/Asymptotics/Families/TwoPieceStudentLimit.lean#L22) uses a relative score law in dimension four. The [Laplace proof](../../../lean/Asymptotics/NonSmooth/Laplace.lean#L285) also controls the empirical kink. Replacing only population curvature retires none of those consumer obligations. A useful next comparison would pair this contrast with a shared empirical theorem for the normalized log increments and check the same free and held outputs. Stop a migration for compression if the old local proofs remain necessary or if the replacement plus adapters is larger.

## Verification boundary

The Lean experiment is a standalone research file. It checks the contrast theorem with both choices of bound, the mean value criterion and the conditional Jensen inequality. The marginalization proof combining the fiber derivatives, conditional laws and integrability is written above. The table is a mathematical screen, with two explicit Lean applications.

* `StudentSmallDf.contrast_expansion` covers the existing three-dimensional Student chart at every positive reciprocal degrees-of-freedom coordinate. It uses the score component of the existing joint derivative bound and the existing variance identity. The dependency that supplies the bound still contains Hessian calculations.
* `Contrast.Laplace.expansion` covers arbitrary location and unit scale, with quadratic coefficient one half. The proof uses the one-Lipschitz absolute value and discards the single observation at the true location for differentiation.

From this directory, run `python3 screen.py --check`. With the repository's pinned Lean environment, run the following from `dev/lean`.

```sh
lake build Asymptotics.Families.StudentSmallDf
LEAN_NUM_THREADS=1 lake env lean ../research/regular-mle/contrast/Contrast.lean
```

The [axiom output](axioms.txt) records the six checks. No production proof was replaced in this experiment.
