# A directional test for quadratic-mean differentiability

Let $w$ map a neighborhood of zero in $\mathbb R^d$ into $L^2(\mu)$, with actual versions $f(h,x)$. Fix a continuous linear map $A$ into that space. Assume

* $\|w(h)-w(k)\|_2\le L|h-k|$ locally.
* For each fixed $|v|\le1$, at almost every $x$ with $(Av)(x)\ne0$, the derivative of $t\mapsto f(tv,x)$ at zero is $(Av)(x)$.

The exceptional set can depend on $v$. The derivative in the Lean statement is two-sided.

**Theorem.** Under these assumptions,
$$
w(h)=w(0)+Ah+o_{L^2}(|h|)
\quad\Longleftrightarrow\quad
\forall |v|\le1,\qquad
\limsup_{t\downarrow0}\frac{\|w(tv)-w(0)\|_2^2}{t^2}\le\|Av\|_2^2 .
$$
There is no uniformity requirement on the directional upper bounds. For $w=2\sqrt{p_h}$ with normalized densities, the numerator is $4H^2(p_{tv},p_0)=8(1-\int\sqrt{p_{tv}p_0}\,d\mu)$. Thus pairwise affinities can supply both the Lipschitz and energy checks.

**Proof.** Necessity follows by substitution. For sufficiency take any sequence $t_n\downarrow0$ (positivity and convergence suffice), fix $v$, and write $u_n=(w(t_nv)-w(0))/t_n$, $a=Av$. Countably many version equalities hold simultaneously. The identity
$$
[(u_n-a)^2+2(a^2-u_n^2)]_+=[4a^2-(u_n+a)^2]_+
$$
gives an integrable bound $4a^2$. The expression tends to zero wherever $a\ne0$ by differentiation and vanishes wherever $a=0$. Integrate and apply the one-sided bound to get $\|u_n-a\|_2\to0$.

Put $R(h)=w(h)-w(0)-Ah$. If uniform convergence failed, choose nonzero $h_n\to0$ with $\|R(h_n)\|_2/|h_n|$ bounded below by a positive constant. Pass to a subsequence with $v_n=h_n/|h_n|\to v$. For $t_n=|h_n|$,
$$
\|R(h_n)\|_2/t_n\le (L+\|A\|)|v_n-v|+\|R(t_nv)\|_2/t_n\to0.
$$

**Gradient option.** If the secant is the average of $g_t(s,x)$ over a probability law on $s$, Jensen bounds its squared norm by the average of $\int g_t(s,x)^2\,d\mu(x)$. For an absolutely continuous segment take $s$ uniform on $[0,1]$ and $g_t(s,x)=D_v f(stv,x)$. The integrated directional bound must hold along each ray. An essential bound over ambient parameter volume can miss a whole ray in dimension two or higher. Keep the [thin-box argument](thin-boxes.md) for the ambient trace hypothesis.

**Scope.** [Rays.lean](../../lean/Asymptotics/Intrinsic/Rays.lean) proves the equivalence, the Jensen implication given the average representation and product integrability, and the chart envelope under the same selector hypotheses as before. Lean uses globally supplied versions, which can be extended arbitrarily outside the neighborhood together with the chart. For the supremum use actual simultaneous remainders with the required continuity and maximizing selector. Ray-dependent null sets suffice only for the differentiation step. Apply `ChartFlat.project` with local coverage and tangent evaluation to reach (U-H).

## Worked check with a free normal mean and scale

This example is a written calculation. Standardize the truth to $N(0,1)$ and take $p_h=N(m,e^{2s})$ for $h=(m,s)$. For the doubled square root, differentiation gives
$$
A(a,b)(x)=\sqrt{p_0(x)}\,[ax+b(x^2-1)],\qquad \|A(a,b)\|_2^2=a^2+2b^2.
$$
Completing the square gives the affinity between $h$ and $k=(m',s')$,
$$
\rho(h,k)=\cosh(s-s')^{-1/2}
  \exp\!\left(-\frac{(m-m')^2}{4(e^{2s}+e^{2s'})}\right).
$$
For $|s|,|s'|\le c$, use $1-e^{-u}\le u$ for $u\ge0$ and $\log\cosh z\le z^2/2$ (integrate $\tanh z\le z$ on the positive half-line). Then
$$
8(1-\rho(h,k))\le 2(s-s')^2+e^{2c}(m-m')^2.
$$
This supplies the local Lipschitz constant. Along $h=t(a,b)$ with $k=0$, the second-order expansion gives
$$
-8\log\rho(h,0)=t^2(a^2+2b^2)+o(t^2).
$$
The upper bound $8(1-\rho)\le-8\log\rho$ finishes the ray check. This verifies DQM. The selector and projection steps have their own hypotheses.

## One segment test for the entire regular ledger

The following is a **written verification** for the local DQM and Lipschitz step of all 422 [chart rows](coverage.csv). It uses the energy calculations already in [applications](applications.md). It does not assume the previously derived DQM conclusion. Keep every row's conditions, including fixed endpoints, parameter restrictions and fixed integer cells.

**Segment criterion.** Take a ball in a finite-dimensional chart, a sigma-finite observation measure, a jointly measurable real kernel $w$ with $w_0\in L^2$, and a jointly measurable gradient $G$ (zero where undefined). Suppose

1. For every trial $h$, the ordinary parameter derivative exists for almost every observation. For every parameter segment the sections are absolutely continuous along it for almost every observation.
2. At almost every $x$ with $A(x)=G(0,x)\ne0$, $G(h,x)\to A(x)$ as $h\to0$.
3. With $J(h)=\int |G(h,x)|^2d\mu(x)$,
   $\limsup_{h\to0} J(h)\le J(0)<\infty$.

Then $w$ is locally Lipschitz into $L^2$ near zero, passes the ray test with prediction $v\mapsto A\cdot v$, and is DQM. For an unnormalized kernel apply smooth normalization afterward.

**Proof.** Write $G_h=G(h,\cdot)$. The vector identity
$$
[|G_h-A|^2+2(|A|^2-|G_h|^2)]_+=[4|A|^2-|G_h+A|^2]_+
$$
has right side bounded by $4|A|^2$ and tending to zero almost everywhere. Integration and assumption 3 imply $\|G_h-A\|_2\to0$. This step only uses domination at the truth, even for moving singularities. Fubini along each chosen segment and assumption 1 give, almost everywhere in $x$,
$$
w_k-w_h=\int_0^1 G_{h+s(k-h)}\cdot(k-h)\,ds.
$$
Thus Jensen gives a Lipschitz constant $\sqrt{\sup J}$ on a smaller ball. Along $0$ to $tv$, the squared norm of the divided increment is at most $\int_0^1\|G_{stv}\cdot v\|_2^2 ds\to\|A\cdot v\|_2^2$. This is exactly the input to the ray theorem. In fact subtracting $A$ inside the segment identity gives DQM directly. Under these stronger hypotheses the segment proof stands on its own.

### Audit by proof route

| Routes | Families | Rows | Source of the assumptions |
|---|---:|---:|---|
| L, P, B, J, W, Q | 43 | 287 | Continuous definable sections, smooth away from trial-specific exceptional points, continuous integrated energy |
| E | 23 | 47 | Exponential domination at outer vertices |
| T, D | 9 | 53 | Common square-integrable derivative bound |
| M | 9 | 35 | Common bound after taking a norm over each latent fiber |
| Total | 84 | 422 | Local charts only |

Run `python3 inventory.py --check` here to check the partition and counts. The code checks assignments and source keys. The mathematical checks follow.

* **L.** Away from the Laplace knot and fixed support edges the displayed roots are smooth, including the removable slash value. Substitution in the two location-scale derivative formulas expresses $J$ through fixed finite integrals times continuous scale factors. Fixed data transformations include Weibull, inverse Weibull and log-logistic.
* **P, B.** Off finitely many endpoints, each fixed observation stays on the same smooth branch locally. For P the standardized squared location derivative has lower-edge power $pa-3$, requiring $pa>2$ when location moves. For B the corresponding power is the moving edge's shape minus three. A fixed edge contributes no such pole. The integrable bounds after substitution in [P and B](applications.md#p-power-tails-and-moving-lower-endpoints) give continuity of $J$. In particular, the shape-only beta chart needs no shape-above-two restriction.
* **J.** Omit the finitely many true joins for gradient continuity and the trial joins for differentiability at each trial. Split the energy integral there. The GED and SGED moving-knot bound has power $2v_*-2>-1$. The two-piece Gaussian and Student bounds, Huber and double-Pareto tails, and the triangular mode calculation give continuous energy in the other charts. Preserve the actual moving-knot restriction when reported parameters are held.
* **W.** The positive-coordinate powers, exponential tails and the Prentice continuation in [W](applications.md#w-positive-shapes-and-thin-tails) give continuity under the integral. For shifted Fréchet and fatigue use the shifted variable in the integral, omitting the current endpoint for differentiation.
* **Q.** Interior inverses are smooth by nonzero quantile slope, including the removable zero-shape limits. Off the true finite endpoints, exterior observations stay exterior locally. Integrate the fixed-observation derivatives in the trial quantile coordinate. The bounds in [Q](applications.md#q-moving-supports-through-quantiles) are integrable for Tukey $\lambda<1/2$ and GEV/GPD $\xi>-1/2$, with the GPD threshold held.
* In all six routes the kernel versions used in the calculations have continuous definable restrictions to compact segments off fixed null sets. Finite smooth monotone pieces and continuity yield absolute continuity by integrating on each piece up to its endpoints. Work before nondefinable normalizations or smooth changes of coordinate. The energy majorants in the **trial's integration variable** establish assumption 3. Assumption 2 is checked at **fixed observation**.
* **E, T, D.** The larger exponential box or the common smooth derivative bounds in [applications](applications.md) give all three assumptions by ordinary differentiation and dominated convergence. The exponential shortcut for normalized natural parameters is $\rho(\eta,\zeta)=\exp(\psi((\eta+\zeta)/2)-(\psi(\eta)+\psi(\zeta))/2)$, with log partition $\psi$. Taylor expansion gives the doubled-root ray energy $v^T\nabla^2\psi(\eta)v$. The same formula covers smooth subcharts by the chain rule.
* **M.** For each observation take the norm of the joint root in the latent fiber. A positive fiber norm is differentiable with derivative bounded by the norm of the joint derivative. The common joint majorant in [M](applications.md#m-integrating-out-a-latent-variable) therefore gives a common marginal majorant by Fubini. This uses the marginal derivative, since the joint information alone can be strictly too large.

The [normalization and restriction rules](theory.md#3-an-energy-criterion) transfer these results. The 287 definable rows still use the selector for (U). The other 135 have the direct smooth envelope proof. None of the 627 excluded rows are reclassified, and no estimator comparison, rank or global conclusion changes.

### When to stop

For this ledger the segment test already covers the entire local search pool. The reason is that the family calculations give more than the general [ambient trace theorem](theory.md#3-an-energy-criterion) asks for. They give differentiability for almost every observation **at each trial**, pointwise gradient continuity at the truth off null sets, and an ordinary upper limit for $J$. An ambient essential upper limit alone may discard a whole segment. Differentiability at the truth alone need not imply convergence of nearby gradients. Retain the general theorem for weaker data. The [Lean segment theorem](lean-plan.md#strict-differentiability-and-energy) now proves the common analytic implication, including strict differentiability. The individual family bounds and envelope checks remain separate.
