# From log increments to an intrinsic MLE theorem

[Population calculation](README.md) · [Lean root theorem](../../../lean/Asymptotics/Intrinsic/Pointwise.lean) · [Lean log criterion](../../../lean/Asymptotics/Intrinsic/LogTangent.lean) · [Axiom checks](root-axioms.txt)

The same integrable function that controls the population contrast also controls squared root increments. This lets us go straight to [the intrinsic Gaussian theorem](../intrinsic.md). The decisive additional statistical input is a bound on how rich the local class is. The example below shows how badly a consistent ordinary MLE can behave without one.

## The law formulation

Work with actual measurable nonnegative probability density versions $q\in\mathcal Q$ relative to $\mu$, with truth $p\in\mathcal Q$. Write
$$
d_q=2(\sqrt q-\sqrt p),\quad H(p,q)=\|d_q\|_2/2,\quad B_r=\{q:H(p,q)\le r\}.
$$
Fix a finite-dimensional subspace $T\subset L^2(\mu)$ supported on $\{p>0\}$ and orthogonal to $\sqrt p$. Let $v_q=\Pi_T d_q$ using fixed basis versions and set $R_q=d_q-v_q$. Assume the following.

1. **Domination.** For some $W\in L^1(\mu)$, for every sufficiently small $r>0$ and every $q\in B_r$,
   $(\sqrt q-\sqrt p)^2\le W r^2$ almost everywhere. The exceptional set may depend on $q$.
2. **Pointwise tangency.** Outside a common null set, $\sup_{q\in B_r}|R_q(x)|/r\to0$.
3. **Separability.** Each sufficiently small ball admits a countable set of trials whose residuals approximate every residual by a sequence pointwise off a common null set for that ball. Sequences may depend on the trial but must work simultaneously over observations. Continuity in a separable metric chart suffices.
4. **Complexity.** The square-root densities on one fixed ball are VC-subgraph. For example, bounded pairwise crossings suffice on the line. This is one sufficient choice.
5. **Reachability.** For each $u\in T$, the distance from $u$ to $\{\sqrt n\,d_q:q\in\mathcal Q\}$ tends to zero.

For iid observations from $p$, suppose the fitted law $\widehat q_n$ is Hellinger-consistent, has measurable scaled chord, and maximizes the ordinary total log likelihood up to $o_P(1)$. More precisely, for each $\delta>0$ the fit belongs to the model, has positive likelihood and is within $\delta$ of every positive-likelihood competitor with probability tending to one. Use outer probabilities for failures. Then
$$
2\sqrt n\,(\sqrt{\widehat q_n}-\sqrt p)\ \Rightarrow\ N_T(0,I_T).
$$
The limit is a standard Gaussian on $T$, embedded in $L^2(\mu)$. Existence, consistency and the likelihood comparison are separate obligations. The Lean statement supplies an isometry $J$ into $T$, centered isotropic score coordinates $s$, and coefficients $a_q$ with $Ja_q=v_q$ represented by $\sqrt p\langle s,a_q\rangle$. In the displayed formulation take an orthonormal basis of $T$ and divide its elements by $\sqrt p$ on the truth support, using zero elsewhere. Lean also asks for the usual Borel and second-countability instances of the ambient Hilbert space.

### Why it works

The projection has norm at most $2r$ on $B_r$, so for each trial
$$
R_q(x)^2\le 8[W(x)+p(x)\|s(x)\|^2]r^2
$$
almost everywhere. Take the supremum of the squared residuals divided by $r^2$ over the countable set. This is measurable. Its bound holds simultaneously over the countable set, and separability makes it the full supremum almost everywhere. Along any sequence of radii tending to zero the supremum tends to zero almost everywhere by pointwise tangency. Dominated convergence proves (U-H). The same sequences restricted to $\{p>0\}$ approximate $R_q/\sqrt p$ under the true law. The existing VC theorem therefore gives the empirical control and the Gaussian limit. This argument uses neither strict differentiability of a chart nor two-trial Lipschitz bounds.

## A common-carrier shortcut

Write $q=p e^{u_q}$ locally. The identity
$$
q-p-pu_q=(\sqrt q-\sqrt p)^2+
 2p(e^{u_q/2}-1-u_q/2)
$$
has two nonnegative terms. The [gap bound](README.md) $q-p-pu_q\le Wr^2$ on $B_r$ gives condition 1 immediately. For condition 2 it suffices, simultaneously at almost every $x$, that the ratio identity hold locally,
$$
\sup_{q\in B_r}|u_q(x)|=O_x(r),\qquad
\sup_{q\in B_r}|\sqrt{p(x)}u_q(x)-v_q(x)|=o_x(r).
$$
On $\{p>0\}$ the second estimate implies the first because $|v_q(x)|\le 2r\sqrt{p(x)}\|s(x)\|$. On a common zero set take $u_q=0$. The exponential Taylor error is then $O_x(r^2)$. These are the inputs of the checked theorem **from_log_gap**. The square-root route itself does not require a common carrier. For example, at a point where $p=0$ the root bound can still hold for nonzero $q$.

### Returning to a regular parameter chart

[FirstChart](../../../lean/Asymptotics/Intrinsic/FirstChart.lean), [ChartGaussian](../../../lean/Asymptotics/Intrinsic/ChartGaussian.lean) and [ChartLimit](../../../lean/Asymptotics/Intrinsic/ChartLimit.lean) formalize the following version. Let $p=f_0$ and use an open finite-dimensional chart with pointwise log derivative $A_x$ at zero and the gap bound $f_h-p-pu_h\le W\|h\|^2$. Require actual versions on a common carrier with the pointwise expansion valid off one common null set. Set $Lh=\sqrt p\,A_xh$, and assume $I=L^*L$ is positive definite. Require that every sufficiently Hellinger-close trial admits a representation with $h$ tending uniformly to zero as the ball shrinks. This last condition prevents remote branches from escaping the local analysis.

**Lean inputs.** In logChartLimit the chart maps a closed ball of positive radius into the model of measurable, nonnegative, normalized densities. The coverage equality is equality of the specified density functions. Off one null set require $u_x(0)=0$, continuity on the ball, $f_h(x)=p(x)\exp u_x(h)$ there and a derivative at zero $A_xh=\langle s(x),Bh\rangle$. The gap bound may hold almost everywhere separately for each trial, with one integrable $W$. Supply an invertible linear $B$ and a measurable centered square-integrable $s$ with second moment the identity under the truth. This factors the information as $B^*B$. Lean takes centering and the factorization as inputs.

By the identity, $|d_{f_h}|^2\le4W\|h\|^2$ almost everywhere for each $h$. Taking directional limits first on a countable dense set gives $\|L_x\|^2\le4W(x)$ almost everywhere. Along every sequence $h\to0$, dominated convergence gives $d_{f_h}=Lh+o_{L^2}(\|h\|)$. Normalization gives $\langle\sqrt p,Lh\rangle=0$ by differentiating the squared norm. Full rank gives $H(p,f_h)\asymp\|h\|$ locally. In $T=\operatorname{ran}L$, projection therefore gives $v_{f_h}=Lh+o_{L^2}(\|h\|)$. Because $T$ is finite dimensional the latter error is also $o_x(\|h\|)$ using its fixed basis versions. The same $W$ up to a constant and the pointwise log derivative now give conditions 1 and 2. The rays $h=b/\sqrt n$ reach $Lb$. Continuous sections and continuous projected coordinates on a separable chart give condition 3. Verify complexity separately.

**Statistical inputs and conclusion.** For IID data require finite VC-subgraph dimension of the square roots on one Hellinger ball. The reported increments $m_n$ converge in probability to zero. Both $m_n$ and the scaled chord are a.e. measurable, with the Borel and second countability hypotheses in the theorem. For every fixed positive tolerance, with probability tending to one the fitted density belongs to the model, both it and the truth are positive on the sample, and its total log likelihood is within tolerance of every sample-positive trial. Exact maximizers qualify on events with these properties. The theorem gives
$$
\sqrt n\,m_n\Rightarrow B^{-1}Z,\qquad Z\sim N(0,1_d).
$$
The proof first embeds $v$ as $Jv=\sqrt p\,\langle s,v\rangle$. The intrinsic theorem FirstChart.gaussian needs only law consistency and gives $JZ$ for the scaled doubled chord. For reported increments, continuity at zero already gives law consistency. Composing the chord with $B^{-1}J^*$ gives a map $g$ with derivative the identity. Locally $\|h-g(h)\|=o(\|g(h)\|)$, so tightness of $\sqrt n\,g(m_n)$ makes the scaled difference negligible. This last step is undoChart.

**Interpretation on paper.** For a consistent reported fit on that branch, applying $(L^*L)^{-1}L^*$ gives the usual covariance $I^{-1}$. Restricting to a fixed linear slice with inclusion $C$ gives $(C^*IC)^{-1}$. Neither the 353 population rows nor the marginal Jensen argument verify these extra requirements automatically.

## Stress test. Arbitrarily slow ordinary MLEs

This strengthens the [continuous-parameter example](../ordinary-stress.md#3-central-control-alone-fails-even-with-one-continuous-parameter). The tangent projection here is exactly the parameter. For **any** prescribed positive sequence $a_n\to0$ we can make every exact MLE satisfy $|\widehat t_n|/a_n\to\infty$ almost surely while $\widehat t_n\to0$ almost surely.

Take independent fair signs $Y,Z_0,Z_{j,k}$ under the truth, which is also our reference measure. Binary digits on the unit interval give a realization. Put $r_j=2^{-j}$ for sufficiently large $j$. Choose strictly increasing integers $N_j\ge r_j^{-3}$ so that $a_n\le r_{j+1}^2$ whenever $n>N_j$. Block $j$ contains $2^{2N_j}$ fresh signs $Z_{j,k}$. On $[r_j,3r_j/2]$ let $b_t$ visit every sign in the block, starting and ending at $Z_0$. Schedule the visits inside $[r_j,r_j+r_j^2]$. Between consecutive signs $U,V$ use $\cos(\alpha)U+\sin(\alpha)V$ with $\alpha$ increasing continuously from zero to $\pi/2$. Outside the blocks use $Z_0$. Thus $Eb_t=0$, $\|b_t\|_2=1$, $|b_t|\le\sqrt2$, and $b_t$ is independent of $Y$.

On a sufficiently small compact interval about zero set
$$
\sqrt{q_t}=\sqrt{1-t^2/4-|t|^3/4}+\tfrac t2Y+\tfrac{|t|^{3/2}}2 b_t .
$$
The root stays uniformly positive and has squared norm one. The doubled chord projects **exactly** to $tY$, proving identification and reachability. We have $H\asymp|t|$, a uniform $O(|t|^{3/2})$ residual, a bounded gap majorant and continuous root sections even at zero. A finite sup-norm net for the compact log-density curve gives the uniform strong law. Strict Jensen and compactness give strong consistency of all maximizers. Continuity gives attainment and a measurable maximizing choice.

For $N_{j-1}<n\le N_j$ the probability that no sign of block $j$ is positive at every observation is at most $\exp(-2^{2N_j-n})\le\exp(-2^n)$. Almost surely, eventually some visited sign fits the whole sample. Also $|\sum_i Y_i|\le n^{2/3}$ eventually by Hoeffding and Borel–Cantelli. Uniformly in the observations,
$$
\log q_t=tY+|t|^{3/2}b_t+O(t^2).
$$
The successful trial gains at least $(1-o(1))n r_j^{3/2}$ since $n\ge r_{j-1}^{-3}$ makes $n^{-1/3}/\sqrt{r_j}\to0$. Every $|t|\le r_j/4$ gains at most $(\sqrt2/8+o(1))n r_j^{3/2}$. Thus every maximizer has $|\widehat t_n|>r_j/4$, proving the claim. Taking $a_n=n^{-1/2}$ breaks root-$n$ tightness itself.

The VC hypothesis fails in every neighborhood. For any fixed number of observations choose a sufficiently large block and one visited sign per binary labeling. Fix $Y=1$ at all observations and prescribe the visited signs according to the labels. Take the deterministic part of the root at $r_j$ as a common threshold. That part varies across the visits by $O(r_j^2)$, smaller than the signed term of order $r_j^{3/2}$. This proves shattering. The example shows the need for some complexity control, without singling out VC as necessary.
