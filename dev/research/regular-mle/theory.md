# Square-root envelopes and pointwise maximum likelihood

This note concerns iid observations at **one fixed truth**. The key bound controls a supremum inside an integral by a supremum outside it. Its complexity depends on a one-dimensional observation, even when all model parameters vary simultaneously.

## Setup and main result

Translate the true parameter to zero in an open ball in $\mathbb R^d$. Use the actual finite density versions $p_h$ with respect to a sigma-finite Borel measure $\mu$, and write $q_h=\sqrt{p_h}$. Norms without a subscript on vectors are Euclidean. By definable we always mean in a fixed structure, allowing real constants. We use the standard o-minimality theorem for the real exponential field in the applications. The norm $\|\cdot\|_2$ is in $L^2(\mu)$ unless a probability is specified. Differentiability in quadratic mean (DQM) means
$$
q_h=q_0+Ah+R_h,\qquad Ah=\tfrac12 h^Ts q_0,\qquad \|R_h\|_2=o(|h|).
$$
Here $s$ is the score, taken zero off $S=\{q_0>0\}$, $P$ is the true law and $I=Pss^T$. Any $L^2$ derivative has this representation. On $S^c$, two-sided difference quotients of a nonnegative function force its derivative to vanish, by taking a.e. convergent subsequences from each side in each coordinate. The stronger property is
$$
\tag{U} \left\|\sup_{|h|\le r}|R_h|\right\|_2=o(r).
$$

**Main result.** Suppose the observation is real, the square roots are jointly definable in one o-minimal expansion of the real field and, outside one common null set, continuous in the parameter throughout a neighborhood. Either of the following suffices for (U) and a likelihood expansion uniform on bounded local displacements.

1. DQM at zero and a pairwise Hellinger Lipschitz bound on a neighborhood. DQM throughout the neighborhood with locally bounded information suffices.
2. Finite energy at zero and the upper limit condition in Section 3. Continuity at zero of the integrated squared gradient, with the convention there, suffices.

If $I$ is positive definite, a maximum on a sufficiently small fixed closed ball has the efficient linear expansion and the usual likelihood gain law. The same applies to consistent global near-maximizers with total log likelihood loss $o_P(1)$. Section 5 states the comparison required for constraints. The proof also applies to normalized kernels and smooth submodels. A separate smooth-envelope argument handles densities whose definability has not been established.

## 1. A maximal inequality

Let $x$ be real, with a sigma-finite Borel reference measure $\mu$. A Borel subset of the line can be used by restricting the measure. Definability below means joint definability in one fixed o-minimal expansion of the real field, with real constants. For a nondefinable observation subset, require a definable extension in the observation variable.

Let $F(h,x)$ be real valued and definable for $h$ near zero in $\mathbb R^d$ and $x$ on the line. Suppose $F(0,\cdot)=0$, and outside **one** null set the section in $h$ is continuous throughout a fixed neighborhood. Assume on the closed ball $B_r$ that
$$
\|F(h,\cdot)-F(k,\cdot)\|_2\le L\|h-k\|,\qquad
a(r)=\sup_{h\in B_r}\|F(h,\cdot)\|_2.
$$
There is a constant $C$ depending only on the definable family such that
$$
\boxed{\quad \int\sup_{h\in B_r}|F(h,x)|^2\,d\mu(x)
\le C L r\,a(r).\quad} \tag{1}
$$
The same $C$ works for sufficiently small radii and any admissible $L$. The supremum is measurable by definability.

**Proof.** For each $(r,x)$ choose the lexicographically first maximizer of $|F(h,x)|$ on $B_r$ when the section is continuous there, and zero otherwise. The maximizer set in the first case is nonempty compact. This gives a definable map $b_r(x)$ attaining the envelope almost everywhere.

The key bound is on the total variation of $b_r$ along the observation line. For each coordinate $j$, the sets
$$
\{x:b_{r,j}(x)>s\}
$$
have at most $K$ connected components uniformly over $r,s,j$, by o-minimal cell decomposition with parameters. For any finite increasing list $x_i$, the indicator of such a set changes at most $2K$ times. Integrating this count from $-r$ to $r$ bounds the sum of absolute coordinate increments by $4Kr$. Therefore
$$
\sum_{i=2}^m\|b_r(x_i)-b_r(x_{i-1})\|\le4dKr.
$$
This counts jumps as well. There is no requirement of a continuous selector.

Take a countable dense subset of the image of $b_r$, choosing one preimage for each point. For any finite prefix sort its preimages in increasing order, put $h_i=b_r(x_i)$ and prepend $h_0=0$. For each observation $y$ telescope the squares, then use Cauchy–Schwarz in $y$:
$$
\begin{aligned}
\int \max_{i\le m}|F(h_i,y)|^2\,d\mu(y)
&\le\sum_{i=1}^m\int |F(h_i,y)^2-F(h_{i-1},y)^2|\,d\mu(y)\\
&\le 2a(r)L\sum_{i=1}^m\|h_i-h_{i-1}\|\\
&\le 2(1+4dK)Lr\,a(r).
\end{aligned}
$$
The finite maxima increase with the prefixes, regardless of the sorting. By common almost-everywhere continuity the countable supremum equals the envelope almost everywhere, since the image contains a maximizer for each good observation. Monotone convergence proves (1).

**What did the work?** Only the maximizing displacements need a short ordered traversal. The inequality works without definability whenever a countable envelope-determining set admits finite traversals of length $O(r)$ starting at zero. For one parameter the whole interval has this property for any observation space. For many parameters and one real observation, definability supplies it.

## 2. The statistical theorem

At an interior truth write $q_h(x)=\sqrt{p_{\theta_0+h}(x)}$ for the actual square-root densities. Suppose they are jointly definable, continuous in $h$ on a neighborhood outside one common null set, and locally Lipschitz **as a map into** $L^2(\mu)$, i.e. $\|q_h-q_k\|_2\le L_0\|h-k\|$ on a ball. Then DQM at the truth is equivalent to (U) there. The parameter dimension is arbitrary and finite.

Indeed DQM gives an $L^2$ derivative $Ah=\frac12 h^Ts q_0$ and $a(r)=\sup_{B_r}\|q_h-q_0-Ah\|_2=o(r)$. The derivative has a definable representative. For each coordinate take the right limit of $(q_{te_j}(x)-q_0(x))/t$ at zero, setting it to zero if no finite limit exists. O-minimal monotonicity gives an extended limit for each $x$. Along a subsequence the $L^2$ convergence gives almost-everywhere convergence to the coordinate derivative, so the limit is finite and correct almost everywhere. There are only finitely many coordinates.

Apply (1) to $F(h,x)=q_h(x)-q_0(x)-(Ah)(x)$ with $L=L_0+\|A\|$. The bound is $o(r^2)$, exactly (U). The reverse implication follows by taking a single displacement. In particular if the ordinary DQM remainder is $O(r^{1+\eta})$ in norm, the supremal remainder is $O(r^{1+\eta/2})$ in norm.

**Fisher information corollary.** DQM throughout a neighborhood and a locally bounded largest eigenvalue of Fisher information suffice for the pairwise Lipschitz hypothesis. The derivative norm is $\sqrt{\lambda_{\max}(I)}/2$. Apply the ordinary mean value inequality to every unit scalar projection in $L^2$ along the segment from $h$ to $k$. No continuity of the information is necessary. A bound only at the truth does not give this argument.

**Normalizers.** It suffices that $q_h=c(h)w_h$ with a definable $w$ and positive locally Lipschitz $c$ differentiable at zero. The constant need not be definable. The assumptions on $q$ transfer to $w=q/c$, and the result transfers back by the product rule. Indeed the product remainder is $c(h)R_w(h)+(c(h)-c(0))Dw_0h+(c(h)-c(0)-Dc_0h)w_0$. For the VC argument one can let the scalar multiplier vary freely in an enlarged definable class. For square roots obtained by normalizing $w$ directly, DQM in the sense of $L^2$ differentiability of $w$ and local Lipschitz continuity of $w$ give the corresponding properties of $1/\|w_h\|_2$ when the norm is nonzero.

## 3. An energy criterion

The [thin-box argument](thin-boxes.md) proves the same differentiation step by selecting parallel secants. It also describes the transfer to Hellinger balls.

Let $w_h(x)$ be the actual square-root density or a nonzero unnormalized kernel, jointly definable on a parameter ball and the observation line, with $w_0\in L^2(\mu)$. It suffices that

* outside one common null set, $h\mapsto w_h(x)$ is continuous throughout the ball,
* $E_0=\int|A|^2d\mu<\infty$ and, writing $G(h,x)$ for the ordinary gradient where defined and zero elsewhere, with $A(x)=G(0,x)$,
$$
\limsup_{r\downarrow0}\ \operatorname*{ess\,sup}_{0<|h|<r}\int|G(h,x)|^2d\mu(x)\le E_0.
$$

Then $h\mapsto w_h$ is differentiable at zero into $L^2$ with derivative $h\mapsto A\cdot h$ and satisfies (U) as a kernel. In defining energy, assign zero to the **entire gradient** wherever the full Fréchet derivative fails to exist. This convention only makes the upper-limit test harder at the truth. If the ordinary gradient exists almost everywhere at the truth, this is just the usual energy there.

For the absolute continuity step below, a continuous definable function on a compact segment has only finitely many monotone smooth pieces. Integrating its derivative on each open piece and passing to the endpoints gives the full increment and a finite absolute integral. Summing proves absolute continuity.

The essential supremum uses Lebesgue measure on parameters. Continuity of the integrated energy at the truth is a convenient sufficient check. There is no assumption of pointwise continuous gradients around the truth or gradient existence almost surely at every nearby parameter.

**Pairwise bound.** For each good observation, the continuous definable section is differentiable Lebesgue-a.e. by cell decomposition and absolutely continuous along every compact segment by piecewise monotonicity and piecewise smoothness. Fix any two endpoints in a smaller ball. Translate their segment by a generic small vector. By Fubini over translations, segment time and observations, for almost every translation the directional derivative agrees almost everywhere with the gradient pairing and the integrated energy is bounded by a common constant $M^2$ at almost every segment time. The fundamental theorem and Minkowski give $\|w_{h+z}-w_{k+z}\|_2\le M|h-k|$ for these translations $z$. Take such $z\to0$ and apply Fatou using the common continuity set. This gives the bound for every pair and ensures all sections are in $L^2$.

**Blow up the whole ball.** On the open unit ball $B$ with normalized volume, set
$$
V_r(v,x)=(w_{rv}(x)-w_0(x))/r,\qquad D_v V_r=G(rv,x).
$$
The derivative identity is weak on the product space in the $v$ coordinates, by linewise absolute continuity, Fubini and integration by parts against smooth compactly supported tests in $v$. The pairwise bound gives bounded $L^2(B\times\mu)$ norms for $V_r$. Let $D$ be the set of observations at which the parameter section is differentiable at zero. Only on $D$ do we assert $V_r\to A(x)\cdot v$ pointwise. There this gives weak convergence in $L^2(B\times D)$ by boundedness and truncation on finite measure sets. Test the derivative identity against smooth compactly supported functions of $v$ times $L^2$ functions of $x$ supported on $D$. By density and boundedness this gives weak convergence of the gradients on $B\times D$ to $A$. In particular their inner products with $A$ tend to $E_0$. This is also true on the entire space since $A=0$ off $D$. The squared norms of the gradients on the **entire** space have limsup at most $E_0$ by the energy condition. Expanding the squared distance to $A$ proves strong convergence on the whole space. No energy is left for exceptional observations.

Apply Poincaré on $B$ to $W_r=V_r-A\cdot v$, subtracting its $v$-average $c_r(x)$. Then $\|W_r-c_r\|_{L^2(B\times\mu)}\to0$. The functions $v\mapsto\|W_r(v,\cdot)-c_r\|_2$ are uniformly Lipschitz by the pairwise bound. Their suprema on the closed ball tend to zero since any fixed-height excursion occupies a uniformly positive volume. At $v=0$ we get $\|c_r\|_2\to0$. This proves ordinary $L^2$ differentiability, uniformly over directions. The maximal inequality (1) gives (U). Normalize a kernel as in Section 2.

**Why this proof matters.** A direct argument from almost-everywhere convergence of nearby gradients fails under the new hypotheses. On $0<x<1$ let
$$
w_{u,v}(x)=1+u x+v-2\min\{(v-u^2x)_+,u^2\}.
$$
Near zero this positive kernel has derivative $(x,1)$ at zero, but the $v$ derivative along $v=u^2$ is $-1$ for every $0<x<1$. Its square is one a.e. in $x$ at every parameter and the $u$ derivative is $x+O(|u|)$. The integrated energy is continuous at zero. No observation has a $C^1$ neighborhood of zero. The remainder is directly bounded by $2u^2$. This is an example for the unnormalized kernel criterion.


For clarity, in the kernel version the energy is computed for the kernel itself. Alternatively, when checking a normalized model with smooth pieces, the integral of the squared root gradient is one quarter of the trace of ordinary information. At the truth this identification uses a.e. existence of the ordinary gradient. The zero convention in Section 3 is a test on the function, and does not assert this existence. A fixed density factor can always be absorbed into the reference measure.

## 4. From a square-root envelope to empirical control

An alternative [local oscillation argument](strict.md#3-one-oscillation-bound-gives-both-uniformities) uses the selector on translated balls and avoids a separate VC check. In one parameter the [path inequality alone](strict.md#4-a-scalar-shortcut-and-a-sharp-obstruction) suffices.

Use measurable classes or outer expectations and measurable estimator selections. Let $X_i$ be iid from $P$. On $S$ put $g_h=2(q_h/q_0-1)$ and $D_h=g_h-h^Ts$, zero elsewhere. Write $\mathbb G_n=\sqrt n(P_n-P)$. We need
$$
\tag{2}
E^*\sup_{|h|\le r}|\mathbb G_n g_h|=O(r),\qquad
E^*\sup_{|h|\le r}|\mathbb G_n D_h|=o(r)
$$
uniformly in $n$. Under (U) the pointwise absolute envelopes have $L^2(P)$ norms $O(r)$ and $o(r)$ respectively, by division on $S$. Uniformly definable classes are VC-subgraph. Adjoin a free vector $y$ in place of $s(x)$ and then pull back by $x\mapsto(x,s(x))$. Scalar normalization constants can be free parameters. The VC covering bound has fixed polynomial complexity independent of radius, so the uniform entropy maximal inequality gives (2). See [sources](references.md). This use of definability for entropy is separate from Section 1.

**Smooth alternative.** On a common full-measure set suppose $q_h(x)$ is continuously differentiable throughout a ball and $\sup_h |\nabla q_h|\le H\in L^2(\mu)$. Then $H_r=\sup_{|h|\le r}|\nabla q_h-\nabla q_0|$ tends to zero in $L^2$ by domination. The mean value bound gives (U). For (2) the parameter Lipschitz coefficients of $g$ and $D$ on $S$ are bounded by $2H/q_0$ and $2H_r/q_0$. For any such class $f_h$ vanishing at zero with Lipschitz coefficient $J$, symmetrization gives an upper bound twice the expected supremum of the absolute signed sums $n^{-1/2}\sum_i\epsilon_i f_h(X_i)$ with independent fair signs. Conditional on the sample, increments are sub-Gaussian with scale at most $|h-k|\sqrt{P_n J^2}$ by the product cosh bound. Use successive nets of meshes $2^{-j}r$ and cardinalities at most $(1+2^{j+1})^d$, starting with zero. Join each point to a nearest parent. A union bound and integration of the tails give expected maximal increment at level $j$ at most $C_d 2^{-j}r\sqrt{j+1}\sqrt{P_nJ^2}$. Sum, pass by continuity and take expectations to get $C'_d r\|J\|_{P,2}$. Thus both bounds follow without a VC assumption.

**Marginalization under the smooth alternative.** Suppose $w_h(x,z)$ is a nonnegative joint square root, with a fixed conditional integration measure $\nu_x(dz)$ and outer measure $\mu(dx)$. Assume the smooth alternative on this product and strictly positive marginal norms throughout the local parameter ball for almost all $x$ in the common support. Then $q_h(x)=\|w_h(x,\cdot)\|_{L^2(\nu_x)}$ is continuously differentiable there. Indeed Fubini and dominated convergence give $C^1$ dependence into the fiber Hilbert space, and the derivative of the norm at a nonzero vector is its unit-vector pairing. Hence $|\nabla q_h(x)|\le\|H(x,\cdot)\|_{L^2(\nu_x)}$, a square-integrable bound. Common identically zero fibers can be discarded. This covers fixed binning, sums over counts and continuous latent variables. No observed information rank conclusion follows just from this contraction.

**Restriction.** A fixed invertible data transformation transports (U) by change of measure. For a differentiable parameter map $h=\phi(k)=Bk+o(|k|)$, the new remainder is $R_{\phi(k)}+A(\phi(k)-Bk)$, hence (U) persists. In (2) take a supremum on a larger ball plus $o(r)|\mathbb G_n s|$ for the remainder. The new information is $B^T I B$. This allows smooth, even nondefinable, reported coordinates and held slices. Restrict information before inversion.

## 5. Likelihood, localization and selection

Let $\ell_n(h)$ denote the total log likelihood relative to truth, with $\log0=-\infty$, and $Z_n=n^{-1/2}\sum_i s(X_i)$. Suppose (U) and (2) hold. The alternative mass $m_h$ off $S$ is at most $\|R_h\|_2^2$. Normalizing $(1+g_h/2)^2$ on $S$ gives
$$
Pg_h=-Pg_h^2/4-m_h=-h^TIh/4+o(|h|^2).
$$
The second equality follows by Cauchy–Schwarz and DQM. Comparison with the first-order expansion gives $Ps=0$, so $Z_n\Rightarrow N(0,I)$.

For $|t|\le M$ set $h=t/\sqrt n$. All following errors are uniform on that ball. By (2),
$$
\sum_i g_h(X_i)=t^TZ_n-t^TIt/4+o_P(1).
$$
By (U), $E\sum_i\sup_h D_h(X_i)^2=o(1)$. Cauchy–Schwarz and the law of large numbers thus give $\sum_i g_h(X_i)^2=t^TIt+o_P(1)$. Moreover $\max_i |s(X_i)|/\sqrt n=o_P(1)$ by the union bound and integrable squared tails. Consequently $\max_i\sup_h|g_h(X_i)|=o_P(1)$, which simultaneously rules out loss of observed support. Expand $2\log(1+g/2)=g-g^2/4+O(|g|^3)$. The sum of absolute cubic terms is bounded by the maximum increment times the sum of squares. Hence
$$
\tag{3}
\sup_{|t|\le M}|\ell_n(t/\sqrt n)-t^TZ_n+t^TIt/2|=o_P(1).
$$

Suppose now $I\succ0$. Choose $\rho>0$ small enough that $Pg_h\le-c|h|^2$ for $|h|\le\rho$, and (2) holds out to $2\rho$. On the shell $a\le|h|\le\min(2a,\rho)$,
$$
\ell_n(h)\le\sqrt n\mathbb G_n g_h-cna^2.
$$
By (2) and Markov, the probability of any value at least $-1$ there is at most $C/(\sqrt n a)$ if $cna^2\ge2$. Sum over $a=2^jK/\sqrt n$ to get $O(1/K)$. A fit in the ball beating truth up to $o_P(1)$ is thus root-n tight. A consistent fit enters the ball with probability tending to one.

Suppose the fit is within $o_P(1)$ in total value of the supremum on that ball, or is a consistent global near-maximizer with this accuracy. Both the scaled fit and $b_n=I^{-1}Z_n$ are tight. Compare the fit with $b_n/\sqrt n$ in (3) on a sufficiently large fixed scaled ball. Completing the square bounds half the squared information distance to $b_n$ by twice the uniform expansion error plus the optimization loss. Sending $n$ then the radius to infinity gives
$$
\sqrt n\hat h_n=I^{-1}Z_n+o_P(1),\qquad
2\ell_n(\hat h_n)=Z_n^TI^{-1}Z_n+o_P(1)\Rightarrow\chi_d^2.
$$
A continuous density version on the compact ball attains a maximum by continuity of the product. A measurable choice follows by measurable compact maximization, modifying on the common null set. The result holds for every measurable choice. Under fixed local shifts $v/\sqrt n$, the singular mass is at most $nm_{v/\sqrt n}=o(1)$. The limiting likelihood ratio from (3) has mean one. The first and third lemmas of Le Cam give contiguity and tilt the score to $N(Iv,I)$, proving regular efficiency after centering.

If the feasible set locally equals a closed convex cone $C$ through the truth, replace $b_n$ by its information projection onto $C$. The projection inequality gives the same distance bound and the doubled gain is the squared information norm of that projection up to $o_P(1)$, by orthogonality to the residual. This applies to coordinate bounds in a regular ambient extension. It does not determine exact finite-sample face selection. A score root or a maximum on an uncontrolled shrinking neighborhood need not satisfy the comparison. See [counterexamples](counterexamples.md).
