# Stratified localization and argmax for maximum likelihood at boundary truths

For likelihood ratios with nulls and drifting truths see
[the cutoff as a supremum over limit experiments](../uniform-wilks/limits.md#existence-location-and-height).

2026-12-06 · research note, written before any Lean work · not machine-checked.
Written by a Claude agent run (no subagents). Literature claims are marked as
**checked** (bibliographic data and abstract-level content confirmed by a web search on
2026-12-06) or **memory** (from memory and not re-verified; theorem numbers may be off).

Conventions. $H^2(p,q)=\int(\sqrt p-\sqrt q)^2\,d\mu\in[0,2]$ (no factor $\tfrac12$),
$\operatorname{Aff}(p,q)=\int\sqrt{pq}\,d\mu=1-\tfrac12H^2(p,q)$. Log-likelihoods take values
in $[-\infty,\infty)$, with $\log 0=-\infty$. "Tight" means uniformly tight for large $n$:
for every $\varepsilon>0$ there is a compact $K$ with $\limsup_n P(\hat h_n\notin K)\le\varepsilon$.

---

## 0. Summary

**The theorem in words.** The truth $\theta_0$ is a point of the closure $\bar\Theta$ of the
family, possibly a limit model. Near $\theta_0$ the closure is a finite union of strata.
Each stratum has its own $n$-dependent chart and its own limit experiment (Gaussian shift,
cone, polynomial cusp, Poisson edge, compensated Poisson, soft wall, ...). The local
parameter spaces of all strata are glued into **one** separable metric space $\mathbb L$.
Seams, including "seams at infinity" of a stratum's own coordinates (for example $\beta=\infty$
on the GB2 soft branch), become ordinary points of $\mathbb L$. Then:

* **(A) Localization.** The stochastic part is chart-free. If the closure has finite local
  metric dimension in Hellinger distance near $p_0$, any estimator competitive with the truth
  ($\ell_n(\hat\theta_n)\ge\ell_n(\theta_0)-O_P(1)$) satisfies
  $\sqrt n\,H(p_{\hat\theta_n},p_0)=O_P(1)$, whatever the strata. All heterogeneity of rates
  sits in the **deterministic** function $\Gamma_n(h)=n H^2(p_{\Phi_n(h)},p_0)$ on the glued
  chart. If the charts exhaust the $n^{-1/2}$ Hellinger ball and $\Gamma_n$ is equi-coercive
  on $\mathbb L$, the glued local coordinate $\hat h_n$ is tight. The pointwise limit of
  $\Gamma_n$ is $-2\log E\,e^{Z(h)/2}$, the Hellinger transform of the limit experiment. That
  gives a quick necessary check of any predicted limit process.
* **(B) Argmax.** Write the local log-likelihood ratio process as $Z_n=G_n(\cdot,W_n)$, with a
  driving element $W_n\to_d W$ in a separable metric space. Assume $G_n$ satisfies a limsup
  inequality towards $G$ along all convergent sequences (including sequences running into
  seams), plus recovery at the maximizer. If $G(\cdot,W)$ has an a.s. unique maximizer and
  $\hat h_n$ is tight and near-maximizing, then
  $(W_n,\hat h_n,\sup Z_n)\to_d(W,\operatorname{argmax}G(\cdot,W),\max G(\cdot,W))$.
  The stratum label converges jointly when the limit argmax a.s. avoids the label's
  discontinuity set. Otherwise its limit probabilities are only sandwiched, and pinning them
  needs a separate exact-selection argument.

**Verdict on novelty.** The abstract theorems are known results in new packaging, not new
mathematics.

* Theorem B is the argmax continuous-mapping theorem for upper semicontinuous processes under
  hypo-convergence (Knight; Molchanov; Salinetti–Wets; Geyer 1994; compare van der
  Vaart–Wellner Thm 3.2.2 with the extended continuous mapping theorem 1.11.1). It is
  restated in a driving-element form that avoids topologizing spaces of processes.
* Theorem A is the Hellinger rate theorem (Wong–Shen; van der Vaart–Wellner 3.2.5 with
  3.4.4), followed by a three-line deterministic step. Ibragimov–Has'minskii's affinity
  condition $E Z_n^{1/2}(u)\le e^{-g_n(|u|)}$ is exactly equi-coercivity of $\Gamma_n$ in a
  single linear chart.

Your guess, item by item:

* **(a)** It locates the real content correctly, but that content is a family-specific
  hypothesis (covering plus equi-coercivity of $\Gamma_n$ through seams), not a general
  theorem.
* **(b)** Gluing is needed, but as topology it is routine. The content is the seam limsup
  condition, a diagonal limit in $(n,\text{distance to seam})$, and it has to be proved
  family by family.
* **(c)** This is not new.

The useful new pieces are organizational:

* the decomposition of every boundary case into five checkable obligations (§2.4);
* the observation that the "global localization wall" is a population Hellinger-geometry
  problem once the chart-free $\sqrt n$ Hellinger rate is available;
* the $\Gamma$ check;
* seam absorption: unattained stratum suprema become seam maxima, so the glued limit has an
  argmax where a single stratum would not;
* the label sandwich.

No published theorem combining random selection between strata of *different experiment
types* turned up within the search budget. Random selection among Gaussian faces is classical
(Chernoff, Self–Liang, Drton, locally conic models).

**Plausibility.** The proofs below are complete, modulo one cited maximal inequality (the
bracketing bound behind (M); §3.2). The open items are the per-family obligations (GB2,
half faces), first-order ties (half-Laplace $v=1$, parity/sign problems), and exact label
laws at lower strata (§8).

---

## 1. Setting

### 1.1 Model, closure, estimators

$(\mathcal X,\mathcal A,\mu)$ is a $\sigma$-finite measure space. $\bar\Theta$ is an index set
of probability densities $p_\theta$ ($\theta\in\bar\Theta$), each finite-valued and
measurable. $\Theta\subset\bar\Theta$ is the family, and $\bar\Theta\setminus\Theta$ are the
limit models of whatever compactification is used. Theorem A needs no topology on
$\bar\Theta$. The observations $X_1,X_2,\dots$ are iid with density $p_0=p_{\theta_0}$,
$\theta_0\in\bar\Theta$. Define $\ell_n(\theta)=\sum_{i\le n}\log p_\theta(X_i)\in[-\infty,\infty)$;
a.s. $\ell_n(\theta_0)>-\infty$.

* $\theta$ is an **$\eta$-maximizer** if $\ell_n(\theta)>-\infty$ and
  $\ell_n(\theta)\ge\sup_{\bar\Theta}\ell_n-\eta$ (this forces the supremum to be finite).
* $\hat\theta_n$ is **competitive with the truth** if
  $\ell_n(\hat\theta_n)\ge\ell_n(\theta_0)-T_n$ with $T_n=O_P(1)$. Every $O_P(1)$-maximizer
  is competitive. Theorem A needs only competitiveness.

### 1.2 The glued local space

**Definition 1 (stratified local chart at $\theta_0$).**
1. $\mathbb L$ is a separable metric space with a base point $o$.
2. $\mathbb L=L_1\sqcup\dots\sqcup L_J$ is a finite partition into strata, with closures
   $F_j=\overline{L_j}$. A **seam point** of $L_j$ is a point of $F_j\setminus L_j$; it
   belongs to another stratum.
3. For each $n$ there is a set $\mathbb L_n\subset\mathbb L$ with $o\in\mathbb L_n$ and a map
   $\Phi_n:\mathbb L_n\to\bar\Theta$ with $\Phi_n(o)=\theta_0$. $\Phi_n$ need not be
   injective, continuous or surjective.

Seams at infinity are made into points by the choice of metric. For example, the GB2 soft
branch with coordinates $(u,\beta)\in\mathbb R\times(0,\infty)$ is completed to
$\mathbb R\times(0,\infty]$ with metric $|u-u'|+|1/\beta-1/\beta'|$. The slice $\beta=\infty$
is the sharp stratum, and $\Phi_n(u,\infty)$ is the sharp limit model. Strata enter the
theorems only through verification (Proposition S) and labels.

### 1.3 Local processes and driving elements

The local log-likelihood ratio process is

$$
Z_n(h)=\begin{cases}\ell_n(\Phi_n(h))-\ell_n(\theta_0), & h\in\mathbb L_n,\\ -\infty,&h\notin\mathbb L_n,\end{cases}
\qquad Z_n(o)=0 .
$$

A **representation** is a separable metric space $\mathcal W$, random elements $W_n$ of
$\mathcal W$, and maps $G_n:\mathbb L\times\mathcal W\to[-\infty,\infty)$ with
$Z_n(h)=G_n(h,W_n)$ for all $h$, a.s. One always exists ($W_n=Z_n$ itself, see Corollary B′).
The useful choices are structural:

* a score/remainder process in $C(K)$ for Gaussian parts;
* rescaled top-order statistics or spacings in $\mathbb R^{\mathbb N}$ for edges;
* products of these;
* exact couplings in which $W_n=W$ for all $n$. The Rényi/exponential-race coupling used in
  `LeftGB2CompactExperiment` is of this kind.

Extra statistics ("marks") that should converge jointly are simply appended to $W_n$.

### 1.4 The Hellinger function on the chart

$$
\Gamma_n(h)=n\,H^2\!\left(p_{\Phi_n(h)},p_0\right),\qquad h\in\mathbb L_n .
$$

---

## 2. Main results

### 2.1 Theorem A (localization through the Hellinger rate)

Let $m_\theta=\log\dfrac{p_\theta+p_0}{2p_0}$ on $\{p_0>0\}$ and
$\mathbb G_n=\sqrt n(\mathbb P_n-P_0)$. Assume:

* **(N)** $\hat\theta_n$ is competitive with the truth.
* **(C)** Hellinger consistency: $H(p_{\hat\theta_n},p_0)\to0$ in outer probability.
* **(M)** Local modulus: there are $\delta_0>0$ and $C_M<\infty$ such that, for all $n$ and
  $0<\delta\le\delta_0$,

  $$
  E^*\sup_{\theta\in\bar\Theta:\,H(p_\theta,p_0)\le\delta}\left|\mathbb G_n m_\theta\right|\le C_M\left(\delta+n^{-1/2}\right).
  $$

Then **(A1)** $\sqrt n\,H(p_{\hat\theta_n},p_0)=O_P(1)$.

If in addition:

* **(Cov)** for each $M<\infty$, eventually $\{\theta\in\bar\Theta: nH^2(p_\theta,p_0)\le M\}\subset\Phi_n(\mathbb L_n)$;
* **(Coerc)** for each $M<\infty$ there are a compact $K_M\subset\mathbb L$ and $n_M$ with
  $\{h\in\mathbb L_n:\Gamma_n(h)\le M\}\subset K_M$ for $n\ge n_M$;

then **(A2)** $P^*(\hat\theta_n\notin\Phi_n(\mathbb L_n))\to0$, and every (measurable)
$\hat h_n\in\Phi_n^{-1}(\hat\theta_n)$ is tight in $\mathbb L$.

*Sufficient condition for (M)* (memory; van der Vaart–Wellner 1996, Lemma 3.4.3 and the
proof of Thm 3.4.4). **(E)** local bracketing entropy: with
$\mathcal P_\delta=\{p_\theta:H(p_\theta,p_0)\le\delta\}$,

$$
N_{[\,]}\left(\varepsilon,\mathcal P_\delta,H\right)\le\left(A\delta/\varepsilon\right)^D,\qquad 0<\varepsilon\le\delta\le\delta_0 .
$$

Brackets for $p$ of Hellinger size $\varepsilon$ give brackets for $m_p$ of Bernstein size
$\lesssim\varepsilon$, and the Bernstein-norm maximal inequality gives

$$
E^*\|\mathbb G_n\|_{\mathcal M_\delta}\lesssim J\left(1+\frac{J}{\delta^2\sqrt n}\right),\qquad
J=\int_0^\delta\sqrt{1+D\log(A\delta/\varepsilon)}\,d\varepsilon=c_{A,D}\,\delta .
$$

That is (M). Bracketing numbers add over a finite union, so (E) can be checked **stratum by
stratum**, but uniformly up to each seam.

### 2.2 Two auxiliary localization lemmas

**Lemma A.3 (envelope peeling; elementary).** Let $g_n:\bar\Theta\to[0,\infty]$ be any gauge.
Suppose that for $n\ge n_0$ and $k\ge k_0$ the shell $\{k\le g_n<k+1\}$ is covered by $N_k$
sets $V$. For each $V$ let $\bar u_V\ge\sup_{\theta\in V}p_\theta$ pointwise be a measurable
envelope with $\operatorname{Aff}(\bar u_V,p_0)^n\le e^{b-ck}$. Then for every $t$ and $K\ge k_0$:

$$
\sup_{n\ge n_0}P^*\left(\exists\theta:\ g_n(\theta)\ge K,\ \ell_n(\theta)\ge\ell_n(\theta_0)-t\right)\le e^{t/2+b}\sum_{k\ge K}N_k e^{-ck}.
$$

If $N_k$ grows polynomially, this tends to $0$ as $K\to\infty$, so any competitive estimator
has $g_n(\hat\theta_n)=O_P(1)$. The lemma needs no chaining and is indifferent to
$-\infty$. It is sharp in edge directions. In a $\sqrt n$ direction it loses a logarithm
(Remark 3.3).

**Lemma A.5 (Γ is the Hellinger transform of the limit).** Fix $h$ with $h\in\mathbb L_n$
eventually, and suppose $Z_n(h)\to_d Z(h)$ in $[-\infty,\infty)$. Then

$$
E\,e^{Z(h)/2}=\lim_n\left(1-\tfrac12H^2(p_{\Phi_n(h)},p_0)\right)^n,
$$

and

$$
\Gamma_n(h)\to\Gamma(h):=-2\log E\,e^{Z(h)/2}\in[0,\infty].
$$

Consequently, given marginal convergence, (Coerc) implies that $\Gamma$ is coercive on
$\mathbb L$: $\{\Gamma\le M'\}\subset K_M$ for $M'<M$. Coercivity of $h\mapsto-2\log Ee^{Z(h)/2}$
is therefore a **necessary** check on any predicted limit process. It is not sufficient,
because (Coerc) is uniform in $n$.

### 2.3 Theorem B (argmax on the glued space)

Let $\mathbb L$ and $\mathcal W$ be separable metric spaces, $G_n,G:\mathbb L\times\mathcal W\to[-\infty,\infty)$,
and $Z_n=G_n(\cdot,W_n)$. Write $\eta$-maximizer of a function $f$ for a point $h$ with
$f(h)>-\infty$ and $f(h)\ge\sup f-\eta$.

* **(B1)** $W_n\to_d W$ in $\mathcal W$ ($W_n$ Borel; $W$ defined on some $(\Omega',Q)$).
* **(B2)** There is a Borel $\mathcal W_0$ with $Q(W\in\mathcal W_0)=1$ such that for every
  $w\in\mathcal W_0$, every strictly increasing $(n_k)$ and every sequence $w_k\to w$:
  * (i) *limsup inequality:* if $h_k\to h$ in $\mathbb L$, then
    $\limsup_k G_{n_k}(h_k,w_k)\le G(h,w)$;
  * (ii) *recovery at the maximizer:* there are $h_k\to a(w)$ with
    $\liminf_k G_{n_k}(h_k,w_k)\ge G(a(w),w)$.
* **(B3)** For $w\in\mathcal W_0$, $G(\cdot,w)$ has exactly one maximizer $a(w)$, and
  $a:\mathcal W_0\to\mathbb L$ and $M(w)=G(a(w),w)$ are Borel.
* **(B4)** $\hat h_n$ is Borel and tight in $\mathbb L$. For deterministic $\eta_n\to0$,
  $P_*\left(\hat h_n\text{ is an }\eta_n\text{-maximizer of }Z_n\right)\to1$.

**Conclusion.** With $S_n=\sup_{\mathbb L}Z_n$ (assumed measurable), in
$\mathcal W\times\mathbb L\times[-\infty,\infty]$:

$$
\left(W_n,\hat h_n,S_n\right)\to_d\left(W,a(W),M(W)\right).
$$

In particular $M(W)<\infty$ a.s.

**Theorem B-set (no uniqueness).** Drop (B3). Replace (B2)(ii) by
$\liminf_k\sup_{\mathbb L}G_{n_k}(\cdot,w_k)\ge\sup_{\mathbb L}G(\cdot,w)$. Then for every
closed $C\subset\mathbb L$:

$$
\limsup_n P(\hat h_n\in C)\le Q^*\left(\operatorname{argmax}G(\cdot,W)\cap C\neq\emptyset\right).
$$

**Remarks.**
1. Nothing requires $\mathbb L$ to be compact or locally compact. Nothing requires $G$ to be
   continuous or finite, or $Z_n$ to converge in $\ell^\infty$. Uniqueness is needed only in
   the limit.
2. (B2)(i) with $w_k\equiv w$ and $h_k\equiv h$ is not needed separately. Upper
   semicontinuity of $G(\cdot,w)$ is not assumed; the conclusion does not need it.
3. If $\hat\theta_n$ is an $\eta_n$-maximizer over $\bar\Theta$ and
   $\hat\theta_n=\Phi_n(\hat h_n)$, then $\hat h_n$ is an $\eta_n$-maximizer of $Z_n$, because
   every value of $Z_n$ is a log-likelihood difference of a point of $\bar\Theta$.
4. If $o\in\mathbb L_n$, then $S_n\ge0$, and (B2)(i) gives $G(o,w)\ge0$, so $M(w)\ge0$.

**Corollary B′ (hypo-convergence form).** Let $\mathbb L$ be locally compact, second
countable and Hausdorff. Let $\mathrm{USC}(\mathbb L)$ be the upper semicontinuous functions
into $[-\infty,\infty]$, with the Fell topology on hypographs in $\mathbb L\times[-\infty,\infty]$.
On LCSH spaces this topology is compact metrizable and coincides with Painlevé–Kuratowski
convergence (memory; Molchanov 2005, Beer 1993). Suppose $Z_n\to_d Z$ in $\mathrm{USC}(\mathbb L)$,
$Z$ a.s. has a unique maximizer with a Borel argmax map, and (B4) holds. Then
$\hat h_n\to_d\operatorname{argmax}Z$. Take $\mathcal W=\mathrm{USC}(\mathbb L)$ and
$G_n(h,f)=G(h,f)=f(h)$: (B2)(i) is the outer-limit half of hypograph convergence, and
(B2)(ii) is the inner-limit half at the point $(a,f(a))$. This is, up to packaging, the
classical argmax theorem for epi/hypo-convergence in distribution (Knight; Molchanov;
Salinetti–Wets; Rockafellar–Wets Thm 7.33 for the deterministic part).

**Corollary C (likelihood ratio).** Under (B1)–(B4), suppose $\hat\theta_n=\Phi_n(\hat h_n)$
is an $\eta_n$-maximizer over $\bar\Theta$. Then

$$
\sup_{\bar\Theta}\ell_n-\ell_n(\theta_0)\in[S_n,S_n+\eta_n],
$$

so $2(\sup_{\bar\Theta}\ell_n-\ell_n(\theta_0))\to_d2M(W)$, jointly with $(W_n,\hat h_n)$.
A likelihood ratio against a sub-hypothesis follows by applying Theorem B to both fits with a
common driving element.

### 2.4 Proposition S (where the strata enter)

Use the partition $L_1,\dots,L_J$, the closures $F_j$, and the label $\lambda(h)=j$ for
$h\in L_j$.

* **S1 (stratum-wise tightness).** If for each $j$ and $\varepsilon$ there is a compact
  $K_j\subset\mathbb L$ with $\limsup_nP(\hat h_n\in L_j\setminus K_j)\le\varepsilon$, then
  $\hat h_n$ is tight. Likewise (Coerc) holds if it holds on each $L_j\cap\mathbb L_n$.
  Compactness is required in $\mathbb L$, so a stratum's coordinate may run into its seam.
* **S2 (convergence through seams).** (B2)(i) holds iff for every $j$ it holds for sequences
  $h_k\in L_j$. Each $j$ splits into two parts:
  * *stratum convergence* for limits $h\in L_j$;
  * the **seam condition** for limits $h\in F_j\setminus L_j$: stratum $j$'s finite-$n$
    processes, approaching a seam point $s$ of another stratum $i$, are asymptotically
    dominated by stratum $i$'s limit $G(s,w)$. This is a joint limit in $n$ and in distance
    to the seam.

  (B2)(ii) is needed only at the single point $a(w)$, within whichever stratum contains it.
* **S3 (uniqueness across strata).** Let $M_j(w)=\sup_{F_j}G(\cdot,w)$. Suppose each $G|_{F_j}$
  has at most one maximizer $a_j$. Suppose also that whenever $M_i=M_j=\max_kM_k$ we have
  $a_i=a_j$: either the two maximizers coincide at a seam point, or there is no cross-stratum
  tie. Then (B3) holds. A probabilistic sufficient condition for "no cross ties" is an
  independent atomless tilt: conditionally on everything else, $M_i-M_j$ is a strictly
  monotone function of a real variable with an atomless law. This is
  `RateupArgmaxUnique.independent_tilt_unique` in spirit.
* **S4 (labels).** For $J'\subset\{1,\dots,J\}$, let $U$ and $F$ be the interior and closure
  of $\bigcup_{j\in J'}L_j$. Under the conclusion of Theorem B:

  $$
  P(a(W)\in U)\le\liminf_nP(\lambda(\hat h_n)\in J')\le\limsup_nP(\lambda(\hat h_n)\in J')\le P(a(W)\in F).
  $$

  The label is continuous at $h$ iff $h\in\operatorname{int}L_{\lambda(h)}$. If
  $P(a(W)\in D_\lambda)=0$, where $D_\lambda=\bigcup_j(L_j\setminus\operatorname{int}L_j)$, then
  $(\lambda(\hat h_n),\hat h_n,W_n)\to_d(\lambda(a(W)),a(W),W)$.

  When the limit argmax sits on a lower stratum with positive probability (cone faces, the
  GB2 sharp seam, the NIG side edges), the label law needs **exact selection**. That means
  a statistic $T_n$ with $P(\{\lambda(\hat h_n)\in J'\}\triangle\{T_n\in A\})\to0$,
  $(T_n,W_n)\to_d(T,W)$ and $P(T\in\partial A)=0$. Then
  $P(\lambda(\hat h_n)\in J')\to P(T\in A)$. In Chernoff/Self–Liang, $T_n$ is a KKT score;
  in general it is the hard part.

**The five per-family obligations.** Applying A and B to a concrete boundary point amounts
to proving:
1. consistency (C);
2. the modulus (M), or entropy (E), near $p_0$;
3. **Hellinger geometry** (Cov) plus (Coerc) on the glued chart;
4. **convergence** (B1)–(B2), including the seam condition of S2;
5. **uniqueness** (B3), including cross-stratum ties (S3), plus exact selection (S4) if the
   label law on lower strata is wanted.

---

## 3. Proofs

### 3.1 Lemma 1 (log-mixture inequalities)

Let $\bar p=\tfrac12(p+p_0)$ and $m_p=\log(\bar p/p_0)$ on $\{p_0>0\}$. Then:
* (a) $m_p\ge-\log2$ and $m_p\ge\tfrac12\log(p/p_0)$;
* (b) $P_0m_p\le-H^2(\bar p,p_0)\le0$;
* (c) $H(p,p_0)\le(2+\sqrt2)\,H(\bar p,p_0)$.

Hence $P_0m_p\le-c_0H^2(p,p_0)$ with $c_0=(2+\sqrt2)^{-2}$. Also
$\ell_n(\theta)\ge\ell_n(\theta_0)-t$ implies $n\mathbb P_nm_\theta\ge-t/2$, a.s.

*Proof.*

(a) $\bar p\ge p_0/2$ gives the first bound. Concavity of $\log$ gives
$\log\frac{a+b}2\ge\frac12(\log a+\log b)$, valid with $\log0=-\infty$.

(b) Use $\log x\le2(\sqrt x-1)$:

$$
P_0m_p\le2\left(\int_{p_0>0}\sqrt{\bar pp_0}\,d\mu-1\right)=2\left(\operatorname{Aff}(\bar p,p_0)-1\right)=-H^2(\bar p,p_0).
$$

(c) Pointwise, $|\sqrt p-\sqrt{p_0}|=|p-p_0|/(\sqrt p+\sqrt{p_0})$ and
$|\sqrt{\bar p}-\sqrt{p_0}|=|p-p_0|/(2(\sqrt{\bar p}+\sqrt{p_0}))$, so the ratio is
$2(\sqrt{\bar p}+\sqrt{p_0})/(\sqrt p+\sqrt{p_0})$. Where $p_0=0$ the ratio is $\sqrt2$.
Where $p_0>0$, put $t=p/p_0$. We need
$\sqrt{(t+1)/2}+1\le(1+1/\sqrt2)(\sqrt t+1)$. Since $\sqrt{t+1}\le\sqrt t+1$, the difference
RHS − LHS is at least $(1+1/\sqrt2)\sqrt t+1/\sqrt2-(\sqrt t+1)/\sqrt2=\sqrt t\ge0$. So the
ratio is at most $2+\sqrt2$; square and integrate.

The last claim follows by summing (a) over the sample. ∎

### 3.2 Proof of Theorem A

*(A1).* Fix $\varepsilon>0$. Choose $t$ with $P(T_n>t)<\varepsilon$ and
$P^*(H(p_{\hat\theta_n},p_0)>\delta_0)<\varepsilon$ for large $n$, using (N) and (C). For
$j\ge1$ let $S_{n,j}=\{\theta:2^{j-1}<\sqrt nH(p_\theta,p_0)\le2^j,\ H\le\delta_0\}$. On the
event that $T_n\le t$, $H(p_{\hat\theta_n},p_0)\le\delta_0$ and $\hat\theta_n\in S_{n,j}$,
Lemma 1 gives

$$
n\mathbb P_nm_{\hat\theta_n}\ge-t/2,\qquad nP_0m_{\hat\theta_n}\le-c_0\,4^{j-1}.
$$

Hence $\sqrt n\,\mathbb G_nm_{\hat\theta_n}=n(\mathbb P_n-P_0)m_{\hat\theta_n}\ge c_04^{j-1}-t/2$.
By Markov's inequality for outer expectations and (M) with
$\delta=\min(2^j/\sqrt n,\delta_0)$, for $j$ with $c_04^{j-1}>t$:

$$
P^*\left(\hat\theta_n\in S_{n,j},\ T_n\le t\right)\le\frac{\sqrt n\,C_M(2^j/\sqrt n+n^{-1/2})}{c_04^{j-1}-t/2}=\frac{C_M(2^j+1)}{c_04^{j-1}-t/2}.
$$

Summing over $j>K$ gives a bound that tends to $0$ as $K\to\infty$, uniformly in $n$. So
$\limsup_nP^*(\sqrt nH(p_{\hat\theta_n},p_0)>2^K)\le2\varepsilon+o_K(1)$.

*(A2).* Given $\varepsilon$, pick $M$ with $P^*(nH^2(p_{\hat\theta_n},p_0)>M)<\varepsilon$ for
large $n$. On the complement, (Cov) puts $\hat\theta_n\in\Phi_n(\mathbb L_n)$, and every
preimage satisfies $\Gamma_n(\hat h_n)=nH^2(p_{\hat\theta_n},p_0)\le M$, hence
$\hat h_n\in K_M$ by (Coerc). ∎

The only non-elementary input is the sufficient condition (E) ⇒ (M). It is cited, not
proved here.

*Comparison with van der Vaart–Wellner (memory).* This is Thm 3.2.5 with criterion
$\mathbb P_nm_\theta$, "distance" $d(\theta)=H(p_\theta,p_0)$ and
$\phi_n(\delta)=\delta+n^{-1/2}$. The proof of 3.2.5 and of 3.4.1 (which allows
$n$-dependent semimetrics $d_n$) only ever uses $d_n(\cdot,\theta_n)$ as a function of
$\theta$, so any gauge works. A direct "margin + modulus in a gauge" version (3.4.1 with
$d_n(\theta)^2=\rho(\Phi_n^{-1}\theta)/n$) is equally available. The Lean theorem
`RateupAnisotropicPeeling.gauge_rate_of_shell_tail` is of this type. Using $m_\theta$ instead
of $\log(p_\theta/p_0)$ removes all integrability and $-\infty$ issues.

### 3.3 Proof of Lemma A.3 and its limitation

For $\theta\in V$, a.s. (on $\{p_0(X_i)>0\ \forall i\}$),
$\ell_n(\theta)-\ell_n(\theta_0)\le\sum_i\log(\bar u_V/p_0)(X_i)$, and the right side does
not depend on $\theta$. By Markov and independence:

$$
P\left(\sum_i\log\frac{\bar u_V}{p_0}(X_i)\ge-t\right)\le e^{t/2}\left(E_0\sqrt{\bar u_V/p_0}(X_1)\right)^n=e^{t/2}\operatorname{Aff}(\bar u_V,p_0)^n\le e^{t/2+b-ck}.
$$

A union over the countably many cells gives the bound. ∎

*Remark 3.3 (when it is sharp).*

Edge direction, $U[0,\theta]$ with $\theta=1+h/n$: take a cell $[h,h+r]$ with $h=-k<0$. Then
$\bar u\le\mathbf 1\{x\le1+(h+r)/n\}/(1+h/n)$, and

$$
\operatorname{Aff}(\bar u,p_0)\approx1-(k/2-r)/n,
$$

so $\operatorname{Aff}^n\approx e^{-(k/2-r)}$ with $O(1)$ cells per shell. The lemma is sharp.

Gaussian direction: a cell of chart diameter $r$ has an envelope excess
$1-\operatorname{Aff}$ that is too large by order $r/\sqrt n$, because the supremum of a
linear term over the cell does not cancel. The needed drift is only $k/n$. Cells must then
have diameter $\lesssim k/\sqrt n$, $N_k$ grows like a power of $n$, and the lemma localizes
only to $g_n=O_P(\log n)$. That is the classical reason chaining (M) is needed in Gaussian
directions.

### 3.4 Proof of Lemma A.5

$E_0\sqrt{p_\theta/p_0}(X)=\int_{p_0>0}\sqrt{p_\theta p_0}=\operatorname{Aff}(p_\theta,p_0)$,
so $E\,e^{Z_n(h)/2}=(1-\tfrac12H_n^2)^n$ with $H_n=H(p_{\Phi_n(h)},p_0)$. The variables
$e^{Z_n(h)/2}$ converge in distribution, with $e^{-\infty}=0$ and the map continuous on
$[-\infty,\infty)$. They are bounded in $L^2$, since $E\,e^{Z_n(h)}=(\int_{p_0>0}p_\theta)^n\le1$,
hence uniformly integrable, so their means converge to $c:=E\,e^{Z(h)/2}$.

* If $c>0$: then $H_n\to0$, and $n\log(1-H_n^2/2)\sim-nH_n^2/2\to\log c$.
* If $c=0$: either $H_n^2>1$ (and $nH_n^2>n$), or
  $nH_n^2\ge-n\log(1-H_n^2/2)\to\infty$.

The consequence for (Coerc) is immediate. ∎

*Examples of Γ.*

| limit process | $\Gamma$ |
|---|---|
| Gaussian shift $Z(h)=h^\top\Delta-\tfrac12h^\top Ih$ | $h^\top Ih/4$ |
| uniform edge (Example iii) | $\lvert h\rvert$ |
| $Z(s)=s^k\Delta-\tfrac12s^{2k}I$ | $s^{2k}I/4$ |
| stable tempering $Z(h)=C\sqrt h-hS$ | $(\sqrt2\,c-C)\sqrt h$ |

For stable tempering, $S$ is positive ½-stable with $Ee^{-\lambda S}=e^{-c\sqrt\lambda}$. Any
true LR limit has $Ee^{Z}\le1$, which forces $c\ge C$, so the predicted process is
automatically coercive with $\Gamma\ge(\sqrt2-1)C\sqrt h$. This is a consistency check on the
prediction, not a proof.

### 3.5 Lemma P (Portmanteau with an eventually closed relation)

Let $\mathcal X$ and $\mathcal Y$ be separable metric spaces. Let $W_n\to_dW$ in $\mathcal X$,
let $V_n$ be tight random elements of $\mathcal Y$, and let $R_n\subset\mathcal X\times\mathcal Y$
be sets with $P((W_n,V_n)\notin R_n)\to0$. Let $\mathcal X_0$ be Borel with
$P(W\in\mathcal X_0)=1$ and $v:\mathcal X_0\to\mathcal Y$ Borel. Suppose:

> **(CP)** if $n_k$ is strictly increasing, $(x_k,y_k)\in R_{n_k}$, $x_k\to x\in\mathcal X_0$
> and $y_k\to y$, then $y=v(x)$.

Then $(W_n,V_n)\to_d(W,v(W))$.

*Proof.* Let $F\subset\mathcal X\times\mathcal Y$ be closed and $\varepsilon>0$. Take a compact
$K$ with $\limsup P(V_n\notin K)\le\varepsilon$. Put

$$
A_m=\overline{\pi_{\mathcal X}\Big(\bigcup_{n\ge m}R_n\cap F\cap(\mathcal X\times K)\Big)}.
$$

For $n\ge m$,

$$
\{(W_n,V_n)\in F\}\subset\{W_n\in A_m\}\cup\{(W_n,V_n)\notin R_n\}\cup\{V_n\notin K\}.
$$

By the Portmanteau theorem (closed $A_m$),
$\limsup_nP((W_n,V_n)\in F)\le P(W\in A_m)+\varepsilon$ for every $m$. Since $A_m\downarrow A_\infty$,
we may replace $P(W\in A_m)$ by $P(W\in A_\infty)$.

Now take $x\in A_\infty\cap\mathcal X_0$. For each $m$ there are $n_m\ge m$ and
$(x_m,y_m)\in R_{n_m}\cap F\cap(\mathcal X\times K)$ with $d(x_m,x)<1/m$. Pass to a
subsequence with $n_m$ strictly increasing and $y_m\to y\in K$. By (CP), $y=v(x)$, and
$(x,v(x))\in F$ because $F$ is closed. So $P(W\in A_\infty)\le P((W,v(W))\in F)$. Let
$\varepsilon\downarrow0$ and apply the closed-set Portmanteau criterion. ∎

### 3.6 Lemma D (deterministic core)

Assume (B2) and (B3). Let $w\in\mathcal W_0$, $n_k$ strictly increasing, $w_k\to w$ and
$\eta_k\to0$. Suppose $h_k$ is an $\eta_k$-maximizer of $G_{n_k}(\cdot,w_k)$, $h_k\to h$, and
$s_k:=\sup G_{n_k}(\cdot,w_k)\to s$ in $[-\infty,\infty]$. Then $h=a(w)$ and $s=M(w)$.

*Proof.*

* By the $\eta$-maximizer property and (B2)(i):
  $s=\lim s_k\le\limsup(G_{n_k}(h_k,w_k)+\eta_k)\le G(h,w)$.
* Let $h'_k\to a(w)$ be the recovery sequence of (B2)(ii). Since $s_k\ge G_{n_k}(h'_k,w_k)$:
  $s\ge\liminf G_{n_k}(h'_k,w_k)\ge G(a(w),w)=\sup G(\cdot,w)\ge G(h,w)$.

So $G(h,w)=\sup G(\cdot,w)=s<\infty$, $h$ is a maximizer, and $h=a(w)$ by (B3). ∎

Without (B3), using $\liminf\sup G_{n_k}\ge\sup G$, the same argument shows that $h$ is *some*
maximizer.

### 3.7 Proofs of Theorem B, B-set, Corollary C

*Theorem B.* Apply Lemma P with:
* $\mathcal X=\mathcal W$ and $\mathcal Y=\mathbb L\times[-\infty,\infty]$, where
  $[-\infty,\infty]$ is compact, so the $S_n$-coordinate is automatically tight;
* $V_n=(\hat h_n,S_n)$;
* $R_n=\{(w,(h,s)):s=\sup G_n(\cdot,w),\ h\text{ an }\eta_n\text{-maximizer of }G_n(\cdot,w)\}$;
* $v=(a,M)$.

(CP) is Lemma D. (If $P_*$ in (B4) must be handled, replace the event by a measurable subset
of inner probability tending to $1$.)

*Theorem B-set.* Repeat the proof with $F=\{(w,h):h\in C\}$. The limit points obtained lie
in $\operatorname{argmax}G(\cdot,w)\cap C$, which gives the outer bound.

*Corollary C.* $S_n\le\sup_{\bar\Theta}\ell_n-\ell_n(\theta_0)\le\ell_n(\hat\theta_n)+\eta_n-\ell_n(\theta_0)=Z_n(\hat h_n)+\eta_n\le S_n+\eta_n$. ∎

### 3.8 Proof of Proposition S

* S1: finite unions of compacts are compact.
* S2: given a sequence $h_k\to h$, split the indices by label. Each infinite class is again a
  subsequence with strictly increasing $n_{k}$, and the limsup over the whole sequence is the
  maximum over the finitely many classes. This is why (B2) is stated along arbitrary
  subsequences.
* S3: immediate.
* S4: the outer inequalities are the Portmanteau theorem applied to the open set $U$ and the
  closed set $F$; the continuity statement is the continuous mapping theorem. ∎

---

## 4. Is this a trivial adjustment of van der Vaart–Wellner or Ibragimov–Has'minskii?

| piece | known source | status here |
|---|---|---|
| argmax CMT, unique limit max, tight estimator | vdV–W Thm 3.2.2 (memory); Kim–Pollard 1990 (memory) | needs $\ell^\infty(K)$ convergence, impossible with $-\infty$ jumps whose location moves |
| argmax with lsc/usc processes, epi/hypo-convergence in distribution | Knight 1999 manuscript (read 2027-01-02: Theorem 1 is the argmax theorem, Theorems 2 and 3 say when marginal limits give the epi-limit); Salinetti–Wets 1986 (memory, cited secondarily); Molchanov 2005 (memory); Geyer 1994 (checked: tangent-cone projection limits, Chernoff regularity) | Theorem B / Corollary B′ are this theorem; the driving-element form is extended CMT (vdV–W 1.11.1, memory) |
| non-unique argmax | Ferger 2004 Statist. Neerl. (checked); Seijo–Sen 2011 EJS (checked) | B-set is the trivial half of this |
| jump processes: weaker topologies | Bücher–Segers–Volgushev 2014 AoS "hypi" (checked) | relevant if one wants a process topology on $\mathcal W$ |
| Hellinger rate $\sqrt n$ for MLE | Wong–Shen 1995 (memory); vdV–W 3.4.4 (memory); Birgé–Massart (memory) | Theorem A1 |
| normalized LR with Hellinger affinity decay and Hölder continuity of $Z^{1/2}$ | Ibragimov–Has'minskii 1981 Ch. I §5 and §10 (memory; abstract-level framework checked, exact statements not) | IH condition $EZ_n^{1/2}(u)\le e^{-g_n(\lvert u\rvert)}$ is (Coerc) in a single linear chart, since $EZ_n^{1/2}=(1-H^2/2)^n\le e^{-\Gamma_n/2}$ |
| cones / faces selected at random | Chernoff 1954; Self–Liang 1987 (memory); Drton 2009 (checked: semialgebraic sets satisfy Chernoff regularity, tangent cone governs, singularities give non-χ̄² limits); Dacunha-Castelle–Gassiat 1997/1999 locally conic models (checked, abstract); Andrews 1999 (memory) | special case of Example (ii) |
| Gaussian + Poisson parts, product limit | Chernozhukov–Hong 2004 (memory; existence checked via citations); Hirano–Porter 2003 (checked: shifted-exponential limit experiment, MLE inefficient) | product case of B; no seams |
| several charts of different rates glued by a resolution map | Watanabe 2009 (memory; checked only that resolution gives normal-crossing local coordinates) | Gaussian, analytic-KL instance of the gluing; see §6 |
| polynomial reparametrization, $n^{1/4}$, $n^{1/6}$ | Rotnitzky–Cox–Bottai–Robins 2000 Bernoulli (checked: rank $p-1$ information, reparametrization; rates not seen) | Example (v) |
| fractional edge | Smith 1985 Biometrika (checked bibliographically; rates from memory) | covered by B if the driving topology handles compensated sums (§5) |

**Your guess, item by item.**

* (a) *A local Hellinger/KL geometry inequality, uniform across strata and through seams,
  translating a Hellinger rate into stratum-wise rates.* **Verified as the location of the
  content, refuted as a theorem.** The translation (A2) is three lines once (Cov) and
  (Coerc) are assumed. IH already use exactly this inequality, as their affinity condition,
  in one linear chart. What is genuinely family-specific and hard is *proving* (Cov) and
  (Coerc): describing all of $\{\theta:H^2(p_\theta,p_0)\le M/n\}$, including every branch of
  the closure. Missing a branch is a failure of (Cov). That is exactly the GB2 finding that
  "the zero-width boundary cannot consist only of the single one-sided sharp trace"
  (`LeftGB2PowerCompetingFace`). No general theorem produces (Cov)/(Coerc) without structural
  input; §6 discusses whether tameness supplies some.
* (b) *Gluing local spaces of different rates into one compactified limit space.*
  **Needed, but routine as topology.** The glued space is just a separable metric space. The
  content is the seam condition of S2: a diagonal limit in $n$ and distance to the seam, and
  it must be proved per family. It is not implied by fixed-$h$ convergence on each stratum.
  One substantive benefit of gluing: an unattained supremum on one stratum (for example a
  soft-branch supremum approached as $\beta\to\infty$) becomes an attained maximum at a seam
  point, so uniqueness (B3) is meaningful.
* (c) *Argmax continuous mapping for extended-real processes on the glued space.*
  **Refuted as new.** It is the hypo/epi-convergence argmax theorem; Theorem B is a
  repackaging convenient for Lean.

**What IH does not cover, and why it matters little.** IH use a single (possibly matrix)
normalization $\varphi_n$ on a Euclidean index set, plus a mean-square Hölder condition on
$Z_n^{1/2}$ in that chart, uniform in $n$; the exponent conditions relative to dimension are
from memory. For non-product glued charts, the Hölder condition across a seam at infinity is
awkward or false in natural coordinates. Theorem A sidesteps this by putting all stochastic
work into the chart-free condition (M). The price is the entropy condition (E), which is a
dimension count.

---

## 5. Checks on examples

For each example: $\mathbb L$, strata, driving element, then which obligations are easy and
which are the real work.

### (i) Regular interior point

* *Setup.* $\mathbb L=\mathbb R^k$, one stratum, $\Phi_n(h)=\theta_0+h/\sqrt n$.
  $W_n=Z_n|_{\text{compacts}}\in C(\mathbb R^k)$ with the local-uniform topology (Polish),
  $G(h,w)=w(h)$.
* *Limit.* LAN with $Z(h)=h^\top\Delta-\frac12h^\top Ih$; under DQM plus standard
  equicontinuity, $W_n\to_dW$ in $C(\mathbb R^k)$. (B2) holds because the convergence is
  local uniform. (B3): $a=I^{-1}\Delta$.
* *Localization.* $\Gamma(h)=h^\top Ih/4$; (Coerc) is the classical
  $H^2(p_\theta,p_0)\ge c\min(|\theta-\theta_0|^2,1)$ (identifiability plus DQM plus
  compactness). (E) holds under a Lipschitz-in-parameter envelope.
* *Assessment.* Everything is classical; the theorem reduces to vdV–W Thm 5.23 and 3.2.2
  (memory).

### (ii) Self–Liang / Chernoff cone

* *Setup.* $\Theta\subset\mathbb R^k$ closed, with the model DQM in an ambient neighbourhood.
  $\mathbb L=\mathbb R^k$, $\mathbb L_n=\sqrt n(\Theta-\theta_0)$,
  $G_n(h,w)=w(h)$ for $h\in\mathbb L_n$ and $-\infty$ otherwise, where $w$ is the
  ambient-model process.
* *(B2).* (i) holds because outer limits of $\mathbb L_n$ lie in the contingent cone $T$, and
  the process converges locally uniformly. (ii) needs $a(w)$ to be an inner-limit point of
  $\mathbb L_n$: that is Chernoff regularity of $\Theta$ at $\theta_0$, which is Geyer's
  condition and holds for semialgebraic $\Theta$ (Drton). So "$Z_n$ hypo-converges to the
  cone-restricted Gaussian process" is local uniform convergence plus PK convergence of the
  domains.
* *(B3).* The $I$-projection of $I^{-1}\Delta$ onto $T$ is unique for convex $T$. For a
  non-convex closed cone it is a.s. unique, because $\Delta$ has a density and the metric
  projection onto a closed set is unique Lebesgue-a.e.; differentiability a.e. of the squared
  distance gives this (memory, standard).
* *(A).* As in (i). LR: Corollary C gives Chernoff's limit.
* *Labels (faces).* With polyhedral $T$, faces carry positive probability, so S4 gives only
  the sandwich. Exact face laws need a KKT statistic. That is easy when $\Theta$ is locally
  polyhedral and the log-likelihood is locally concave with probability tending to $1$, and
  otherwise is an additional argument.
* *Assessment.* Easy, except exact face probabilities in non-convex cases.

### (iii) Uniform-type hard edge

* *Setup.* $U[0,\theta]$ with $\theta_0=1$: $\mathbb L=\mathbb R$, $\Phi_n(h)=1+h/n$,
  $W_n=\zeta_{1,n}=n(1-X_{(n)})\to_d\mathrm{Exp}(1)$, and

  $$
  G_n(h,\zeta)=\begin{cases}-n\log(1+h/n),&h\ge-\zeta,\\-\infty,&h<-\zeta,\end{cases}\qquad
  G(h,\zeta)=\begin{cases}-h,&h\ge-\zeta,\\-\infty,&h<-\zeta.\end{cases}
  $$

* *(B2).* (i): if $h_k\to h<-\zeta$ then eventually $h_k<-\zeta_k$; if $h_k\ge-\zeta_k$
  infinitely often then $h\ge-\zeta$ and $G_{n_k}\to-h$. (ii): $h_k=-\zeta_k$ gives
  $G_{n_k}\to\zeta$.
* *(B3).* $a=-\zeta$, deterministically unique.
* *(A).* $H^2(U[0,a],U[0,b])=2(1-\sqrt{a/b})$, so $\Gamma_n(h)\to|h|$, globally coercive.
  Lemma A.3 alone suffices, so there is no need for (M). This agrees with Lemma A.5:
  $E\,e^{Z(h)/2}=e^{-|h|/2}$ on both sides.
* *Assessment.* Trivial. Note that $\ell^\infty$ convergence fails (the jump location moves),
  but hypo-convergence and the driving-element form are immediate. With a bulk parameter
  ($\sqrt n$) added, $W_n=(\text{score},\zeta$'s$)$ converges to an independent pair. Lean
  already has the needed edge/bulk factorization (`HalfFaceMixed.mixed_laplace` and
  relatives), giving the Chernozhukov–Hong product structure.

### (iv) GB2 sharp/soft two-branch power face

* *Glued chart.* Use the Lean compact chart $(\ell,D,T)$ with $\ell=nA/b$, $D=\ell/q$,
  $T=\ell(z+\log(1+q))$, $L,D\in[0,\infty)$, $T\in\mathbb R$, plus the $\sqrt n$ bulk rate
  coordinate. The faces are:
  * $\{L>0,D>0\}$: middle branch;
  * $\{D=0,L>0\}$: generalized-gamma experiment;
  * $\{L=0,D>0\}$: double-Pareto (soft) experiment $T-D-S(T)/D$;
  * $\{L=D=0\}$: sharp corner, gain $T$ for $T\le0$.

  These are the strata $L_j$. The faces at $L=0$ or $D=0$ are seams that the chart reaches
  continuously. In the heuristic $(u,\beta)$ form, $\beta=\infty$ is the seam (§1.2).
* *Driving element.* $W$ is the exponential-race gap sequence, with $W_n=W$ by the exact race
  coupling, plus the bulk score.
* *What Lean already proves, mapped onto B.*
  * `LeftGB2CompactExperiment.finite_coordinates` is stratum convergence plus continuity of
    the glued limit gain along moving sequences inside the chart.
  * The upper bound of `LeftGB2SharpCorner` for every moving sequence, including divergent
    $q$, is the **seam condition** (B2)(i) at the sharp corner.
  * `LeftGB2SharpRecovery.recover` is (B2)(ii).
  * `LeftGB2CompactSelection.convergent_selection` is exactly Lemma D (deterministic core)
    for a fixed data sequence, without uniqueness, i.e. the B-set version.
  * `LeftGB2CompetingProbability.sharp_fitted_competition` shows the soft stratum wins with
    probability bounded away from $0$. So the label is a genuine random selection, and a
    sharp-only chart violates (Cov).
* *What is missing.*
  1. **(B4) tightness of $(\ell,D,T)$ and bulk.** This is the "uniform global collar bound"
     named in the report as the precise obstruction. By Theorem A it reduces to population
     Hellinger geometry: prove $nH^2(\mathrm{GB2}(\theta),p_0)\ge c\,\rho(\ell,D,T,\text{bulk})-C$
     for a proper gauge $\rho$ on the glued chart. Prove also that every GB2 or limit-model
     density within $H^2\le M/n$ of the power truth has chart coordinates, which is (Cov).
     Add (C) and (E) near $p_0$. No uniform control over *all near-global competitors* is
     needed, only competitiveness with the truth. This is my main concrete recommendation.
  2. **(B3) uniqueness**, including cross-stratum ties, needs an argument (S3).
  3. **Finiteness.** Lemma D shows $M(w)<\infty$ automatically wherever a limit point
     exists. As a check on the formulas: on the double-Pareto face, maximizing
     $T-D-S(T)/D$ over $D$ gives $T-2\sqrt{S(T)}$. With unit-intensity gaps,
     $S(T)\sim T^2/2$, so the face gain tends to $-\infty$ as $T\to\infty$. This is
     consistent.
  4. **Lemma A.5 check on the heuristic** $Z_{\rm sharp}(u)=Au\,\mathbf 1\{u\le\zeta_1\}$ (else
     $-\infty$), with points of intensity $\lambda$: $Ee^{Z}\le1$ forces $A\le\lambda$, and
     then $\Gamma(u)=A|u|$ for $u<0$ and $\Gamma(u)=(2\lambda-A)u\ge\lambda u$ for $u>0$, so
     it is coercive. On the soft branch $\Gamma\ge A/\beta\to\infty$ as $\beta\to0$. These
     are necessary conditions only.
  5. **Exact label laws** (soft vs. sharp) need S4 exact selection, since the sharp corner is
     a seam of the soft face and presumably carries positive limit probability.
* *Assessment.* Convergence is largely done; **localization and uniqueness are the real
  work**, and Theorem A turns localization into a deterministic Hellinger estimate.

### (v) Mixed-rate cusps

*Bhattacharjee (normal–uniform convolution), σ held, μ and a free, truth a = 0.*
* *Chart.* The density depends on $a$ through $a^2$ (it is even in $a$, and $a\ge0$ anyway).
  The chart is $(u,t)=(\sqrt n(\mu-\mu_0),\sqrt n\,a^2)$ on $\mathbb L=\mathbb R\times[0,\infty)$.
  The $a^2$ coefficient in $p_a=\varphi+\frac{a^2}6\varphi''+O(a^4)$ is non-degenerate when
  σ is held, so the model is DQM in $(\mu,t)$ one-sidedly at $t=0$.
* *Limit.* A Gaussian quadratic on a half-plane: Example (ii) after reparametrization.
  Physical rates are $\sqrt n$ for $\mu$ and $n^{1/4}$ for $a$. The coverage CSV records this
  row as lean (TASK-684).
* *Work.* The only real work is (Coerc): $H^2\ge c\min((\mu-\mu_0)^2+a^4,1)$ with a uniform
  remainder.
* *Contrast with σ free.* There the $a^2$ term is absorbed by σ: with $\delta=a^2/3$ the
  residual is $-\frac{a^4}{180}\varphi''''$, so $t=a^4$ is the natural coordinate (the
  "$a^4$ seam"). The chart changes but the theorem is the same.

*NIG apex (normal truth, all free; prediction only, status none).* From
`2026-11-30-gh-family.md` (a former roadmap note, in git history):
* *Chart.* Triangle coordinates $\chi$ at $\sqrt n$, $\xi$ at $n^{1/4}$. Use
  $(h_\chi,h_t)=(\sqrt n\chi,\sqrt n\xi^2)$ plus the normal location and scale, on
  $\mathbb R^3\times[0,\infty)$.
* *Domains.* The triangle constraint $|\chi|\le\xi$ becomes $|h_\chi|\le n^{1/4}\sqrt{h_t}$.
  So $\mathbb L_n$ PK-converges to the half-space, and (B2)(ii) holds on the limit domain
  even though the finite constraint never disappears.
* *Strata.* There are two finite-$n$ strata: interior NIG, and the side edges
  $|\chi|=\xi$ (shifted inverse Gaussian limit models). In the limit both collapse onto the
  half-space, with the side edges collapsing **onto the seam** $\{h_t=0\}$.
* *Labels.* On $\{t^*=0,\ \chi^*\ne0\}$, which has limit probability $\tfrac12$, the
  finite-$n$ estimator must satisfy $h_t\ge h_\chi^2/\sqrt n>0$ with the constraint active.
  It therefore sits on a side edge, matching "about half of normal samples escape to a side
  edge". The coordinate limit is given by Theorem B. The label law (side edge with
  probability $\tfrac12$) is invisible to the limit coordinate and needs S4 exact selection,
  with $T_n$ the projected $t$-score.
* *Work.* Easy parts: limit identification and uniqueness. Real work: (Coerc) for the
  triangle chart near the corners, (Cov) including the Cauchy top edge (excluded by (C), its
  $H^2$ bounded away from $0$), and exact selection.

### Brief notes on other component processes

* **Smith fractional edge, $1<\alpha<2$.** $Z$ is a compensated Poisson sum. (B2) fails if
  the driving point configuration carries only the vague or product topology, because the
  compensated tail is not continuous there. Use a driving space with a tail-summability
  metric (as `goodTail` does), or the window-approximation route
  (`RateupWindowArgmax.limit_of_windows` / `RateupMarkedArgmax.window_transfer`) with
  truncation level $R\to\infty$. Γ check: $H^2\asymp|\Delta|^\alpha$, so the rate is
  $n^{1/\alpha}$. For $\alpha<1$ the likelihood is unbounded, no $\eta$-maximizer exists,
  (B4) fails, and the theorem correctly says nothing.
* **Half faces, crossing cost $((d-u)_+/a)^v$.**
  * $v>1$: the estimator selects the seam $w=0$ with probability tending to $1$. Lean already
    has this as an exact-selection result (`HalfHeldDriftSign.drift_sign`).
  * $v<1$: Theorem B applies once uniqueness is in place (`HalfHeldPositiveUnique`).
  * $v=1$: the first-order limit has a continuum of maximizers (`laplace_nonunique`), so (B3)
    fails. Theorem B-set gives only that limit points of $\hat h_n$ lie in the argmax set.
    Pinning the law needs a **second-order (lexicographic) argmax**. That is not covered here
    and is genuinely open (§8).
* **Parity/sign problems** (Rotnitzky-type $Z(s)=s^2\Delta-\frac12s^4I$ with $s$ and $-s$
  distinct models). Theorem B applies on the quotient $t=s^2$. The sign is decided by a
  term that vanishes in the limit, so it is another lexicographic problem. Where $s$ and $-s$
  are the same model (folded normal, Bhattacharjee), the quotient is the right chart and
  nothing is lost.
* **Rare-tail Poisson counts (Huber).** These are driving elements counting points in moving
  windows. Theorem B is unchanged; (B2) needs the window motion to be continuous in the chart.

---

## 6. Tameness: what it does and does not give

Context: `dev/roadmap/2026-12-05-tameness-as-organizing-concept.md`. Assessment:

1. **Finiteness of strata.** Suppose $\theta\mapsto H^2(p_\theta,p_0)$ and the closure are
   definable in one o-minimal structure, on a compactified chart. Then cell decomposition
   gives finitely many cells on which $H^2$ is analytic and has constant "type", so a finite
   stratification exists. This is real but cheap.
2. **Łojasiewicz.** On a compact definable neighbourhood with zero set $\{\theta_0\}$,
   $H^2(p_\theta,p_0)\ge c\,|\theta-\theta_0|^\kappa$. With (A1) this gives
   $|\hat\theta_n-\theta_0|=O_P(n^{-1/\kappa})$: a **single worst-case polynomial rate**. It
   is useful to shrink the problem to a polynomial neighbourhood (it bridges (C) and the
   local chart), but it does **not** give the anisotropic or stratum-wise rates, and so does
   not give (Coerc) at the right scale.
3. **Preparation/resolution gives the charts.** The right tool is a normal form, not an
   inequality: Hironaka resolution (Watanabe's route for analytic KL, memory) or o-minimal
   preparation theorems. On each cell $H^2$ becomes a monomial times a unit (possibly with
   logarithms), and monomial normal forms *are* charts satisfying (Cov) and (Coerc), with
   the rates read off the exponents. Watanabe's singular learning theory is, in effect, the
   Gaussian, analytic-$K$, no-support-change instance of the gluing here: charts from a
   resolution map, glued along exceptional divisors, with a Gaussian process on the resolved
   space. To my knowledge (memory) it does not cover support-changing models, non-Gaussian
   limits or seams at infinity.
4. **The obstacle.** $H^2(p_\theta,p_0)$ is a parametric integral, and o-minimal structures
   are not closed under integration. For globally subanalytic integrands, parametric
   integrals are "constructible" (sums of products of subanalytic functions and logs:
   Lion–Rolin, Comte–Lion–Rolin, Cluckers–Miller; memory). These still admit log-monomial
   preparation. Smith's $\alpha=2$ rate, with $H^2\asymp\Delta^2\log(1/\Delta)$, is such a
   log-monomial. For $\Gamma$-function and Bessel families no integration theory is known to
   me.
5. **Whitney regularity and seams.** Whitney or Verdier conditions control tangent spaces of
   strata. They plausibly give the *deterministic* half of the seam condition (continuity of
   the population drift through a seam) but not the stochastic half (S2).

**Recommendation.** Do not make tameness a hypothesis of A or B. Its honest role is as an
existence engine for the charts in (Cov)/(Coerc), and as the reason the list of strata is
finite. The stochastic obligations (M), (B2) and (B3) are untouched by it.

---

## 7. Notes for Lean

**Formalize first: Theorem B in the driving-element form** (Lemma P plus Lemma D). It needs
no Fell topology, no USC space, no compactness of $\mathbb L$, and only the closed-set
Portmanteau that `RateupArgmax.compact_argmax_limit` already uses. Sketch of the statement:

```lean
theorem driving_argmax_limit
    {𝓦 𝕃 : Type*} [MetricSpace 𝓦] [SeparableSpace 𝓦] [MeasurableSpace 𝓦] [BorelSpace 𝓦]
    [MetricSpace 𝕃] [SeparableSpace 𝕃] [MeasurableSpace 𝕃] [BorelSpace 𝕃]
    (G : ℕ → 𝕃 → 𝓦 → EReal) (G∞ : 𝕃 → 𝓦 → EReal)
    (W : ℕ → Ω → 𝓦) (Wl : Ω' → 𝓦)
    (hW : TendstoInDistribution W atTop Wl (fun _ ↦ P) Q)
    (W0 : Set 𝓦) (hW0 : ∀ᵐ ω ∂Q, Wl ω ∈ W0)
    (a : 𝓦 → 𝕃) (ha : Measurable a)
    (hlimsup : ∀ w ∈ W0, ∀ φ : ℕ → ℕ, StrictMono φ → ∀ wk hk h,
      Tendsto wk atTop (𝓝 w) → Tendsto hk atTop (𝓝 h) →
      limsup (fun k ↦ G (φ k) (hk k) (wk k)) atTop ≤ G∞ h w)
    (hrec : ∀ w ∈ W0, ∀ φ : ℕ → ℕ, StrictMono φ → ∀ wk, Tendsto wk atTop (𝓝 w) →
      ∃ hk, Tendsto hk atTop (𝓝 (a w)) ∧
        G∞ (a w) w ≤ liminf (fun k ↦ G (φ k) (hk k) (wk k)) atTop)
    (huniq : ∀ w ∈ W0, ∀ h, (∀ h', G∞ h' w ≤ G∞ h w) → h = a w)
    (hhat : ℕ → Ω → 𝕃) (hm : ∀ n, AEMeasurable (hhat n) P)
    (htight : ∀ ε > 0, ∃ K, IsCompact K ∧ ∀ᶠ n in atTop, P {ω | hhat n ω ∉ K} ≤ ε)
    (η : ℕ → ℝ) (hη : Tendsto η atTop (𝓝 0))
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (⊥ < G n (hhat n ω) (W n ω) ∧
      ∀ h, G n h (W n ω) ≤ G n (hhat n ω) (W n ω) + η n)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ (W n ω, hhat n ω)) atTop
      (fun w ↦ (w, a w)) (fun _ ↦ P) (Q.map Wl)
```

(Types and the exact form of the limit measure are to be adjusted to the library's
`TendstoInDistribution`.) Adding $S_n$ in `EReal` gives Corollary C.

**What existing Rateup theorems already cover, as instances.**

| existing theorem | instance of B with |
|---|---|
| `RateupArgmax.compact_argmax_limit` | $\mathcal W=C(T,\mathbb R)$, $T$ compact (tightness free), $G(h,f)=f(h)$ |
| `RateupApproxArgmax.*` | the $\eta_n$ in (B4) |
| `RateupMarkedArgmax.*` | marks appended to $W_n$ |
| `RateupMeshTransfer.mesh_limit` | $\mathbb L_n=D_n$ with $G_n=-\infty$ off $D_n$; `hrecover` is (B2)(ii) |
| `Argmax.window_argmax`, `RateupGlobalWindows` | substitutes for a global driving space: window-wise limits plus `limit_of_windows` |

With $\mathcal W=C(\mathbb R^k)$ under local uniform convergence, B replaces them directly
whenever the global process converges. Keep the window route for compensated sums.
`LeftGB2CompactSelection.convergent_selection` is Lemma D for a fixed race sequence without
(B3).

**Formalize second: Theorem A, split into three statements.**
1. Lemma 1 (pure real analysis).
2. Peeling from (M) taken as a hypothesis. This is close to `gauge_rate_of_shell_tail`, but
   with $m_\theta$ and Hellinger shells.
3. The deterministic (Cov)+(Coerc) ⇒ tightness step.

Also formalize Lemma A.3 (envelope peeling: Markov plus an iid product). It is cheap, sharp in
edge directions, and enough for the uniform-type and many half-face edge coordinates. Lemma
A.5 (Γ from the limit) needs uniform integrability from an $L^2$ bound, which is moderate
work and a good sanity tool.

**Do not formalize** the bracketing maximal inequality (E) ⇒ (M) unless several families
need it. In $\sqrt n$ directions, family-specific score or concavity arguments (already used
for SSTD and SGED) usually give (M) or tightness more cheaply.

**Per-family obligations, reworded for the stalled rows.** For each open boundary row, write
down $\mathbb L$ with its seams. Then prove:
* (Cov)/(Coerc) as a population inequality on $nH^2$;
* the seam limsup (S2);
* uniqueness, with S3 for cross ties;
* label exact selection if a label law is claimed.

Stochastic localization arguments against "all near-global competitors" should not be needed.

---

## 8. Open gaps and limits of this note

1. **(E) ⇒ (M)** is cited from memory (vdV–W §3.4), not proved here. Everything else in §3 is
   complete.
2. **First-order ties** (half-Laplace $v=1$, parity/sign). B-set gives only support in the
   argmax set. A lexicographic theorem would expand
   $Z_n=Z_n^{(1)}+r_nZ_n^{(2)}+o_P(r_n)$ with $r_n\to0$, where the first-order part has an
   exact symmetry or flat set. It needs an exact identity for $Z_n^{(1)}$ on the tie set (as
   in the parity case: $Z_n(s)-Z_n(-s)=r_n(D_n+o_P(1))$). Without such exactness, first-order
   fluctuations of size $o_P(1)$ but not $o_P(r_n)$ can decide the tie, and no general
   statement is available. Not attempted.
3. **Exact label laws on lower strata** (S4) have no general mechanism beyond "find a
   converging certificate $T_n$".
4. **Seam condition (S2)** is a hypothesis. No general device yields it; Whitney-type
   regularity might give its deterministic half (§6).
5. **(Cov)** requires knowing all branches of the closure near $p_0$. The theory can detect a
   missing branch (Lemma A.5: a coercive Γ and a correct limit process are necessary) but
   cannot find it.
6. Moments of the rescaled estimator, Bayes estimators and contiguity / limits of experiments
   in Le Cam's sense are not addressed. IH do address moments and Bayes estimators in their
   single-chart setting.
7. Joint limits with the **sample-size-dependent bulk** of the GB2 race (the bulk rate
   varying at $\sqrt n$ while the chart is formulated at fixed $A$) are covered formally by
   putting the bulk coordinate into $\mathbb L$ and the bulk score into $W_n$. The
   corresponding (B2) at moving $A$ is not proved.

---

## References

Checked on 2026-12-06 (bibliographic data and abstract-level content only):
- Bücher, A., Segers, J., Volgushev, S. (2014). When uniform weak convergence fails: empirical processes for dependence functions and residuals via epi- and hypographs. *Ann. Statist.* 42(4), 1598–1634.
- Dacunha-Castelle, D., Gassiat, E. (1997). Testing in locally conic models, and application to mixture models. *ESAIM P&S* 1, 285–317. (1999) Testing the order of a model using locally conic parametrization. *Ann. Statist.* 27(4).
- Drton, M. (2009). Likelihood ratio tests and singularities. *Ann. Statist.* 37(2), 979–1012.
- Ferger, D. (2004). A continuous mapping theorem for the argmax-functional in the non-unique case. *Statist. Neerlandica* 58, 83–96.
- Geyer, C. J. (1994). On the asymptotics of constrained M-estimation. *Ann. Statist.* 22(4), 1993–2010.
- Hirano, K., Porter, J. (2003). Asymptotic efficiency in parametric structural models with parameter-dependent support. *Econometrica* 71(5), 1307–1338.
- Rotnitzky, A., Cox, D. R., Bottai, M., Robins, J. (2000). Likelihood-based inference with singular information matrix. *Bernoulli* 6(2), 243–284.
- Seijo, E., Sen, B. (2011). A continuous mapping theorem for the smallest argmax functional. *Electron. J. Statist.* 5.
- Smith, R. L. (1985). Maximum likelihood estimation in a class of nonregular cases. *Biometrika* 72, 67–90.

Read on 2027-01-02:
- Knight, K. (1999). *Epi-convergence in distribution and stochastic equi-semicontinuity*. [Manuscript](https://utstat.utoronto.ca/keith/EPFL/equi.ps).

From memory (not re-verified):
- Chernoff (1954) *Ann. Math. Statist.* 25, 573–578 (also cited in Drton 2009).
- Chernozhukov & Hong (2004) *Econometrica* 72.
- Ibragimov & Has'minskii (1981) *Statistical Estimation: Asymptotic Theory*, Ch. I §§5, 10 and Ch. V–VI.
- Kim & Pollard (1990).
- Salinetti & Wets (1986).
- Molchanov (2005) *Theory of Random Sets*; Beer (1993); Rockafellar & Wets (1998) Thm 7.33.
- Self & Liang (1987) *JASA* 82.
- van der Vaart & Wellner (1996) Thms 1.11.1, 3.2.2, 3.2.5, 3.4.1, 3.4.4 and Lemma 3.4.3; van der Vaart (1998).
- Watanabe (2009) *Algebraic Geometry and Statistical Learning Theory*.
- Wong & Shen (1995) *Ann. Statist.* 23.
- Andrews (1999) *Econometrica* 67.
- Lion & Rolin (1997); Comte, Lion & Rolin (2000); Cluckers & Miller (2011).
