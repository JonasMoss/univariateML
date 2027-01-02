# When is the cutoff finite?

Part of [Uniform Wilks sets](README.md). [Checks](check_finiteness.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** The finiteness theorem, its two corollaries and the two converse propositions have written proofs. The information bounds the corollaries use are argued from linear independence and checked numerically. Infinite cutoffs in three kinds of package family are proved. The list of plausible families is a guess.

**Answer.** Call a model *locally finite-dimensional* if a Hellinger ball of radius $s$ around any member is covered by $A(s/u)^d$ upper brackets of Hellinger size $u$, with the same $A,d$ everywhere. Then, if far fits are also under control, every parameter has a finite cutoff, with tail $C_\lambda e^{-\lambda c/2}$ for every $\lambda<1$.

The cutoff is infinite in two ways that we found with a bounded likelihood:

- **Too many directions.** Infinitely many nearly orthogonal alternatives leave one truth. Normal mixtures with unbounded means do this. So does `sinexp`, more brutally.
- **Too few informative observations.** All but one or two observations can be explained at no cost, and the rest of the model then fits those one or two perfectly. **The zero-modified and zero-inflated negative binomial do this.** No cutoff has coverage above $1-e^{-1}=63$ percent for the size, the success probability or the mean of the parent.

This settles guess 5 of the [plan](../../roadmap/2027-01-01-uniform-inference.md): there are package families with a bounded likelihood and $c^*=\infty$. Losing a parameter is not enough by itself.

## The theorem

Let $M$ be a set of densities on any space, and $h(f,g)^2=\int(\sqrt f-\sqrt g)^2$. For $p_0\in M$ let $B(p_0,s)=\{p\in M:h(p,p_0)\le s\}$. Members may have mass below one, as limits can. Let $N_+(u,B)$ be the smallest number of sets covering $B$ such that each set $S$ has a function $U$ with $U\ge p$ and $h(U,p)\le u$ for all $p\in S$. Only upper brackets appear, and $U$ need not be a density.

- **(N), near.** $N_+(u,B(p_0,s))\le A(s/u)^d$ for all $p_0\in M$ and $0<u\le s\le 2s_1$.
- **(F$_\lambda$), far.** For every $p_0\in M$ the set $\{p\in M:h(p,p_0)>s_1\}$ is covered by brackets $p\le U_i$ with $\sum_i\bigl(\int U_i^\lambda p_0^{1-\lambda}\bigr)^{n_1}\le A$ and every integral at most $1$.

**Theorem 13 (finiteness).** Let $0<\lambda<1$, and let (N) and (F$_\lambda$) hold. Then there is $C$, depending only on $A,d,s_1,\lambda$, with
$$\sup_{n\ge \max(n_1,s_1^{-2})}\ \sup_{p_0\in M}P_0(D>c)\le Ce^{-\lambda c/2}\quad\text{for all }c,\qquad D=2\sup_{p\in M}\sum_i\log\frac{p(X_i)}{p_0(X_i)}.$$
For every function $\varphi$ of $p$, $D_\varphi\le D$. So every parameter has a finite uniform cutoff, also at finite $n$.

**What is known and what is added.** That (N) gives $P(D>c)\le Ce^{-c/C}$ near the truth is known. Gassiat and van Handel ([2013](https://arxiv.org/abs/1002.1280), Theorem A.1) state it with a universal $C$ for strictly positive densities and two-sided brackets; they credit van de Geer (2000, Corollary 7.5). Constants uniform in $p_0$ then give a uniform cutoff at once. Fits outside $B(p_0,K/\sqrt n)$ already lose by Wong and Shen ([1995](https://doi.org/10.1214/aos/1176324524)).
We add the rate $\lambda/2$, arbitrarily close to that of every $\chi^2$, upper brackets alone, and condition (F), which replaces compactness. We have not seen these in print, but the search was short.

**Why (N) and not brackets at scale $1/n$.** In a regular model the members within $n^{-1/2}$ of the truth need about $n^{d/2}$ brackets of $L^1$ size $1/n$, and a union bound over them fails. The proof passes through all scales from $n^{-1/2}$ to $1/n$. This replaces both the Sobolev inequality in Step 4 and the count in Step 5 of [Theorem 10](lost-knee.md#proof).

**Unbounded likelihood.** (N) needs no bound on $p/p_0$. Only (F) can fail because of collapse at small $n$, and it then often holds from some $n_1$ on. For the normal with both parameters free, $n_1(1-\lambda)>1$ is enough.

### Proof

By Markov it is enough to show $E_0\sup_p\prod(p/p_0)^\lambda(X_i)\le C$, with outer expectation if the supremum is not measurable. The far fits contribute at most $\sum_i(\int U_i^\lambda p_0^{1-\lambda})^n\le A$. Let $c_\lambda=\min(\lambda,1-\lambda)$, so that $\int p^\lambda p_0^{1-\lambda}\le1-c_\lambda h(p,p_0)^2$.

**Shells and scales.** For $j\ge0$ take the near fits with $j\le\sqrt n\,h(p,p_0)<j+1$. They lie in $B(p_0,(j+1)/\sqrt n)$. Let $u_k=2^{-k}/\sqrt n$ for $k=0,\dots,K$, where $K$ is the first with $u_K\le1/n$. For each $k$ choose a cover as in (N), and let $U^{(k)}(p)$ be the bracket over $p$. Put $U_k=\min_{i\le k}U^{(i)}(p)$. Then
$$U_0\ge U_1\ge\dots\ge U_K\ge p,\qquad h(U_k,p)\le u_k,$$
and $(U_0,\dots,U_k)$ takes at most $\prod_{i\le k}A\{(j+1)2^i\}^d$ values.

**Floors.** Fix $U_0$ and a large $T=T(\lambda)$. Let $V_k=\max(U_k,e^{-1}U_0,e^{-T}p_0)$. Then $p\le V_K$ and $D_k:=\log(V_{k-1}/V_k)\in[0,1]$, so
$$\log\frac p{p_0}\le\log\frac{V_0}{p_0}-\sum_{k=1}^KD_k.$$
Let $Z=\int V_0^\lambda p_0^{1-\lambda}$, and let $E_*$ be expectation under $n$ independent draws from $V_0^\lambda p_0^{1-\lambda}/Z$. With $m_k=E_*D_k$ and $Y_k=\sum_i\{m_k-D_k(X_i)\}$,
$$E_0\sup_p\prod_i\Bigl(\frac p{p_0}\Bigr)^\lambda\le\sup_p\bigl(Ze^{-\lambda\sum m_k}\bigr)^n\;E_*\sup_pe^{\lambda\sum_kY_k}.$$

**Drift.** By Jensen $e^{-\lambda\sum m_k}=\exp E_*\log(V_K/V_0)^\lambda\le E_*(V_K/V_0)^\lambda$. Hence
$$Ze^{-\lambda\sum m_k}\le\int V_K^\lambda p_0^{1-\lambda}.\tag{A}$$
The first-order cost $u_0$ of the coarse bracket has cancelled. What is left is the cost of the finest one and of the floors.

Split the space by the term that attains the maximum in $V_K$.

- *$e^{-T}p_0$.* The excess is at most $e^{-\lambda T}p_0$ and $p\le e^{-T}p_0$. This costs at most $e^{-\lambda T}(1-e^{-T/2})^{-2}h(p,p_0)^2$.
- *$e^{-1}U_0$.* Here $p\le e^{-1}U_0$ and $p_0\le e^TU_0$, so the floor costs at most $e^T(1-e^{-1/2})^{-2}h(U_0,p)^2\le C/n$.
- *$U_K$.* Here $p_0\le e^TU_K$, so $(U_K^\lambda-p^\lambda)p_0^{1-\lambda}\le U_K^{\lambda-1}(U_K-p)p_0^{1-\lambda}\le e^T(U_K-p)$, and $\int(U_K-p)\le u_K(2+u_K)\le3/n$.

With $T$ large enough the first line is at most $\frac12c_\lambda h(p,p_0)^2$. So
$$\int V_K^\lambda p_0^{1-\lambda}\le1-\tfrac12c_\lambda h(p,p_0)^2+C/n,\tag{C}$$
and its $n$-th power is at most $Ce^{-c_\lambda j^2/2}$.

**Fluctuation.** From $e^{-x}\le1-x+x^2/2$ for $x\ge0$, $E_*e^{tY_k}\le\exp(\frac12t^2nE_*D_k^2)$ for $t\ge0$. No truncation is needed, since only the lower tail of a sum of nonnegative variables enters. Next,
$$D_k\le2\,\frac{\sqrt{V_{k-1}}-\sqrt{V_k}}{\sqrt{V_k}},\quad V_k\ge e^{-1}V_0,\quad p_0\le e^TV_0,\quad Z\ge e^{-\lambda T}$$
give
$$E_*D_k^2\le4e^{1+T}h(U_{k-1},U_k)^2\le4e^{1+T}u_{k-1}^2=C4^{-k}/n.\tag{B}$$
By Hölder with exponents $2^k$, whose reciprocals sum to at most $1$, and a union bound inside each factor,
$$E_*\sup_pe^{\lambda\sum Y_k}\le\prod_k\Bigl(E_*\sup_pe^{2^k\lambda Y_k}\Bigr)^{2^{-k}}\le\exp\sum_k2^{-k}\Bigl\{C+\sum_{i\le k}\log\bigl(A(j+1)^d2^{id}\bigr)\Bigr\}\le C(j+1)^C.$$

**Sum.** There are at most $A(j+1)^d$ choices of $U_0$ in shell $j$. So the near fits contribute at most $\sum_jA(j+1)^dC(j+1)^Ce^{-c_\lambda j^2/2}\le C$. $\square$

The polynomial in (N) can be relaxed. The proof needs, for every $\varepsilon>0$, $\log N_+(n^{-1/2},B)+\sum_i2^{-i}\log N_+(2^{-i}n^{-1/2},B)\le\varepsilon r^2+C_\varepsilon$ for $B=B(p_0,r/\sqrt n)$, uniformly in $n$ and $p_0$.

## Checking the two conditions

**Lemma 1 (far fits, log-concave).** Let $M$ be any set of log-concave densities on the line. Then (F$_\lambda$) holds for every $\lambda<1$ and $s_1>0$, with $n_1>1/(1-\lambda)$.

*Proof.* By a change of scale and location $p_0$ has height $1$ and mode $0$, so $p_0\le e^{1-|x|}$. A density with height $H$ and mode $m$ is at most $He^{1-H|x-m|}$ ([Theorem 9](vanishing-index.md#proof), Step 1). Cut the plane in cells $H\in[e^i,e^{i+1}]$, $m\in e^{-i}[l,l+1]$. Each has a bracket $U\le Ce^i\exp(-e^i|x-m|)$, and with $\alpha=1-\lambda$
$$\int U^\lambda p_0^{1-\lambda}\le Ce^{-\alpha i}e^{-c|m|}\ (i\ge0),\qquad \le Ce^{\lambda i}e^{-c|l|}\ (i\le0).$$
There are of order $e^i$ cells per unit of $m$, so the sum of $n_1$-th powers converges if $n_1\alpha>1$. Keep these brackets outside a compact set of $(\log H,m)$, where each integral is at most $1$. Inside, the densities are unimodal under one integrable envelope, so finitely many brackets with $\int(U-p)\le\varepsilon$ cover them. A bracket containing some $p$ with $h(p,p_0)>s_1$ has integral at most $1-c_\lambda s_1^2+\varepsilon^\lambda<1$. $\square$

**Lemma 2 (far fits, power tails).** Let $M$ consist of $\sigma^{-1}g_\eta((x-m)/\sigma)$ with all $m,\sigma$, a set of shapes $\eta$ that is compact with $\eta\mapsto g_\eta$ continuous in $L^1$, and $g_\eta(x)\le C(1+|x|)^{-1-\gamma}$, $\gamma>0$. If (N) holds, so does (F$_\lambda$) for every $\lambda<1$, with some $n_1(\lambda)$.

*Proof.* Take $p_0$ with $m=0,\sigma=1$. For a cell with $\log\sigma$ and $m/\sigma$ in unit intervals, splitting the line at $|x|\asymp|m|$ gives, for some $\kappa(\lambda,\gamma)>0$,
$$\int U^\lambda p_0^{1-\lambda}\le C\min(\sigma,1/\sigma)^\kappa\bigl(1+|m|/\max(1,\sigma)\bigr)^{-\kappa}.$$
For $\sigma>1$ this is the case $\sigma<1$ with the two densities exchanged. At most $C/\sigma+C$ cells belong to a unit of $m/\max(1,\sigma)$, so a large $n_1$ makes the sum finite. The remaining parameters are compact, and (N) covers them by finitely many brackets of any size. $\square$

**Lemma 3 (near fits, regular).** Let $\theta\in\mathbb R^d$ range over a set whose truths are compact up to changes of location and scale. Suppose that near each truth
$$|\sqrt{p_\theta}-\sqrt{p_{\theta'}}|\le|\theta-\theta'|\,G,\quad\int G^2\le C,\qquad h(p_\theta,p_{\theta_0})\ge c|\theta-\theta_0|,$$
with $G$ common to a neighbourhood and $c,C$ uniform, and that $h(p_\theta,p_{\theta_0})\to0$ forces $\theta-\theta_0\to0$ uniformly. Then (N) holds.

*Proof.* The ball $B(p_0,s)$ lies in $|\theta-\theta_0|\le s/c$. Cover it by balls of radius $u/(2\sqrt C)$ and use $U=(\sqrt{p_{\theta'}}+uG/(2\sqrt C))^2$. $\square$ This lemma is standard (Gassiat and van Handel, Remark 2.4). Faces of the parameter set do no harm.

## Three families over their whole space

**Corollary 1.** For the transformed gamma, the Burr and the ex-Gaussian with all three parameters free, and $\lambda<1$, there are $C,n_1$ with $P(D>c)\le Ce^{-\lambda c/2}$ for all $n\ge n_1$ and all truths. So every function of the parameters has a finite uniform cutoff over the whole model.

Theorem 10 had this only near the edge $k_0\to0$ and as $n\to\infty$.

*Proof.* On the log scale for the first two, all densities are log-concave, so Lemma 1 gives (F). For (N) split the truths at a small $k_1$. It is chosen in the second part, and the first part then applies to that $k_1$.

*Truths with $k_0\ge k_1$.* Up to location and scale the shapes are compact, ending in the normal, the log of a Weibull and the normal. Regular coordinates at that end are $k^{-1/2}$, $1/k$, and for the ex-Gaussian with exponential mean $t$ the mean, the variance $v$ and $t^3$. In the last case
$$\frac{\partial p}{\partial(t^3)}=-\tfrac13\,p'''*\mathrm{Exp}(t)\quad\text{at fixed mean and variance},$$
which is at most $C(1+|x|)^5p$ for $v=1$ and $t$ bounded away from $1$. In the other two cases the scores are at most $C(1+|x|^3)(1+e^{2|x|})$-type functions against tails that are as light as needed near the end, and regular elsewhere. So $G$ exists.
The three scores are linearly independent: in the normal limits they are Hermite polynomials of degree 1, 2, 3, in the Weibull limit $1-e^y$, $1+y(1-e^y)$ and $\frac12e^{2y}-e^y$, and inside the families they are also different elementary functions. By continuity and compactness the information is bounded below; numerically its smallest eigenvalue on a grid up to $k=\frac19$ and $\frac13$ is at least $.010$ and for the ex-Gaussian up to $t^3/v^{3/2}=.8$ at least $.27$. Identifiability and condition 3 of Theorem 10 exclude a sequence of other members converging to the truth. Lemma 3 applies.

*Truths with $0<k_0<k_1$.* Use the notation of Theorem 10: $s_0=0$, $w_0=1$, $a_0=k_0$, $q=a/a_0-1$, $\delta=|s|+|w-1|$. Fix $\eta$ so small that (2) there holds. For $k_1$ and $s_1$ small and radii $\rho\le2s_1$ the argument at the end of its Step 1 gives $|q|+a_0\delta\le\eta$, since otherwise there would be a sequence with $k_1,s_1\to0$ that contradicts it. Then (2) gives
$$B(p_0,\rho)\subset\{|q|\le C\rho,\ a_0\min(\delta,\delta^2)\le C\rho^2\}.$$
Cut $q$ in intervals of length $cu$ and $(s,w)$ in squares of side $\epsilon$. The bracket is the product of the cell suprema of $aC(k)$, of $e^{-a(z-s)}$ and of $H_\theta^{1+\tau k}$. The first two change the density by a factor $\exp\{O(u+a_0\epsilon)(1+a_0|z|)\}$, which costs $C(u^2+a_0^2\epsilon^2)$ in $h^2$. For the third there are two cases.

- If $C\rho^2$ is small against $a_0$, all $\delta\le\delta_0/2$ and $w$ stays near $1$. By condition 2 the gradient of $\sqrt{H_\theta}$ has an envelope in $L^2$, so the cost is $Ca_0\epsilon^2$. Take $\epsilon=cu/\sqrt{a_0}$. Since $\delta\le C\rho/\sqrt{a_0}$, there are at most $C(\rho/u)^2$ squares.
- Otherwise $\delta\le C\rho^2/a_0$. For any square $\int|\sup H_\theta-H_\theta|\le C\epsilon$, because $H$ is monotone (Theorem 10, Step 5), and $(\sqrt x-\sqrt y)^2\le|x-y|$ makes the cost $Ca_0\epsilon$. Take $\epsilon=cu^2/a_0$. There are at most $C(\rho/u)^4$ squares.

In both cases $a_0\epsilon\le Cu$. The change of the exponent $1+\tau k$ costs at most $Ca_0(1+\delta)(u+a_0\epsilon)^2\le Cu^2$. So (N) holds with $d=5$.

*Truths with $k_0=0$*, such as the Pareto, are limits in Hellinger distance of members $p_j$ with $k_{0j}>0$. If $h(p_j,p_0)\le s$ then $B(p_0,s)\subset B(p_j,2s)$. So (N) holds at $p_0$ with $2^dA$ in place of $A$ and half the $s_1$. $\square$

(N) and (F) pass to subsets of a model. They also pass to finite unions: if $B(p_0,s)$ meets another part of the union in $p_1$, that part of the ball lies in $B(p_1,2s)$. The corollary therefore covers every restriction of these three families, reflections on the log scale, and the generalized gamma with both signs of its shape, which is a transformed gamma joined to its reflection.

**Corollary 2.** The same holds for the location-scale Student t with $\nu\in[1,\infty]$.

*Proof.* Use $1/\nu\in[0,1]$. The tails are at most $C(1+|x|)^{-2}$, so Lemma 2 gives (F) from (N). The score for $1/\nu$ is at most $C(1+x^4)$ near $\nu=\infty$, where the tails are light enough, and logarithmic elsewhere. The scores are $x$, $x^2-1$ and $(x^4-2x^2-1)/4$ at the normal. At finite $\nu$ the one for the degrees of freedom contains $\log(1+x^2/\nu)$ and the other two are rational. Lemma 3 applies. Numerically the smallest eigenvalue is at least $.22$. $\square$

The constants come from compactness, so neither corollary gives a usable number.

## When it is infinite

### Too many directions

Suppose the local limits at some sequences of truths are Gaussian shifts restricted to closed cones $K$, so that $D\Rightarrow\sup_{v\in K}(2\langle G,v\rangle-|v|^2)=\bigl(\sup_{v\in K,|v|=1}\langle G,v\rangle\bigr)_+^2$. Let $\gamma(K)=E\sup_{v\in K,|v|\le1}\langle G,v\rangle$.

**Proposition 1.** The 95 percent quantiles of these limits are bounded if and only if $\gamma(K)$ is. If $K$ contains $m$ unit vectors with pairwise inner products at most $\frac12$, then $\gamma(K)\ge c\sqrt{\log m}$.

*Proof.* $\sqrt D$ is a $1$-Lipschitz function of $G$ with mean $\gamma(K)$, so $P(|\sqrt D-\gamma(K)|>t)\le2e^{-t^2/2}$. The last claim is Sudakov's inequality. $\square$

So if for every $m$ there are truths with $m$ rays of alternatives whose log-likelihood ratios are asymptotically those of orthogonal Gaussian shifts, every cutoff for $D$ has limiting size one. Here $ED$ is the statistical dimension of $K$ for a convex cone (Amelunxen et al., [2014](https://doi.org/10.1093/imaiai/iau005)). In this limit (N) is a sufficient bound on $\gamma$, not a necessary one.

**Normal mixtures.** At the truth $N(0,1)$ the alternatives $(1-\epsilon)N(0,1)+\epsilon N(t,1)$ leave in the directions $e^{tx-t^2/2}-1$. Their correlation at $t,t'$ is about $e^{-(t-t')^2/2}$ for large $t,t'$. Every new unit of $t$ is a new direction, and $n$ observations can see $t$ up to order $\sqrt{\log n}$. So (N) fails: about $\sqrt{\log n}$ brackets of size $n^{-1/2}$ are needed at distance $n^{-1/2}$. $D$ is roughly the largest of $\sqrt{\log n}$ squared normals, of order $\log\log n$.
Hartigan (1985) proved the divergence, and we recall the rate from him and from Liu and Shao ([2004](https://doi.org/10.1016/s0378-3758(03)00138-1)). If the means are bounded the directions form a compact set and $D$ has a limit law (Dacunha-Castelle and Gassiat [1999](https://doi.org/10.1214/aos/1017938921); Liu and Shao [2003](https://doi.org/10.1214/aos/1056562463)). Gassiat and van Handel ([2012](https://arxiv.org/abs/1202.3482)) prove the analogue of (N) for finite mixtures of translates with bounded means, at a fixed truth.

The growth is very slow. Simulated quantiles of $D$ for the one-component contamination model, 600 samples each:

| $n$ | median | 90% | 95% |
|---:|---:|---:|---:|
| $10^2$ | .9 | 3.9 | 5.1 |
| $10^4$ | 1.2 | 4.3 | 5.7 |
| $10^6$ | 1.4 | 4.5 | 6.2 |
| $10^9$ | 1.7 | 5.2 | 6.6 |

**`sinexp`.** The density $e^{-x}\{1+\sin(2\pi\theta(e^{-x}-\frac12))\}$ has one parameter and a likelihood bounded by $2^ne^{-\sum x_i}$. For almost every sample that bound is the supremum, by [Kronecker's theorem](../../../univariateML-cpp/include/cppunivariate/distributions/sinexp/README.md). So $D=2\sum\log\{2/(1+\sin(\cdot))\}$ grows linearly in $n$ at every truth, and $c^*=\infty$ with size tending to one. Here (F) fails: infinitely many alternatives stay at a fixed distance from each other and from the truth.

**`ferguson`.** At a truth $0<\theta_0<1$ put the peak at the largest observation $x$. Its log density there is at least $(1-x)^{-4}-1$, and $1-x=O_P(1/n)$. The other observations lose at most $O(n)$. So $D\to\infty$ and $c^*=\infty$. The likelihood is finite for every sample but not bounded uniformly in the data.

### Too few informative observations

Let $Q$ be a family of laws on $\{1,2,\dots\}$, and add a free zero mass: $(1-w)\delta_0+wq$, $0\le w\le1$, $q\in Q$. Let $D^Q_{k,\varphi}$ be the statistic for a parameter $\varphi$ of $Q$ from $k$ observations of $q$, with $D^Q_0=0$.

**Proposition 2.** The likelihood splits, so for every $n$
$$P(D_\varphi>c)=\sum_{k\le n}P(\mathrm{Bin}(n,w)=k)\,P_q(D^Q_{k,\varphi}>c).$$
Hence the cutoff $c$ for $\varphi$ has limiting size at least $\sup_{\mu,q}\sum_kP(\mathrm{Poisson}(\mu)=k)P_q(D^Q_{k,\varphi}>c)$.

*Proof.* The likelihood is $(1-w)^{n-k}w^k\prod q(x_i)$ over the $k$ positive values. The first part has the same maximum under the null and cancels. Let $w=\mu/n$. $\square$

So a zero-modified family inherits all the small-sample behaviour of its positive part, for ever. Two consequences:

- **Good case.** If $Q$ is a one-parameter exponential family, as for the Poisson, geometric and binomial with known size, the cutoff $7.38$ is valid for its parameter at every $n$, by the [proposition on exponential families](rare.md). The zero mass itself is a binomial parameter, so $7.38$ serves it too.
- **Bad case.** If $Q$ can put a large share of its mass near any one value while some members spread widely, a single positive observation is fitted far too well.

**Theorem 14 (negative binomial with extra zeros).** Let all three parameters be free. For the size parameter, the success probability and the mean of the parent, every cutoff $c$ has limiting size at least $e^{-1}$, both with zero modification and with zero inflation. So $c^*=\infty$, although the likelihood is at most $1$.

*Proof for the size.* Let the truth have size $1$ and parent mean $m$, and let $P(X>0)=1/n$. With probability tending to $e^{-1}$ there is exactly one positive observation $x$. It is geometric on $1,2,\dots$ with mean $1+m$. Under the null the positive part is geometric, and its largest probability at $x\ge2$ is $\frac1x(1-\frac1x)^{x-1}\le\frac1{2x}$. Without the null the size may tend to infinity, which gives the zero-truncated Poisson with parent mean $x$. By Stirling its probability at $x$ is at least $e^{-1/(12x)}/\sqrt{2\pi x}$. So
$$D_{\text{size}}\ge\log\frac{2x}\pi-\frac1{6x}.$$
Let $n\to\infty$ and then $m\to\infty$. Since $x\to\infty$ in probability, $\liminf P(D_{\text{size}}>c)\ge e^{-1}$.
With zero inflation the total zero mass must be at least that of the parent. The truth satisfies this for $n\ge2$ and $m\ge1$, and so does the alternative, whose zero mass is $1-1/n\ge e^{-x}$. The null only gets smaller.

*The other two parameters.* Keep the truth and the alternative, whose probability at $x$ is at least $cx^{-1/2}$. It remains to bound the null probability of $x$ for every size $r$. Given that it is positive, a negative binomial variable with $r\le1$ has decreasing probabilities, so its probability at $x$ is at most $1/x$. For $r\ge1$ the law is log-concave, so its largest probability is at most $C$ divided by its SD, and conditioning on a positive value at most doubles it, as $P(X=0)\le1/(1+m)$.

- *Success probability held at $1/(1+m)$.* For $r\ge1$ the variance is $rm(1+m)\ge m^2$. So the null probability is at most $C/\min(x,m)$.
- *Parent mean held at $m$.* Let $B>1$. For $1<r\le B$ the SD is at least $m/\sqrt B$. For $r>B$, the Poisson included, the mode is within $m/B+1$ of $m$ and the probabilities are monotone on each side of it. So the probability at $x$ is at most $C/|x-m|$ if $|x-m|\ge2m/B+2$. That holds with probability $1-O(1/B)$ for large $m$.

Since $x$ is of order $m$, $D\to\infty$ in probability given one positive count, as $m\to\infty$ and then $B\to\infty$. $\square$

The mean of the whole distribution, zero mass included, is a different parameter. There the free zero mass can compensate, and the argument does not apply.

Size in percent of three cutoffs, 800 samples per cell, $n\,P(X>0)=1$:

| $n$ | $m$ | Size parameter: 3.84 | 7.38 | 12 | Success probability: 3.84 | 7.38 | 12 |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 100 | 30 | 17 | .5 | 0 | 6 | .1 | 0 |
| 100 | $10^3$ | 41 | 12 | .9 | 42 | 2 | .8 |
| 100 | $10^6$ | 40 | 35 | 29 | 39 | 36 | 34 |
| $10^4$ | $10^3$ | 42 | 11 | .5 | 44 | 2 | .6 |
| $10^4$ | $10^6$ | 42 | 37 | 30 | 42 | 38 | 35 |

The direct optimizer over all three parameters agrees with the profile to $.004$, the resolution of its grid, in log-likelihood.

- The failure needs about one positive count and a large mean. Once many positive counts are expected, the statistic is an ordinary one for the positive part.
- The mechanism is not special to this family. Whenever the positive part contains the negative binomial with size at least $1$, the full statistic $D$ has no finite uniform cutoff. For a single parameter it is also needed that every member of its null has probability $O(1/x)$ at $x$.
- A **continuous** positive part with free location or scale and shape has an unbounded likelihood outright as soon as there is one positive value.
- **Without** the extra zero mass we saw nothing in this corner, in a small simulation for the mean only. A tiny size makes zeros cheap but also forces the positive counts to be spread out like $1/x$. At $n\,$size$\,\log(1/p)=1$ and $5$, $p=10^{-2}$ and $10^{-6}$, $n=3000$, the 95 percent quantile for the mean was between $3.0$ and $4.3$.

## Which families

| | Families | Basis |
|---|---|---|
| **Finite, proved here** | `trgamma`, `invtrgamma`, `gengamma`, `burr`, `invburr`, `emg`; their subfamilies, among them `gamma`, `invgamma`, `naka`, `weibull`, `invweibull`, `lnorm`, `lomax`, `invpareto`, `llogis`, `paralogis`, `invparalogis`; `lst` and `std` with $\nu\ge1$ | Corollaries 1 and 2 |
| **Finite, by the 7.38 bound** | one-parameter exponential families; `zero = "modified"` with a Poisson, geometric or fixed-size binomial parent | [chapter 8](rare.md), Proposition 2 |
| **Far fits settled, near fits open** | other families that are log-concave in $x$ or $\log x$: `gb2`, `betapr`, `gompertz`, `sn`, `hyperbolic`, `gig` and more | Lemma 1 |
| **Plausible** | location-scale families whose shapes are compact after adding limits: `st`, `sstd`, `huber`, `ged` with its power bounded below, `gpd` and `gev` with shape at least $-1$; `nbinom` without extra zeros | (N) not checked at singular or support-changing limits |
| **Infinite, bounded likelihood** | `sinexp`; `nbinom` with `zero = "modified"` or `"inflated"`, both parameters free | proved above |
| **Infinite, likelihood finite on each sample** | `ferguson` | proved above |
| **Empty set** | every family whose unrestricted likelihood is unbounded | immediate |

Among the ordinary two- to four-parameter base families we found no infinite cutoff with a bounded likelihood. The search was by reading, with one reason in mind: many of them are log-concave, at least after taking logarithms. A log-concave law cannot keep a distant spike next to its bulk, which the mixture and the negative binomial example rely on. This is a heuristic, and the question stays open.

## Open

- (N) for the whole GB2. [Theorem 24](gb2-knee.md#a-finite-cutoff) covers the edge where one shape vanishes and the other does not. And (N) for the skew normal at zero slant and at the half-normal.
- Is (N) close to necessary? Proposition 1 answers this only for Gaussian limits that are cones.
- What to report for zero-modified families with two free parameters. A cutoff that depends on the number of positive counts is the obvious candidate, since Proposition 2 reduces the problem to the positive part given that number.
- The mean of the whole distribution under zero modification. Other parents, such as `bbinom`, `bnbinom`, `pig` and `poilog`.
- Explicit constants.
