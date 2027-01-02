# The cutoff is a supremum over limit experiments

Part of [Uniform Wilks sets](README.md). [Checks](check_limits.py). Written 2027-01-02. Reviewed once by an independent AI agent, whose corrections are included.

**Status.** Written proofs. Lemma 1 and the structure in Proposition 1 are known, and so are special cases of Theorem 26, see [prior work](#prior-work). Theorem 26 and three ways to check its condition (S) are proved here. Given (S) the theorem itself is short: (S) says that no supremum is lost on the way to the limit. The content is in the form of the limits, the nets inside the null, and the ways to check (S).

**Answer.** Take any sequence of truths, drifting or not. After rescaling by $\sqrt n\times$ Hellinger distance, a subsequence of the models tends to a limit experiment, which is a product of a Gaussian and a Poisson part. If suprema over the model and over the null are not lost on the way, then
$$D_\varphi\Rightarrow2\Bigl\{\sup_T\log L-\sup_F\log L\Bigr\},\tag{1}$$
where $T$ is the limit of the model and $F$ the limit of the null. The infimum $c^*$ of the uniformly valid cutoffs is the supremum of the 95 percent quantiles of these laws.

- That $c^*$ is the supremum of the quantiles of the limit laws of $D_\varphi$ needs **no** conditions.
- That the limit laws are those of the limit experiment needs two: far fits lose, and **(S)** the suprema are nearly attained on finite nets.
- (S) is not a formality. There is a sequence of models with bounded densities that satisfies [Theorem 13](finiteness.md#the-theorem) with constants not depending on $n$, whose limit experiment gives $5.99$ and whose cutoff is $10.60$ ([example](#why-s-is-needed)).
- No continuity or smoothness of $\varphi$ is needed.

## The cutoff and the limit laws

Let $M_n$ be models, possibly changing with $n$, and $D_n$ any measurable statistic with values in $[0,\infty]$. Let $\mathcal L$ be the set of all weak limits in $[0,\infty]$ of the laws of $D_{n}$ under $p_{n}$, over all sequences $p_n\in M_n$ and all subsequences of $n$. For a law $L$ let $q(L)=\inf\{c:L(c,\infty]\le\alpha\}$. A cutoff $c$ is *valid* if $\limsup_n\sup_{p\in M_n}P_p(D_n>c)\le\alpha$.

**Lemma 1.** Put $c^*=\sup_{\mathcal L}q(L)\in[0,\infty]$. Every $c>c^*$ is valid and no $c<c^*$ is. If $c^*>0$ there is a worst sequence: an $L\in\mathcal L$ with $L[c^*,\infty]\ge\alpha$. And $c^*$ itself is valid if no $L\in\mathcal L$ has an atom there.

*Proof.* Laws on the compact space $[0,\infty]$ are weakly compact, so every sequence has a subsequence with a limit in $\mathcal L$.
If $c<c^*$, some $L\in\mathcal L$ has $L(c,\infty]>\alpha$. The set is open, so the rejection probability stays above $\alpha$ along the sequence that gives $L$.
If $c>c^*$ is not valid, some sequence has $P(D_n>c)\to\beta>\alpha$. A further limit $L$ has $L[c,\infty]\ge\beta$. But $q(L)<c$, so $L(c',\infty]\le\alpha$ for some $c'<c$, a contradiction.
For the last part, $\mathcal L$ is closed by a diagonal argument. Take $L_k$ with $q(L_k)\to c^*$ and a weak limit $L$. For $c<c^*$, $L_k(c,\infty]>\alpha$ for large $k$, so $L[c,\infty]\ge\alpha$. Let $c\uparrow c^*$. If $c^*$ is not valid, a limit has $L[c^*,\infty]>\alpha$, while $L(c,\infty]\le\alpha$ for all $c>c^*$, so it has an atom at $c^*$. $\square$

So the problem is to find the limit laws.

## The limit experiments

Let all members have mass one. Let $p_n\in M_n$ be the truths, $X_1,\dots,X_n$ independent from $p_n$, and for $p\in M_n$
$$d_n(p,p')=\sqrt n\,h(p,p'),\quad h^2=\int(\sqrt p-\sqrt{p'})^2,\qquad\ell_n(p)=\sum_i\log\frac{p(X_i)}{p_n(X_i)},\quad L_n=e^{\ell_n}.$$
Write $B(r)=\{d_n(p,p_n)\le r\}$.

**Proposition 1.** Let $p_n^1,\dots,p_n^m\in B(r)$. Along a subsequence $(L_n(p_n^j))_j$ converges in law to some $(L_j)_j$ with $EL_j\le1$, and all $d_n$ among the points converge. The limit has the form
$$\log L_j=-d_j^2+G_j-\tfrac14\operatorname{Var}G_j+\int y_j\,(N-\nu)(dy)+\int\{2\log(1+\tfrac{y_j}2)-y_j\}\,N(dy),\tag{2}$$
where $d_j=\lim d_n(p_n^j,p_n)$, $G$ is a centred Gaussian vector and $N$ an independent Poisson process with intensity $\nu$ on $[-2,\infty)^m\setminus\{0\}$, with $\operatorname{Var}G_j+\int y_j^2d\nu\le4d_j^2$.

*Proof.* Put $Y_{ij}=2\{\sqrt{p_n^j/p_n}(X_i)-1\}\ge-2$. Then $E\,Y_{ij}^2\le4h^2\le4r^2/n$ and $nEY_{ij}=-d_n(p_n^j,p_n)^2$. The vectors $Y_i$ are a null array with bounded total variance. So along a subsequence $\sum_iY_i$ tends to an infinitely divisible vector with Gaussian part $G$ and Lévy measure $\nu$. The means converge as well, because $nE|Y_{ij}|1\{|Y_{ij}|>K\}\le4r^2/K$.
Now $\ell_n(p_n^j)=\sum_iY_{ij}+\sum_ig(Y_{ij})$ with $g(y)=2\log(1+y/2)-y$. Near $0$, $g(y)=-y^2/4+O(|y|^3)$. The sum over $|Y_{ij}|\le\epsilon$ tends to $-\frac14\operatorname{Var}G_j$ plus an error that vanishes with $\epsilon$, by the law of large numbers for the truncated squares. The larger terms converge to the sum over the points of $N$, jointly. At $y=-2$ the limit is $\log L=-\infty$, which is allowed. $EL_j\le1$ is Fatou's lemma. $\square$

If members may have mass below one, as some limits in other chapters do, (2) gets the extra term $-\lim n(1-\int p_n^j)$.

So there are two sources of randomness, and one deterministic loss.

- **Gaussian part.** Many observations, each with little to say.
- **Poisson part.** A bounded number of observations that each change the likelihood by a factor. Walls, knees and rare counts are of this kind.
- **Lost mass.** A member may put mass of order $1/n$ where the truth has almost none. No observation shows this, but the member pays for it: $EL_j<1$. For uniforms on $(0,\theta)$ with truth $1$ and $\theta=1+t/n$, $t\ge0$, $\log L_t=-t$ and nothing is random.

We call the limit *Gaussian* if there is no Poisson part and no lost mass, that is if $\operatorname{Var}G_j=4d_j^2$ for all members. Then $\log L_j=\langle Z,v_j\rangle-\frac12|v_j|^2$ with $d_j=|v_j|/2$, for a standard normal $Z$. Two conditions give this: $n\int_{p_n=0}p_n^j\to0$, and $nE\,Y_{1j}^21\{|Y_{1j}|>\epsilon\}\to0$ for all $\epsilon>0$.

Countably many sequences converge together along a diagonal subsequence. But no subsequence works for all sequences of members at once, so the limit will be built on countable sets of members.

## The theorem

Let $\varphi$ be any function on $M_n$, $F_n=\{p\in M_n:\varphi(p)=\varphi(p_n)\}$ and $D_n=2\{\sup_{M_n}\ell_n-\sup_{F_n}\ell_n\}$. Probabilities of events that are not measurable are outer probabilities, and $\infty-\infty$ does not occur under (T). Two conditions, for the sequence $p_n$:

- **(T), tight.** $\sup_{M_n}\ell_n$ is bounded in probability, and for every $\delta>0$ there is $r$ with $\limsup_nP(\sup_{M_n\setminus B(r)}\ell_n\ge0)\le\delta$.
- **(S), separable.** For $S_n=M_n$ and for $S_n=F_n$: for all $r,\epsilon,\delta>0$ there are $m$ and sets $S_n'\subset S_n\cap B(r)$ of at most $m$ points with
$$\limsup_nP\Bigl(\sup_{S_n\cap B(r)}\ell_n>\max_{S_n'}\ell_n+\epsilon\Bigr)\le\delta.$$

**Theorem 26 (limits).** Let (T) and (S) hold. Then every subsequence has a further subsequence along which (1) holds. Here $T\supset F$ are countable sets of limits of sequences in $M_n$ and in $F_n$, and $L$ is a process on $T$ of the form (2). Both suprema are finite and nonnegative. They do not depend on the choice of sequences: if $p_n'\in F_n$ is any other $d_n$-bounded sequence and $L_n(p_n')$ converges jointly with the rest to some $L'$, then $\log L'\le\sup_F\log L$ almost surely, and likewise for $M_n$ and $T$.

Hence, if (T) and (S) hold for all sequences of truths,
$$c^*=\sup\;\bigl\{95\%\text{ quantile of }2(\sup\nolimits_T\log L-\sup\nolimits_F\log L)\bigr\},\tag{3}$$
over all limit experiments $(T,F,L)$ of the model.

*Proof.* Use (S) for $r=\epsilon^{-1}=\delta^{-1}=k$, $k=1,2,\dots$. Adding points to $S_n'$ does no harm, so the nets may be taken nested in $k$ and may contain $p_n$. By Proposition 1 and a diagonal argument, all net points converge together along a subsequence, in $d_n$ and in the law of $L_n$. Let $T_k\supset F_k$ be the limits of the nets, and
$$A_k=\max_{T_k}\log L\ge0,\qquad B_k=\max_{F_k}\log L\ge0 .$$
These increase to some $A,B$. By (T), $A_k$ is bounded in probability uniformly in $k$, so $B\le A<\infty$.

By (T), with probability at least $1-\delta$ no fit outside $B(k)$ has $\ell_n\ge0$ when $k$ and $n$ are large, while $\ell_n(p_n)=0$. So both suprema are attained inside, up to any error. By (S) they differ there from the maxima over the nets by at most $1/k$, with probability at least $1-2/k$ in the limit. The maxima over the nets converge jointly to $(A_k,B_k)$ by the continuous mapping theorem. Let $k\to\infty$ (Billingsley, Theorem 3.2): $D_n\Rightarrow2(A-B)$.

With $T=\bigcup T_k$ and $F=\bigcup F_k$ this is (1). For the last claim let $p_n'\in F_n\cap B(r)$ be as stated. By (S) and the portmanteau theorem, for $k\ge r$
$$P\{\log L'>\max_{F_k}\log L+1/k\}\le\liminf_nP\{\ell_n(p_n')>\max\ell_n+1/k\}\le1/k,$$
with the maximum over the net for $F_n$. So $\log L'\le B$ almost surely. The same works for $T$. Equation (3) is Lemma 1. $\square$

**How much (S) assumes.** Given (T), (S) is equivalent, along subsequences, to convergence in law of each supremum to the one in the limit experiment. For if the maximum over the nets and the supremum above it have the same limit law, their difference tends to zero. So (S) cannot be weakened, only made easier to check.

The limit of the null is a set of limits of points of the null. This is the continuity problem of the earlier chapters, and (S) for $F_n$ is all that is left of it. Nets must lie **in the null**. [Theorem 27](interest.md#any-function-one-limit-per-family) removes it: conditions on the family alone give the limit for every $\varphi$, as long as the limit has no isolated random peaks.

**Corollary (Gaussian limits).** If the limit is Gaussian, $T$ and $F$ correspond to sets $K\supset K_F$ in a Hilbert space and
$$D_n\Rightarrow\sup_{v\in K}\{2\langle Z,v\rangle-|v|^2\}-\sup_{v\in K_F}\{2\langle Z,v\rangle-|v|^2\}.$$
In finite dimension this is $\operatorname{dist}(Z,K_F)^2-\operatorname{dist}(Z,K)^2$.

Without the condition on lost mass this is false. For $(1-\theta^2)N(\theta,1)+\theta^2\delta_*$ at $\theta=0$, with $\delta_*$ a point mass at an extra point, each $\theta=v/\sqrt n$ pays $v^2$ more and $D\Rightarrow Z^2/3$ in place of $Z^2$.

So everything in the [criterion](criterion.md) is geometry of $K$ and $K_F$.

## Checking (T)

**Proposition 2.** (N) and (F$_\lambda$) of [Theorem 13](finiteness.md#the-theorem) give (T) for every sequence of truths, if the integrals in (F$_\lambda$) are at most $1-\eta$ for a fixed $\eta>0$.

*Proof.* The proof of Theorem 13 bounds $E\sup\prod(p/p_0)^\lambda$ over the near fits with $\sqrt n\,h\ge r$ by the tail of a convergent series, which tends to $0$ as $r\to\infty$, uniformly in $n$ and $p_0$. The far fits give at most $(1-\eta)^{n-n_1}A\to0$. Use Markov's inequality. The first half of (T) is Theorem 13 itself. $\square$

The stronger form of (F$_\lambda$) costs nothing in Lemmas 1 and 2 of that chapter. Outside a large compact set of parameters the integrals there are at most $\frac12$, and inside they are at most $1-c_\lambda s_1^2+\varepsilon^\lambda$.

## Checking (S)

**Proposition 3 (equicontinuity).** Let $S_n\cap B(r)$ be totally bounded in some metric, uniformly in $n$. Suppose that for some $\gamma>0$ the processes $L_n^\gamma$ are asymptotically equicontinuous in probability on it. Then (S) holds for $S_n$.

*Proof.* Take a $\rho$-net. With high probability $\sup L_n^\gamma\le\max_{\rm net}L_n^\gamma+\epsilon$. The supremum is at least $1$, as $p_n\in S_n$. So its logarithm exceeds that of the maximum by at most $C_\gamma\epsilon$. $\square$

With $d$ coordinates $t$ and $L_n$ continuous in them, Kolmogorov's criterion $E|L_n^{1/m}(t)-L_n^{1/m}(t')|^m\le C|t-t'|^{q}$ with $q>d$ is enough. This is the route of Ibragimov and Has'minskii for regular models. It fails at walls, where $L_n$ jumps.

**Proposition 4 (concavity).** Let $S_n\cap B(r)\subset C_n\subset S_n\cap B(r')$ for some $r'$. In suitable coordinates let $C_n$ be a convex subset of a bounded set in $\mathbb R^d$, the bound and $d$ not depending on $n$, and let $\ell_n$ be concave on it, with the value $-\infty$ allowed. Suppose that for every $\delta$ there are $\rho,K>0$ such that with probability at least $1-\delta$, for large $n$, $C_n$ contains a random ball of radius $\rho$ on which $\ell_n\ge-K$. If $\sup\ell_n$ is bounded in probability, then (S) holds.

*Proof.* Let $b$ be the ball, $0<s<1$ and $p\in C_n$. As $C_n$ is convex, $(1-s)p+s\,b$ is a ball of radius $s\rho$ in $C_n$. A net of mesh $s\rho$, whose size depends on $s\rho$ and the bound only, has a point $p'$ in it. By concavity $\ell_n(p')\ge(1-s)\ell_n(p)-sK$. For $\ell_n(p)\ge0$ the loss is at most $s\{\sup\ell_n+K\}$, which is small for small $s$. $\square$

In (S) the net may use $r'$ in place of $r$, since the proof of the theorem only needs nets in some ball. Walls are no obstacle here: the maximum may sit on the edge of the region where $\ell_n$ is finite, and the net approaches it from inside. For a null the ball is taken inside the null, in its own dimension.

**Proposition 5 (walls and knees).** Let $r\ge0$ be convex and nonincreasing on the line, not constant, and for $w>0$
$$\ell(s,w)=\mu(s+\kappa w)-\sum_ir\Bigl(\frac{u_i-s}w\Bigr)+C,\qquad\ell(s,0)=\mu s+C\ \text{ if }s\le\min u_i,\ \text{else }-\infty,$$
with $0<\mu<\infty$, $\kappa\ge0$ and $C$ depending on the data $u_i$ only. On a bounded set $|s|\le R$, $0\le w\le R$, and when $C$ is bounded in probability, a finite grid loses arbitrarily little: for small $\rho$ every fit with $\ell(s,w)\ge0$ has a grid point with $\ell(s',w')\ge\ell(s,w)-\mu(2\rho+\kappa\rho^2)$.

*Proof.* Take a grid with $w'=0$ included, $s'\in[s-2\rho,s-\rho]$ and $0\le w-w'\le\rho^2$. Since $r$ is convex, nonincreasing and not constant, $r(y)\ge c|y|-C'$ for $y\le0$ with $c>0$. So if some $(u_i-s)/w\le-1/\rho$, then $\ell(s,w)\le\mu(1+\kappa)R+|C|+C'-c/\rho$, which is negative for small $\rho$. The same holds if $w=0$ and some $u_i<s$.
Hence all $y_i=(u_i-s)/w>-1/\rho$. For $w'>0$ we have $(u_i-s')/w'\ge y_i$: this is clear if $u_i\ge s$, and otherwise it says $|y_i|(w-w')\le s-s'$, which holds because $|y_i|(w-w')\le\rho$. So no term $r$ increases. For $w'=0$, $w\le\rho^2$ and $u_i>s-\rho\ge s'$, so the wall at $s'$ is allowed. What is lost is at most $\mu(s-s')+\mu\kappa(w-w')$. $\square$

This is the limit likelihood of [the lost knee](lost-knee.md#the-limit-model). By the uniform expansion in the proof of Theorem 11 there, the sample likelihood inherits (S). With the width held, move $s$ only. With the location held at $0$, $\ell$ is continuous in $w$, uniformly unless some $u_i$ is within $\eta$ of $0$, which has probability $O(\eta)$; then use Proposition 3. So the move that works in general is **towards the safe side of the wall**.

## Why (S) is needed

**Example (spike).** For $\theta\in\mathbb R$ let $X-\theta$ have density proportional to
$$e^{-y}\{1+9\cdot1(y<\omega_n)\},\qquad y>0,$$
with $\omega_n\to0$ very fast, say $\omega_n=e^{-n}$. Let the null be a fixed $\theta_0=0$.

- *Limit experiment.* The spike has mass about $9\omega_n$ and $n\omega_n\to0$. So the limit is the shifted exponential: $L_t=e^t1\{t<U\}$ with $U$ exponential and $t=n\theta$. This gives $D=2U$, which is $\chi^2_2$ with cutoff $2\log20=5.99$.
- *The statistic.* Put $\theta=X_{(1)}$. The smallest observation falls in the spike of the fitted density, although it is not in the spike of the true one. So
$$D_n\Rightarrow2U+2\log10,\qquad c^*=2\log20+2\log10=10.60 .$$
The cutoff $5.99$ has size $\frac12$. The model changes with $n$, but one fixed model does the same: let $\theta\in(0,1]$ with spike width $e^{-1/\theta}$, and truths $\theta_n=1/(2\log n)$.
- *(N) and (F) hold.* For $\theta$ in an interval of length $\epsilon$ there is an upper bracket with squared Hellinger error at most $C\epsilon$, with $C$ not depending on $\omega_n$: if $\epsilon\ge\omega_n$, a spike of height $10$ over the whole interval costs a multiple of its length, and if $\epsilon<\omega_n$ the bracket differs from a member's own spike only on pieces of length $\epsilon$. These constants do not depend on $n$. In the other direction $h^2\ge c|\theta-\theta'|$ for $|\theta-\theta'|\le1$, because of the wall. So (N) holds with $d=2$. For fits with $|\theta|$ large use the same brackets on unit intervals, whose integrals in (F$_\lambda$) decay exponentially in $|\theta|$. In between, fine brackets have integrals at most $1-\eta$.

So finite complexity makes the cutoff finite, but does not make the limit experiment right. What fails is (S): no finite set of $\theta$ chosen in advance contains one with its spike on an observation. In words, the fit uses a feature of the density too narrow to be seen in the limit. The collapse of a mixture component or of the Student t on one observation is the extreme form.

## Use

To find $c^*$ for a parameter of a given family:

1. List the sequences of truths up to symmetry, and their limit experiments. Proposition 1 says what to look for: which members have likelihood ratios with few large terms, and which have many small ones.
2. Find the limit of the null for each.
3. Check (T), usually by Lemma 1 or 2 of [finiteness](finiteness.md#checking-the-two-conditions), and (S).
4. Take the largest quantile.

**A worked example.** The exponential with free shift $\theta$ and rate $a$. By symmetry one truth is enough, $\theta=0$ and $a=1$. With $t=n\theta$ and $a=1+b/\sqrt n$ the limit is
$$\log L=\bigl(t\ \text{if }t\le U,\ \text{else}-\infty\bigr)+bG-\tfrac12b^2 .$$
This is a Poisson factor times a Gaussian factor, a case of the limit in Chernozhukov and Hong ([prior work](#prior-work)). Near the truth take the coordinates $a$ and $a\theta$, suitably scaled. The log-likelihood $n\log a-a\sum x_i+na\theta$ is concave in them, and the constraint $a\theta\le a\,x_{(1)}$ is linear. So Proposition 4 applies to the model and, with $a$ or $\theta$ held, to the nulls. For (T), $h^2\ge c\{|\theta|+(a-1)^2\}$ near the truth. Brackets of Hellinger size $u$ have steps of order $u^2$ in $\theta$ and $u$ in $a$, which is (N) with $d=3$. Lemma 1 of [finiteness](finiteness.md#checking-the-two-conditions) gives (F$_\lambda$). The cutoffs are $5.99$ for $\theta$, $3.84$ for $a$ and $7.81$ for both, since $\chi^2_2+\chi^2_1=\chi^2_3$.

**How the other chapters fit.** Most of them prove (1) for their family. This is where their limits stand in the list.

| Limit experiment | Examples |
|---|---|
| Gaussian, $K$ with flat faces | [criterion](criterion.md), [truncated normal](truncated-normal.md), the [GB2](gb2.md) at the lognormal (limit assumed there), [Gompertz and smooth functions](interest.md), [Student t](student-t.md) with $\nu\ge1$ |
| Gaussian, $K_F$ singular | $\omega$ at zero slant in the [skew normal](skew-normal.md) |
| Gaussian for an index times Poisson for the rest | [gamma](gamma.md), [Lomax](lomax.md), [vanishing index](vanishing-index.md), [lost knee](lost-knee.md), [GB2 with a vanishing tail](gb2-knee.md), the half-normal end of the [skew normal](skew-normal.md), the uniform end of the [generalized Pareto](generalized-pareto.md) |
| Poisson only | [rare counts](rare.md) in one-parameter families |
| None: (T) fails | [Student t](student-t.md) without a bound, [negative binomial with extra zeros](finiteness.md#too-few-informative-observations) |

In the last row Lemma 1 still holds, with $c^*=\infty$.

The theorem does not replace those proofs. Their work is steps 1 and 3, above all the uniform control near the knee.

## Existence, location and height

Three projects here study the limiting likelihood. The [existence atlas](../existence-atlas/README.md) asks whether a sample has a maximum and where fits escape. The [pointwise asymptotics](../asymptotics-coverage/README.md) ask **where** the maximum is, at a fixed truth. This folder asks **how high** it is over the model compared with the null, at drifting truths.

The [stratified argmax note](../stratified-argmax/2026-12-06-stratified-argmax.md) is the bridge. It glues the local parameter spaces of all faces into one space and writes the log-likelihood there as $G_n(h,W_n)$, with $W_n\Rightarrow W$.

| Argmax note | Here |
|---|---|
| (A1): competitive fits have $\sqrt n\,H=O_P(1)$ | second half of (T) |
| (B2): a limsup bound along all convergent sequences, also across seams, and recovery at the maximizer | (S), which asks this of the supremum only |
| (B3): a unique maximizer | not needed for the height |
| Corollary C: the limit of $2\{\sup\ell_n-\ell_n(\theta_0)\}$, and nulls by treating both fits with a common $W_n$ | (1), with the limit written as in (2) |

So (1) at a fixed truth was in substance in that note. Theorem 26 adds drifting truths, the form (2), nets inside the null and the link to $c^*$.

**The limit process need not be the limit experiment.** The note's $G$ may take a larger value at a random point than the limits of fixed members show. In the [spike example](#why-s-is-needed), with $h=n\theta$ and $U$ the limit of $nX_{(1)}$, take
$$G(h,U)=h\ \ (h<U),\qquad G(U,U)=U+\log10,\qquad G(h,U)=-\infty\ \ (h>U).$$
This satisfies (B2). Its supremum gives the correct $2U+2\log10$, while the limit experiment gives $2U$. At each fixed $h$ the two agree almost surely. Hence, where the suprema over the model and the null both converge to those of $G$, (S) says that $G$ gains nothing at such points. When (S) fails, the glued process can still give the cutoff through Lemma 1.

What carries over from the other two projects:

- **Where to look.** The [law closures](../law-closure/README.md) list the faces that truths can drift to. An escape on a sample is a hint only, since it need not lead to a limit law.
- **Unbounded likelihoods.** If the likelihood is unbounded over the model but not over the null, $D=\infty$.
- **Not the converse.** The negative binomial with extra zeros has a bounded likelihood and [$c^*=\infty$](finiteness.md#too-few-informative-observations). And a face can be harmless: the normal limit of the [Student t](student-t.md) with $\nu\ge1$ leaves $3.84$ for $\nu$.
- **Not fixed truths alone.** Their limits are among those in Lemma 1, but the largest quantile may belong to a drifting truth.

## Prior work

One search, 2027-01-02. Read in the source unless marked.

- **Lemma 1** is the argument of Theorem 2.1 in Andrews, Cheng and Guggenberger ([2020](https://doi.org/10.1016/j.jeconom.2020.04.027)), written for limit laws instead of rejection probabilities at one critical value.
- **Proposition 1.** That limits of such arrays are exactly the products of a Gaussian and a Poisson experiment is Corollary 5.10 and Theorem 5.11 of Milbrodt and Strasser, in Janssen, Milbrodt and Strasser ([1985](https://doi.org/10.1007/978-1-4615-7261-9), chapter I). They credit Le Cam (1974, not seen). Their Theorem 6.3 says when the limit is Gaussian. Lost mass is part of their Poisson experiments. Our proof only makes the likelihood (2) explicit.
- **Theorem 26** is known for Gaussian limits in regular models: van der Vaart (*Asymptotic Statistics*, 1998), Theorem 16.7, with local sets for the model and the null that converge. Drton ([2009](https://arxiv.org/abs/math/0703360)), Theorem 2.6, has the version with tangent cones. Without identifiability, and at a fixed truth, the limit is a supremum of a Gaussian process (Dacunha-Castelle and Gassiat [1997](http://www.numdam.org/item/PS_1997__1__285_0.pdf), Theorem 3.1). For densities with jumps, Pflug ([1983](https://doi.org/10.1007/BF00532591)), Theorem 1, has convergence of the whole process for one parameter, with a compound Poisson limit and truths at distance of order $1/n$. Chernozhukov and Hong ([2004](https://doi.org/10.1111/j.1468-0262.2004.00540.x)) have a jump location with regular shape parameters. The limit is a Poisson factor times an independent Gaussian factor (Theorem 3.1, drifting truths), and the maximum likelihood estimator converges to the maximizer of the limit (Theorem 3.5, by epi-convergence). Hirano and Porter ([2003](https://doi.org/10.1111/1468-0262.00451)), Theorem 2, have the same product for a moving support. So the combination of both factors is known for the likelihood and the estimator. These three do not treat the likelihood ratio statistic of a null. For that statistic we did not find a version with both factors, arbitrary nulls and drifting truths.
- **Conditions (T) and (S).** Tightness and equicontinuity of the likelihood process are the conditions of Ibragimov and Has'minskii (*Statistical Estimation*, 1981), Theorem I.10.1, and of Strasser (*Mathematical Theory of Statistics*, 1985), 64.5 and 64.6. Proposition 3 is theirs in substance. (S) is a relative of stochastic equi-lower-semicontinuity in Knight (1999, *Epi-convergence in distribution and stochastic equi-semicontinuity*, [manuscript](https://utstat.utoronto.ca/keith/EPFL/equi.ps)). That condition asks for a finite cover of each bounded set by neighbourhoods of fixed points, where each point does nearly as well as its whole neighbourhood. By his Theorems 2 and 3 it holds exactly when the limit of the marginals is also the epi-limit, which gives the limit of the maximizer too. Our remark on how much (S) assumes is the same fact for suprema alone. (S) differs in two ways. Only the overall supremum matters, and the points may move with $n$. The second is needed for nulls: Knight notes (Example 6) that his condition fails for a curved constraint $h(\theta)=0$, since fixed points leave the set. Proposition 4 is in substance his Theorem 5, which he credits to Geyer (1996, not seen).
- **Example (spike).** Van der Vaart (section 9.7) warns that statements about maximum likelihood need more than convergence of marginals, and Strasser (introduction to chapter 10) that suprema need not follow from convergence of experiments. The example illustrates this. Knight's Example 2 is the same effect without a model: a function that is $0$ at one random point and $1$ elsewhere has marginal limit $1$ and minimum $0$. We did not find one in print for a likelihood, where the limit experiment gives a wrong cutoff. Seijo and Sen ([2011](https://arxiv.org/abs/1105.1320), section 4) have one for the location of a maximum.

## Open

Tracked in [#181](https://github.com/JonasMoss/univariateML/issues/181).

- Proposition 5 when the knee has a free shape as well, as in the GB2. Amiri and Dachian ([2026](https://arxiv.org/abs/2609.15585)) treat continuous likelihoods with a discontinuous limit in one dimension, by convergence in the $M_1$ topology.
- A condition for (S) in terms of brackets alone. By the example it must limit how much one observation can gain over a small Hellinger ball. The referee suggests covers by cells with a few representatives each, where the probabilities that every representative of a cell fails add up to little. With one representative this is Knight's condition.
- A way to list all limits of a family automatically, at least for densities $e^{-r}$ with a compact set of shapes.
